! This file is part of mctc-lib.
!
! Licensed under the Apache License, Version 2.0 (the "License");
! you may not use this file except in compliance with the License.
! You may obtain a copy of the License at
!
!     http://www.apache.org/licenses/LICENSE-2.0
!
! Unless required by applicable law or agreed to in writing, software
! distributed under the License is distributed on an "AS IS" BASIS,
! WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
! See the License for the specific language governing permissions and
! limitations under the License.

!> @file mctc/csrlist/type.f90
!> A symmetric neighbor map given in a dense format like:
!>
!>   |   | 1 | 2 | 3 | 4 | 5 | 6 |
!>   |---|---|---|---|---|---|---|
!>   | 1 |   | x |   | x | x |   |
!>   | 2 | x |   | x |   | x | x |
!>   | 3 |   | x |   | x |   | x |
!>   | 4 | x |   | x |   | x | x |
!>   | 5 | x | x |   | x |   |   |
!>   | 6 |   | x | x | x |   |   |
!>
!> is stored in compressed sparse row format: `nlat` identifies the neighboring
!> atom and the index array `inl` maps the atomic index to the offset of its row.
!>
!> ```
!> inl   =     1,       4,          8,      11,         15,      18,     21
!> nlat  =     2, 4, 5, 1, 3, 5, 6, 2, 4, 6, 1, 3, 5, 6, 1, 2, 4, 2, 3, 4
!> ```
!>
!> Every atom pair of the central cell is stored once, also in periodic systems,
!> so that the list is the sparsity pattern of an nat x nat matrix. The periodic
!> images of the pairs form a second-level list: the translations of the pair
!> `nlat(kat)` are `trans(:, nltr(itr))` with `itr` from `inltr(kat)` to
!> `inltr(kat+1)-1`. Each of them places an image of the neighbor at
!> `xyz(:, nlat(kat)) + trans(:, nltr(itr))` within the cutoff.
!>
!> ```
!> do kat = inl(iat), inl(iat+1) - 1
!>    jat = nlat(kat)
!>    do itr = inltr(kat), inltr(kat+1) - 1
!>       vec = xyz(:, iat) - xyz(:, jat) - trans(:, nltr(itr))
!> ```
!>
!> The first element of a row (`nlat(inl(i))`) is the diagonal entry of the atom
!> itself, which is always present. Its images are the periodic images of the
!> atom, excluding the atom itself, and can be empty. Either the full matrix
!> (complete mode) or only its upper triangular part is stored.
!>
!> With a Wigner-Seitz cell the second-level list holds the nearest images of
!> each pair and is stored in the Wigner-Seitz cell instead.
!>
!> The slice `nlat(inl(i):inl(i+1)-1)` can be handed to standard CSR libraries
!> (MKL, cuSPARSE) directly.
!>
!> Construction proceeds in three stages:
!>  1. `sort_atoms` sorts the atoms into a linked cell grid,
!>  2. `build_stencil` fixes which cells are scanned around each cell,
!>  3. `neighbor_pass` walks the grid twice, once to size the CSR arrays and
!>     once to fill them.
!>
!> References:
!>
!> Verlet neighborlist:
!>
!> L. Verlet,
!> *Phys. Rev.*, **1967**, 159, 98.
!> DOI: [10.1103/PhysRev.159.98](https://doi.org/10.1103/PhysRev.159.98)
!>
!> Linked-cell algorithm:
!>
!> R. W. Hockney, S. P. Goel, and J. W. Eastwood,
!> *J. Comput. Phys.*, **1974**, 14, 148.
!> DOI: [10.1016/0021-9991(74)90010-2](https://doi.org/10.1016/0021-9991(74)90010-2)
!>
!> Hybrid approach combining Verlet and linked-cell algorithms:
!>
!> D. Yao, J. Wang, and Q. Cheng,
!> *Comput. Phys. Commun.*, **2004**, 161, 27.
!> DOI: [10.1016/j.cpc.2004.04.004](https://doi.org/10.1016/j.cpc.2004.04.004)

module mctc_csrlist_type
   use mctc_cutoff, only : get_lattice_points, get_periodic_axes
   use mctc_csrlist_screening, only : screening_type, distance_screening
   use mctc_env, only : wp, i8, error_type, fatal_error
   use mctc_io, only : structure_type
   use mctc_io_math, only : matdet_3x3, matinv_3x3, crossprod
   use mctc_wignerseitz, only : wignerseitz_cell, find_wsc_pairs, &
      & get_wignerseitz_translations
   implicit none
   private

   public :: csr_list, new_csr_list, reduce_list, compute_grid, get_linked_cell, &
      & grid_type


   !> Neighborlist in CSR format
   type :: csr_list

      !> Realspace cutoff for neighborlist generation
      real(wp), allocatable :: cutoff

      !> Complete asymmetric neighborlist flag
      logical :: complete

      !> Offset index in the neighbor map
      integer(i8), allocatable :: inl(:)

      !> Index of the neighboring atom
      integer, allocatable :: nlat(:)

      !> Offset index of each neighbor in the translation map, only allocated for
      !> periodic systems without Wigner-Seitz cell
      integer(i8), allocatable :: inltr(:)

      !> Indices of the lattice translations of each neighbor, only allocated for
      !> periodic systems without Wigner-Seitz cell
      integer, allocatable :: nltr(:)

      !> Lattice translation vectors
      real(wp), allocatable :: trans(:, :)
   contains

      !> Rebuild the neighbors of lower index from a half list
      procedure :: get_complete_pattern

   end type csr_list


   !> Cell-sorted linked cell grid used during the neighbor search
   type :: grid_type

      !> Number of linked cells along the x, y and z direction
      integer :: n_xyz(3) = 1

      !> Total number of linked cells
      integer :: ncell = 0

      !> Periodic boundaries flag of the grid
      logical :: periodic = .false.

      !> Periodic boundaries flag of each grid direction
      logical :: pbc(3) = .false.

      !> If true, every neighboring linked cell is a periodic unit cell, i.e.,
      !> its lattice translation follows directly from the PBCs
      logical :: single = .false.

      !> Stencil offsets of the cells scanned for each cell
      integer, allocatable :: off(:, :)

      !> Offset of each cell into the cell-ordered atom list, size ncell + 1
      integer, allocatable :: start(:)

      !> Atom index of each entry of the cell-ordered atom list
      integer, allocatable :: cellatidx(:)

      !> Cell-ordered coordinates, kept as separate streams for vectorisation
      real(wp), allocatable :: x(:), y(:), z(:)

      !> Index of the lattice translation for each pbc shift in
      !> {-1,0,1}^3, zero if no translation vector matches that image
      integer :: trmap(-1:1, -1:1, -1:1) = 0
   end type grid_type


   !> Default real-space cutoff
   real(wp), parameter :: cutoff_def = 29.0_wp

   !> Default non-periodic translation vector
   real(wp), parameter :: trans_def(3, 1) = 0.0_wp

   !> Default incomplete neighborlist mode
   logical, parameter :: complete_def = .false.

   !> Padding applied to non-periodic cell bounds
   real(wp), parameter :: buffer = 0.1_wp

   !> Relative tolerance used for fractional coordinates examination
   real(wp), parameter :: frac_tol = 1.0e-12_wp

   !> Tolerance for identifying a translation vector with an integer lattice shift
   real(wp), parameter :: shift_tol = 1.0e-8_wp


contains

!> Create a neighborlist for a geometry and cutoff
subroutine new_csr_list(self, screen, mol, error, wsc, cutoff, trans, complete)

   !> Instance of the neighborlist
   type(csr_list), intent(out) :: self

   !> Screening instance
   class(screening_type), intent(inout) :: screen

   !> Structure type
   type(structure_type), intent(in) :: mol

   !> Error status, zero on success
   type(error_type), allocatable, intent(out) :: error

   !> Wigner-Seitz cell type, enables the Wigner-Seitz image search
   type(wignerseitz_cell), intent(out), optional :: wsc

   !> Realspace cutoff for neighborlist generation
   real(wp), intent(in), optional :: cutoff

   !> Lattice translation vectors for periodic systems
   real(wp), intent(in), optional :: trans(:, :)

   !> Flag for complete neighborlist generation
   logical, intent(in), optional :: complete

   allocate(self%cutoff)
   self%cutoff = cutoff_def
   if (present(cutoff)) self%cutoff = cutoff

   select type (screen)
   class is (distance_screening)
      screen%thresh = self%cutoff*self%cutoff
   end select

   self%complete = complete_def
   if (present(complete)) self%complete = complete

   if (present(trans)) self%trans = trans

   if (any(mol%periodic) .and. present(wsc)) then
      ! Generate the neighborlist and wsc type objects simultaneously
      call build_list(self, screen, mol, error, wsc)
   else
      ! Generate the CSR neighborlist for molecular or periodic systems
      call build_list(self, screen, mol, error)
   end if

end subroutine new_csr_list


!> Reduce a neighborlist to the pairs and images kept by a tighter screening,
!> without a new neighbor search. The diagonal entries always stay and the rows
!> keep their order, i.e., a sorted list remains sorted.
subroutine reduce_list(self, screen, mol, reduced)

   !> Neighborlist with the larger cutoff, half or complete, holds the images of
   !> its pairs for periodic systems
   type(csr_list), intent(in) :: self

   !> Screening instance, its threshold is used as given
   class(screening_type), intent(in) :: screen

   !> Structure type
   type(structure_type), intent(in) :: mol

   !> Reduced neighborlist, refers to the cutoff and translations of the input
   type(csr_list), intent(out) :: reduced

   integer :: iat, jat, nat, nimg
   integer(i8) :: kat, lat, img, first, last, pos, npair
   real(wp) :: vec(3), r2
   logical :: periodic
   logical, allocatable :: keep(:)
   integer(i8), allocatable :: offset(:)

   nat = size(self%inl) - 1
   periodic = allocated(self%nltr)

   reduced%complete = self%complete
   if (allocated(self%cutoff)) reduced%cutoff = self%cutoff
   if (allocated(self%trans)) reduced%trans = self%trans

   ! Without periodic images each entry of the list is its own single image
   if (periodic) then
      allocate(keep(size(self%nltr, kind=i8)))
   else
      allocate(keep(size(self%nlat, kind=i8)))
   end if
   allocate(reduced%inl(nat + 1), offset(nat + 1), source=1_i8)

   ! 1. Screen all images and count the remaining entries of each row
   !$omp parallel do default(none) schedule(runtime) &
   !$omp shared(self, screen, mol, reduced, nat, periodic, keep, offset) &
   !$omp private(iat, jat, kat, img, first, last, nimg, npair, pos, vec, r2)
   do iat = 1, nat
      npair = 0
      pos = 0
      do kat = self%inl(iat), self%inl(iat + 1) - 1
         jat = self%nlat(kat)
         first = kat
         last = kat
         if (periodic) then
            first = self%inltr(kat)
            last = self%inltr(kat + 1) - 1
         end if

         nimg = 0
         do img = first, last
            vec(:) = mol%xyz(:, iat) - mol%xyz(:, jat)
            if (periodic) vec(:) = vec - self%trans(:, self%nltr(img))
            r2 = sum(vec**2)
            ! The atom itself is no image of the diagonal entry
            keep(img) = .false.
            if (r2 < epsilon(0.0_wp)) cycle
            call screen%check_pair(mol, iat, jat, r2, keep(img))
            if (keep(img)) nimg = nimg + 1
         end do

         if (nimg > 0 .or. kat == self%inl(iat)) npair = npair + 1
         pos = pos + nimg
      end do
      reduced%inl(iat + 1) = npair
      offset(iat + 1) = pos
   end do
   !$omp end parallel do

   ! 2. Offsets of each atom in the neighbor and the translation map
   do iat = 1, nat
      reduced%inl(iat + 1) = reduced%inl(iat) + reduced%inl(iat + 1)
      offset(iat + 1) = offset(iat) + offset(iat + 1)
   end do
   npair = reduced%inl(nat + 1) - 1

   allocate(reduced%nlat(npair))
   if (periodic) then
      allocate(reduced%inltr(npair + 1))
      allocate(reduced%nltr(offset(nat + 1) - 1))
      reduced%inltr(npair + 1) = offset(nat + 1)
   end if

   ! 3. Move the remaining entries to the reduced list
   !$omp parallel do default(none) schedule(runtime) &
   !$omp shared(self, reduced, nat, periodic, keep, offset) &
   !$omp private(iat, kat, lat, img, first, last, pos)
   do iat = 1, nat
      lat = reduced%inl(iat)
      pos = offset(iat)
      do kat = self%inl(iat), self%inl(iat + 1) - 1
         first = kat
         last = kat
         if (periodic) then
            first = self%inltr(kat)
            last = self%inltr(kat + 1) - 1
         end if
         if (kat > self%inl(iat) .and. .not. any(keep(first:last))) cycle

         reduced%nlat(lat) = self%nlat(kat)
         if (periodic) then
            reduced%inltr(lat) = pos
            do img = first, last
               if (.not. keep(img)) cycle
               reduced%nltr(pos) = self%nltr(img)
               pos = pos + 1
            end do
         end if
         lat = lat + 1
      end do
   end do
   !$omp end parallel do

end subroutine reduce_list


!> Rebuild the neighbors of lower index from a half list, the rows are ordered as
!> by `sort_neighborlist`
subroutine get_complete_pattern(self, full)

   !> Half neighborlist
   class(csr_list), intent(in) :: self

   !> Sorted complete pattern of the same pairs, without periodic images
   type(csr_list), intent(out) :: full

   integer :: iat, jat, nat
   integer(i8) :: kat
   integer(i8), allocatable :: lower(:), next(:)

   nat = size(self%inl) - 1
   full%complete = .true.

   ! Number of neighbors of lower index of each atom
   allocate(lower(nat), source=0_i8)
   do iat = 1, nat
      do kat = self%inl(iat) + 1, self%inl(iat + 1) - 1
         lower(self%nlat(kat)) = lower(self%nlat(kat)) + 1
      end do
   end do

   allocate(full%inl(nat + 1))
   full%inl(1) = 1
   do iat = 1, nat
      full%inl(iat + 1) = full%inl(iat) + self%inl(iat + 1) - self%inl(iat) + lower(iat)
      ! Position of the first neighbor of lower index
      lower(iat) = full%inl(iat + 1) - lower(iat)
   end do
   allocate(full%nlat(full%inl(nat + 1) - 1))

   ! The upper part of row iat gives the lower neighbor iat of each jat
   next = lower
   do iat = nat, 1, -1
      full%nlat(full%inl(iat)) = iat
      do kat = self%inl(iat) + 1, self%inl(iat + 1) - 1
         jat = self%nlat(kat)
         full%nlat(next(jat)) = iat
         next(jat) = next(jat) + 1
      end do
   end do

   ! The lower part of row iat gives in turn the upper neighbor iat of each jat
   next = full%inl(:nat) + 1
   do iat = nat, 1, -1
      do kat = lower(iat), full%inl(iat + 1) - 1
         jat = full%nlat(kat)
         full%nlat(next(jat)) = iat
         next(jat) = next(jat) + 1
      end do
   end do

end subroutine get_complete_pattern

!> Build the CSR neighborlist for a structure
subroutine build_list(self, screen, mol, error, wsc)

   !> Instance of the neighborlist
   type(csr_list), intent(inout) :: self

   !> Screening instance
   class(screening_type), intent(in) :: screen

   !> Molecular structure data
   type(structure_type), intent(in) :: mol

   !> Error status
   type(error_type), allocatable, intent(out) :: error

   !> Wigner-Seitz cell type
   type(wignerseitz_cell), intent(out), optional :: wsc

   type(grid_type) :: grid

   logical :: periodic, use_wsc, lshift, lmulti
   integer :: nat, iat
   integer(i8) :: npair, kat
   real(wp) :: lat_inv(3, 3), cell_w(3), min_xyz(3), det

   integer, allocatable :: nneigh(:), nimage(:), self_images(:)
   integer(i8), allocatable :: offset(:)
   real(wp), allocatable :: self_r2(:), trans(:, :)

   nat = mol%nat
   periodic = any(mol%periodic)
   use_wsc = present(wsc)

   ! 1. Generate lattice translations
   if (use_wsc) then
      call get_wignerseitz_translations(mol, trans, error)
      if (allocated(error)) return

      self%trans = trans
      call move_alloc(trans, wsc%trans)
   else if (.not. allocated(self%trans)) then
      if (periodic) then
         call get_lattice_points(mol%periodic, mol%lattice, self%cutoff, trans, error)
         if (allocated(error)) return

         call move_alloc(trans, self%trans)
      else
         self%trans = trans_def
      end if
   end if

   if (allocated(self%inl)) deallocate(self%inl)
   allocate(self%inl(nat + 1), source=1_i8)
   if (nat <= 0) then
      allocate(self%nlat(0))
      if (use_wsc) then
         allocate(wsc%nimg_list(0))
         allocate(wsc%itr_list(1), source=1_i8)
         allocate(wsc%tridx_list(0))
      else if (periodic) then
         allocate(self%inltr(1), source=1_i8)
         allocate(self%nltr(0))
      end if
      return
   end if

   ! 2. Linked cell grid. Each orthogonal height of the linked-cell is larger
   ! or equal to the cutoff distance.
   call compute_grid(mol, self%cutoff, grid, det, lat_inv, cell_w, min_xyz)
   ! Fill the atoms into the linked-cell grid and sort them accordingly
   call sort_atoms(mol, grid, lat_inv, min_xyz, cell_w, lshift)

   ! 3. Stencil of neighboring linked cells examined around each cell.
   call build_stencil(grid, lmulti)

   ! With at least three linked cells along each periodic direction every cell
   ! of the stencil is one known periodic image, unless atoms are unwrapped
   grid%single = periodic .and. .not. use_wsc .and. .not. lmulti .and. .not. lshift
   if (grid%single) then
      ! Fill `trmap` by mapping each translation vector with an integer lattice shift
      ! in {-1,0,1}^3 set to its index in the translation list
      call build_shift_map(grid, self%trans, lat_inv)
      grid%single = grid%trmap(0, 0, 0) > 0
   end if

   ! 4. Candidate self-images of the diagonal, which are the same for all atoms
   call get_self_images(self%trans, self%cutoff, use_wsc, self_images, self_r2)

   ! 5. Counting pass, determines the exact size of every CSR array
   allocate(nneigh(nat), nimage(nat), source=0)
   allocate(offset(nat + 1), source=1_i8)
   call neighbor_pass(self, screen, mol, grid, use_wsc, .false., self_images, &
      & self_r2, nneigh, nimage, offset, error)
   if (allocated(error)) return

   ! 6. Offsets of each atom in the neighbor and the translation map
   do iat = 1, nat
      self%inl(iat + 1) = self%inl(iat) + int(nneigh(iat), i8) + 1_i8
      offset(iat + 1) = offset(iat) + int(nimage(iat), i8)
   end do
   npair = self%inl(nat + 1) - 1_i8

   ! 7. Allocate the CSR arrays
   allocate(self%nlat(npair))
   if (periodic) then
      allocate(self%inltr(npair + 1))
      allocate(self%nltr(offset(nat + 1) - 1_i8))
      self%inltr(npair + 1) = offset(nat + 1)
   end if

   ! 8. Filling pass
   call neighbor_pass(self, screen, mol, grid, use_wsc, .true., self_images, &
      & self_r2, nneigh, nimage, offset, error)
   if (allocated(error)) return

   ! 9. The Wigner-Seitz images belong to the Wigner-Seitz cell
   if (use_wsc) then
      allocate(wsc%nimg_list(npair))
      do kat = 1_i8, npair
         wsc%nimg_list(kat) = int(self%inltr(kat + 1) - self%inltr(kat))
      end do
      wsc%nimg_max = maxval(wsc%nimg_list)
      call move_alloc(self%inltr, wsc%itr_list)
      call move_alloc(self%nltr, wsc%tridx_list)
   end if

end subroutine build_list

!> Counting and filling pass over all cell pairs
subroutine neighbor_pass(self, screen, mol, grid, use_wsc, lstore, self_images, &
   & self_r2, nneigh, nimage, offset, error)

   !> Instance of the neighborlist, filled if lstore is set
   type(csr_list), intent(inout) :: self

   !> Screening instance
   class(screening_type), intent(in) :: screen

   !> Structure type
   type(structure_type), intent(in) :: mol

   !> Cell-sorted linked cell grid
   type(grid_type), intent(in) :: grid

   !> Select the nearest images instead of all images kept by the screening
   logical, intent(in) :: use_wsc

   !> Store the entries instead of counting them
   logical, intent(in) :: lstore

   !> Translation indices of the candidate images of the diagonal entry
   integer, intent(in) :: self_images(:)

   !> Squared distance of the candidate images of the diagonal entry
   real(wp), intent(in) :: self_r2(:)

   !> Number of neighbors of each atom, excluding the diagonal entry
   integer, intent(inout) :: nneigh(:)

   !> Number of images of each atom, including the diagonal entry
   integer, intent(inout) :: nimage(:)

   !> Offset of each atom in the translation map, only used when storing
   integer(i8), intent(in) :: offset(:)

   !> Error message, set if the two passes disagree
   type(error_type), allocatable, intent(out) :: error

   integer :: ic, jc, icell, ncell, itr, iat, jat, ipos, jpos, jst, jfin
   integer :: jn, nn, nfound, nimgs, nimg
   real(wp) :: vec(3)
   logical :: failed

   integer, allocatable :: cells(:), cell_trans(:), imgs(:), neighbors(:)

   failed = .false.

   !$omp parallel default(none) &
   !$omp shared(self, screen, mol, grid, use_wsc, lstore, self_images, self_r2) &
   !$omp shared(nneigh, nimage, offset) &
   !$omp private(ic, jc, icell, ncell, itr, iat, jat, ipos, jpos, jst, jfin) &
   !$omp private(jn, nn, nfound, nimgs, nimg, vec) &
   !$omp private(cells, cell_trans, imgs, neighbors) &
   !$omp reduction(.or.: failed)
   allocate(cells(size(grid%off, 2)), cell_trans(size(grid%off, 2)))
   ! An image list with one entry per translation holds all images of a pair
   allocate(imgs(size(self%trans, 2)))
   allocate(neighbors(maxval(grid%start(2:) - grid%start(:grid%ncell))))

   !$omp do schedule(runtime)
   do ic = 1, grid%ncell
      if (grid%start(ic + 1) == grid%start(ic)) cycle
      call resolve_stencil(grid, ic, cells, cell_trans, ncell)

      do ipos = grid%start(ic), grid%start(ic + 1) - 1
         iat = grid%cellatidx(ipos)

         ! The row starts with the atom itself and its periodic images
         call screen_self_images(screen, mol, iat, self_images, self_r2, imgs, nimg)
         if (lstore) then
            call store_entry(self, self%inl(iat), iat, offset(iat), imgs(:nimg))
         end if
         nn = 0
         nimgs = nimg

         ! Every linked cell is visited once, all images of a pair are found together
         do icell = 1, ncell
            jc = cells(icell)
            jst = grid%start(jc)
            jfin = grid%start(jc + 1) - 1

            ! The atoms of a linked cell are sorted, the upper triangular mode
            ! only requires those with a larger index
            if (.not. self%complete) then
               jst = lower_bound(grid%cellatidx, jst, jfin, iat + 1)
            end if

            ! With a single translation each atom of the cell has at most one image
            itr = cell_trans(icell)
            if (.not. grid%periodic) itr = 1
            if (itr > 0) then
               call find_neighbors(screen, mol, grid, iat, ipos, jst, jfin, &
                  & self%trans(:, itr), neighbors, nfound)
               if (lstore) then
                  do jn = 1, nfound
                     call store_entry(self, self%inl(iat) + nn + jn, neighbors(jn), &
                        & offset(iat) + nimgs + jn - 1, [itr])
                  end do
               end if
               nn = nn + nfound
               nimgs = nimgs + nfound
               cycle
            end if

            do jpos = jst, jfin
               jat = grid%cellatidx(jpos)
               if (jat == iat) cycle
               vec(1) = grid%x(ipos) - grid%x(jpos)
               vec(2) = grid%y(ipos) - grid%y(jpos)
               vec(3) = grid%z(ipos) - grid%z(jpos)

               if (use_wsc) then
                  call find_nearest_images(screen, mol, iat, jat, vec, self%trans, &
                     & imgs, nimg)
               else
                  call find_images(screen, mol, iat, jat, vec, self%trans, imgs, nimg)
               end if
               if (nimg == 0) cycle

               nn = nn + 1
               if (lstore) then
                  call store_entry(self, self%inl(iat) + nn, jat, offset(iat) + nimgs, &
                     & imgs(:nimg))
               end if
               nimgs = nimgs + nimg
            end do
         end do

         if (lstore) then
            failed = failed .or. nn /= nneigh(iat) .or. nimgs /= nimage(iat)
         else
            nneigh(iat) = nn
            nimage(iat) = nimgs
            ! Negative counts result from an integer overflow
            failed = failed .or. nn < 0 .or. nimgs < 0
         end if
      end do
   end do
   !$omp end do

   deallocate(cells, cell_trans, imgs, neighbors)
   !$omp end parallel

   if (failed .and. lstore) then
      call fatal_error(error, "[Fatal] counting and filling pass of "// &
         & "the neighborlist disagree")
   else if (failed) then
      call fatal_error(error, "[Fatal] neighborlist of a single atom "// &
         & "exceeds the addressable range of the CSR index arrays")
   end if

end subroutine neighbor_pass

!> Store a neighbor and its images in the neighborlist
pure subroutine store_entry(self, kat, jat, img, imgs)

   !> Instance of the neighborlist
   type(csr_list), intent(inout) :: self

   !> Position of the entry in the neighbor map
   integer(i8), intent(in) :: kat

   !> Index of the neighboring atom
   integer, intent(in) :: jat

   !> Position of the first image in the translation map
   integer(i8), intent(in) :: img

   !> Translation indices of the images
   integer, intent(in) :: imgs(:)

   self%nlat(kat) = jat
   if (allocated(self%nltr)) then
      self%inltr(kat) = img
      self%nltr(img:img + size(imgs) - 1) = imgs
   end if

end subroutine store_entry

!> Find the neighbors of an atom in one linked cell for a single translation
subroutine find_neighbors(screen, mol, grid, iat, ipos, jst, jfin, trans, &
   & neighbors, nfound)

   !> Screening instance
   class(screening_type), intent(in) :: screen

   !> Structure type
   type(structure_type), intent(in) :: mol

   !> Cell-sorted linked cell grid
   type(grid_type), intent(in) :: grid

   !> Index of the atom
   integer, intent(in) :: iat

   !> Position of the atom in the cell-ordered atom list
   integer, intent(in) :: ipos

   !> Position of the first atom to examine
   integer, intent(in) :: jst

   !> Position of the last atom to examine
   integer, intent(in) :: jfin

   !> Lattice translation vector of the linked cell
   real(wp), intent(in) :: trans(3)

   !> Indices of the neighboring atoms
   integer, intent(inout) :: neighbors(:)

   !> Number of neighboring atoms
   integer, intent(out) :: nfound

   integer :: jpos
   real(wp) :: x, y, z, r2
   logical :: include

   x = grid%x(ipos) - trans(1)
   y = grid%y(ipos) - trans(2)
   z = grid%z(ipos) - trans(3)

   nfound = 0
   do jpos = jst, jfin
      r2 = (x - grid%x(jpos))**2 + (y - grid%y(jpos))**2 + (z - grid%z(jpos))**2
      ! The atom itself is already stored as the diagonal entry
      if (r2 < epsilon(0.0_wp)) cycle
      call screen%check_pair(mol, iat, grid%cellatidx(jpos), r2, include)
      if (.not. include) cycle
      nfound = nfound + 1
      neighbors(nfound) = grid%cellatidx(jpos)
   end do

end subroutine find_neighbors

!> Find all images of a pair kept by the screening
subroutine find_images(screen, mol, iat, jat, vec, trans, imgs, nimg)

   !> Screening instance
   class(screening_type), intent(in) :: screen

   !> Structure type
   type(structure_type), intent(in) :: mol

   !> Index of the first atom
   integer, intent(in) :: iat

   !> Index of the second atom
   integer, intent(in) :: jat

   !> Interatomic vector
   real(wp), intent(in) :: vec(3)

   !> Lattice translation vectors
   real(wp), intent(in) :: trans(:, :)

   !> Translation indices of the images
   integer, intent(inout) :: imgs(:)

   !> Number of images
   integer, intent(out) :: nimg

   integer :: itr
   real(wp) :: r2
   logical :: include

   nimg = 0
   do itr = 1, size(trans, 2)
      r2 = (vec(1) - trans(1, itr))**2 + (vec(2) - trans(2, itr))**2 &
         & + (vec(3) - trans(3, itr))**2
      if (r2 < epsilon(0.0_wp)) cycle
      call screen%check_pair(mol, iat, jat, r2, include)
      if (.not. include) cycle
      nimg = nimg + 1
      imgs(nimg) = itr
   end do

end subroutine find_images

!> Find the nearest images of a pair in the Wigner-Seitz cell, none if the
!> screening rejects the shortest distance
subroutine find_nearest_images(screen, mol, iat, jat, vec, trans, imgs, nimg)

   !> Screening instance
   class(screening_type), intent(in) :: screen

   !> Structure type
   type(structure_type), intent(in) :: mol

   !> Index of the first atom
   integer, intent(in) :: iat

   !> Index of the second atom
   integer, intent(in) :: jat

   !> Interatomic vector
   real(wp), intent(in) :: vec(3)

   !> Lattice translation vectors
   real(wp), intent(in) :: trans(:, :)

   !> Translation indices of the images
   integer, intent(inout) :: imgs(:)

   !> Number of images
   integer, intent(out) :: nimg

   real(wp) :: r2
   logical :: include

   call find_wsc_pairs(trans, vec, nimg, imgs, r2)
   if (nimg == 0) return

   call screen%check_pair(mol, iat, jat, r2, include)
   if (.not. include) nimg = 0

end subroutine find_nearest_images

!> Collect the candidate periodic images of an atom with itself
subroutine get_self_images(trans, cutoff, use_wsc, imgs, r2)

   !> Lattice translation vectors
   real(wp), intent(in) :: trans(:, :)

   !> Realspace cutoff, only applied to the nearest images
   real(wp), intent(in) :: cutoff

   !> Select the nearest images instead of all images
   logical, intent(in) :: use_wsc

   !> Translation indices of the images
   integer, allocatable, intent(out) :: imgs(:)

   !> Squared distance of the images
   real(wp), allocatable, intent(out) :: r2(:)

   integer :: itr, nimg
   real(wp) :: r2_min
   real(wp), parameter :: origin(3) = 0.0_wp

   if (use_wsc) then
      allocate(imgs(size(trans, 2)))
      call find_wsc_pairs(trans, origin, nimg, imgs, r2_min)
      if (r2_min > cutoff**2) nimg = 0
      imgs = imgs(:nimg)
      allocate(r2(nimg), source=r2_min)
   else
      r2 = sum(trans**2, dim=1)
      imgs = pack([(itr, itr = 1, size(trans, 2))], r2 >= epsilon(0.0_wp))
      r2 = r2(imgs)
   end if

end subroutine get_self_images

!> Select the periodic images of an atom with itself kept by the screening
subroutine screen_self_images(screen, mol, iat, self_images, self_r2, imgs, nimg)

   !> Screening instance
   class(screening_type), intent(in) :: screen

   !> Structure type
   type(structure_type), intent(in) :: mol

   !> Index of the atom
   integer, intent(in) :: iat

   !> Translation indices of the candidate images
   integer, intent(in) :: self_images(:)

   !> Squared distance of the candidate images
   real(wp), intent(in) :: self_r2(:)

   !> Translation indices of the images
   integer, intent(inout) :: imgs(:)

   !> Number of images
   integer, intent(out) :: nimg

   integer :: img
   logical :: include

   nimg = 0
   do img = 1, size(self_images)
      call screen%check_pair(mol, iat, iat, self_r2(img), include)
      if (.not. include) cycle
      nimg = nimg + 1
      imgs(nimg) = self_images(img)
   end do

end subroutine screen_self_images

!> Resolve the stencil around one cell into the list of cells to scan
pure subroutine resolve_stencil(grid, ic, jcl, itrl, ns)

   !> Cell-sorted linked cell grid
   type(grid_type), intent(in) :: grid

   !> Index of the cell the stencil is centred on
   integer, intent(in) :: ic

   !> Indices of the cells to scan
   integer, intent(out) :: jcl(:)

   !> Translation index of each cell, zero if unresolved
   integer, intent(out) :: itrl(:)

   !> Number of cells to scan
   integer, intent(out) :: ns

   integer :: nx, ny, nxy, d, shift, itr, icell(3), jcell(3), pshift(3)
   logical :: inside

   nx = grid%n_xyz(1)
   ny = grid%n_xyz(2)
   nxy = nx*ny

   icell(3) = (ic - 1)/nxy + 1
   icell(2) = mod((ic - 1)/nx, ny) + 1
   icell(1) = mod(ic - 1, nx) + 1

   ns = 0
   do shift = 1, size(grid%off, 2)
      ! Periodic directions wrap around, nonperiodic ones end at the grid
      inside = .true.
      pshift(:) = 0
      do d = 1, 3
         if (grid%pbc(d)) then
            call get_translation_index(icell(d) + grid%off(d, shift), grid%n_xyz(d), &
               & jcell(d), pshift(d))
         else
            jcell(d) = icell(d) + grid%off(d, shift)
            inside = inside .and. jcell(d) >= 1 .and. jcell(d) <= grid%n_xyz(d)
         end if
      end do
      if (.not. inside) cycle

      itr = 0
      if (grid%single) then
         itr = grid%trmap(pshift(1), pshift(2), pshift(3))
         ! A shift without a matching translation cannot contribute
         if (itr == 0) cycle
      end if

      ns = ns + 1
      jcl(ns) = jcell(1) + nx*(jcell(2) - 1) + nxy*(jcell(3) - 1)
      itrl(ns) = itr
   end do

end subroutine resolve_stencil

!> Apply PBC to a linked cell index along one lattice direction,
!> returning the translated linked cell index and translation in {-1,0,1}
pure subroutine get_translation_index(cellindx, ncells, trcellindx, trindx)

   !> Non-periodic linked cell index
   integer, intent(in) :: cellindx

   !> Number of cells along this direction
   integer, intent(in) :: ncells

   !> Translated linked cell index
   integer, intent(out) :: trcellindx

   !> Lattice translation applied, one of -1, 0 and 1
   integer, intent(out) :: trindx

   trcellindx = cellindx
   trindx = 0
   if (trcellindx < 1) then
      trcellindx = trcellindx + ncells
      trindx = -1
   else if (trcellindx > ncells) then
      trcellindx = trcellindx - ncells
      trindx = 1
   end if

end subroutine get_translation_index

!> First position in the ascending range grid%cellatidx(checkatst:checkatfin)
!> not below jmin
pure function lower_bound(gat, checkatst, checkatfin, jmin) result(lo)

   !> Cell-ordered atom indices
   integer, intent(in) :: gat(:)

   !> Start of the search
   integer, intent(in) :: checkatst

   !> End of the search
   integer, intent(in) :: checkatfin

   !> Smallest acceptable atom index
   integer, intent(in) :: jmin

   !> Position of the first acceptable entry
   integer :: lo

   integer :: hi, mid

   lo = checkatst
   hi = checkatfin + 1
   do while (lo < hi)
      mid = (lo + hi)/2
      if (gat(mid) < jmin) then
         lo = mid + 1
      else
         hi = mid
      end if
   end do

end function lower_bound

!> Counting sort of all atoms into the linked cell grid
subroutine sort_atoms(mol, grid, lat_inv, min_xyz, cell_w, lshift)

   !> Structure type
   type(structure_type), intent(in) :: mol

   !> Cell-sorted linked cell grid
   type(grid_type), intent(inout) :: grid

   !> Inverse of the lattice matrix
   real(wp), intent(in) :: lat_inv(3, 3)

   !> Origin of the grid
   real(wp), intent(in) :: min_xyz(3)

   !> Width of each grid cell
   real(wp), intent(in) :: cell_w(3)

   !> At least one atom lives outside the primitive cell
   logical, intent(out) :: lshift

   integer :: nat, ncell, iat, ic, p
   real(wp) :: pos(3)
   logical :: shifted
   integer, allocatable :: cidx(:), cursor(:)

   nat = mol%nat
   ncell = grid%ncell
   lshift = .false.

   allocate(cidx(nat))
   allocate(grid%start(ncell + 1), source=0)

   !$omp parallel do schedule(static) default(none) &
   !$omp& private(iat, pos, shifted, ic) reduction(.or.: lshift) &
   !$omp& shared(nat, lat_inv, min_xyz, cell_w, mol, grid, cidx)
   do iat = 1, nat
      if (grid%periodic) then
         ! Allocation is based on fractional coordinates
         pos(:) = matmul(lat_inv, mol%xyz(:, iat) - min_xyz)
         call wrap_fractional(grid%pbc, pos, shifted)
         lshift = lshift .or. shifted
         pos(:) = pos*grid%n_xyz
      else
         ! Allocation is based on Cartesian coordinates
         pos(:) = (mol%xyz(:, iat) - min_xyz)/cell_w
      end if
      ic = get_cell_index(grid%n_xyz, pos)
      cidx(iat) = ic
      !$omp atomic
      grid%start(ic + 1) = grid%start(ic + 1) + 1
   end do
   !$omp end parallel do

   grid%start(1) = 1
   do ic = 1, ncell
      grid%start(ic + 1) = grid%start(ic) + grid%start(ic + 1)
   end do

   ! Scatter in atom order, and the atoms of a cell sorted ascendingly
   allocate(cursor(ncell), source=grid%start(1:ncell))
   allocate(grid%cellatidx(nat))
   do iat = 1, nat
      ic = cidx(iat)
      grid%cellatidx(cursor(ic)) = iat
      cursor(ic) = cursor(ic) + 1
   end do

   ! Cell-ordered copy of the coordinates, split into three streams so that the
   ! inner loop reads three contiguous vectors instead of a strided one
   allocate(grid%x(nat), grid%y(nat), grid%z(nat))
   !$omp parallel do schedule(static) default(none) &
   !$omp& shared(nat, grid, mol) &
   !$omp& private(p, iat)
   do p = 1, nat
      iat = grid%cellatidx(p)
      grid%x(p) = mol%xyz(1, iat)
      grid%y(p) = mol%xyz(2, iat)
      grid%z(p) = mol%xyz(3, iat)
   end do
   !$omp end parallel do

end subroutine sort_atoms

!> Wrap fractional coordinates into the central cell along the periodic directions
pure subroutine wrap_fractional(pbc, fract, shifted)

   !> Periodic boundaries flag of each direction
   logical, intent(in) :: pbc(3)

   !> Fractional coordinates, in [0, 1) along the periodic directions on exit
   real(wp), intent(inout) :: fract(3)

   !> The atom lives outside the central cell
   logical, intent(out) :: shifted

   integer :: dim, ishift

   shifted = .false.
   do dim = 1, 3
      if (.not. pbc(dim)) cycle
      ishift = floor(fract(dim))
      fract(dim) = fract(dim) - ishift
      ! Snap round-off at the upper cell face back to the lower one
      if (fract(dim) >= 1.0_wp - frac_tol) then
         fract(dim) = 0.0_wp
         ishift = ishift + 1
      end if
      shifted = shifted .or. ishift /= 0
   end do

end subroutine wrap_fractional

!> Flattened index of the linked cell at a position given in units of the cells
pure function get_cell_index(n_xyz, pos) result(ic)

   !> Number of linked cells along the x, y, and z directions
   integer, intent(in) :: n_xyz(3)

   !> Position relative to the grid origin in units of the linked cells
   real(wp), intent(in) :: pos(3)

   !> Index of the linked cell
   integer :: ic

   integer :: cell(3)

   cell(:) = min(n_xyz, max(1, int(pos) + 1))
   ic = cell(1) + n_xyz(1)*(cell(2) - 1) + n_xyz(1)*n_xyz(2)*(cell(3) - 1)

end function get_cell_index

!> Build the offsets of the neighboring linked cells: the 27 adjacent cells, or
!> all linked cells along periodic directions with fewer than 3 linked cells
subroutine build_stencil(grid, lmulti)

   !> Cell-sorted linked cell grid
   type(grid_type), intent(inout) :: grid

   !> Cells are visited as several periodic images of each other
   logical, intent(out) :: lmulti

   integer :: lo(3), hi(3)
   integer :: dim, di, dj, dk, nsten
   integer, allocatable :: off(:, :)

   lmulti = .false.

   do dim = 1, 3
      if (grid%pbc(dim) .and. grid%n_xyz(dim) < 3) then
         lo(dim) = 0
         hi(dim) = grid%n_xyz(dim) - 1
         lmulti = .true.
      else
         lo(dim) = -1
         hi(dim) = 1
      end if
   end do

   allocate(off(3, product(hi - lo + 1)))
   nsten = 0
   do dk = lo(3), hi(3)
      do dj = lo(2), hi(2)
         do di = lo(1), hi(1)
            nsten = nsten + 1
            off(:, nsten) = [di, dj, dk]
         end do
      end do
   end do

   grid%off = off(:, :nsten)

end subroutine build_stencil

!> Map the integer lattice shift of a cyclic cell to its translation index
subroutine build_shift_map(grid, trans, lat_inv)

   !> Cell-sorted linked cell grid
   type(grid_type), intent(inout) :: grid

   !> Lattice translation vectors
   real(wp), intent(in) :: trans(:, :)

   !> Inverse of the lattice matrix
   real(wp), intent(in) :: lat_inv(3, 3)

   integer :: itr, ishift(3)
   real(wp) :: rshift(3)

   grid%trmap = 0
   do itr = 1, size(trans, 2)
      rshift = matmul(lat_inv, trans(:, itr))
      ishift = nint(rshift)
      if (any(abs(ishift) > 1)) cycle
      if (maxval(abs(rshift - ishift)) > shift_tol) cycle
      grid%trmap(ishift(1), ishift(2), ishift(3)) = itr
   end do

end subroutine build_shift_map

!> Compute the linked cell grid
subroutine compute_grid(mol, cutoff, grid, det, lat_inv, cell_w, origin)

   !> Structure type
   type(structure_type), intent(in) :: mol

   !> Interaction cutoff radius
   real(wp), intent(in) :: cutoff

   !> Linked cell grid type
   type(grid_type), intent(out) :: grid

   !> Determinant (Volume) of the grid basis
   real(wp), intent(out) :: det

   !> Inverse of the grid basis, zero for a molecular system
   real(wp), intent(out), optional :: lat_inv(3, 3)

   !> Perpendicular width of each grid cell
   real(wp), intent(out), optional :: cell_w(3)

   !> Origin of the grid, fractional coordinates are taken relative to it
   real(wp), intent(out), optional :: origin(3)

   integer :: i, k, ndim, p_axes(3)
   real(wp) :: height(3), normal(3), grid_basis(3, 3), grid_origin(3)
   real(wp) :: min_xyz(3), max_xyz(3), dir(3, 2), axis(3), unit(3)
   real(wp) :: lower, upper

   call get_periodic_axes(mol%periodic, ndim, p_axes)

   grid%pbc(:) = .false.
   grid%pbc(p_axes(:ndim)) = .true.
   grid%periodic = ndim > 0

   grid_origin(:) = 0.0_wp
   if (present(lat_inv)) lat_inv = 0.0_wp

   if (ndim == 0) then
      ! Molecule: construct a Cartesian grid enclosing all atoms
      min_xyz = minval(mol%xyz, dim=2) - buffer
      max_xyz = maxval(mol%xyz, dim=2) + buffer

      grid_origin = min_xyz

      ! Number of cells: must be at least 1, and cell width >= cutoff
      grid%n_xyz = max(1, floor((max_xyz - min_xyz) / (cutoff + tiny(1.0_wp))))

      if (present(cell_w)) then
         cell_w = (max_xyz - min_xyz) / (real(grid%n_xyz, wp) + tiny(1.0_wp)) &
            & + tiny(1.0_wp)
      end if

      det = product(max_xyz - min_xyz)
   else
      ! Periodic: the physical lattice is the grid basis
      grid_basis = mol%lattice

      select case (ndim)
      case (1)
         ! Wire: construct two directions perpendicular to the periodic axis
         axis = grid_basis(:, p_axes(1)) / norm2(grid_basis(:, p_axes(1)))

         ! Choose a Cartesian axis that is not parallel to the wire
         unit(:) = 0.0_wp
         unit(minloc(abs(axis), dim=1)) = 1.0_wp

         dir(:, 1) = crossprod(axis, unit)
         dir(:, 1) = dir(:, 1) / norm2(dir(:, 1))

         dir(:, 2) = crossprod(axis, dir(:, 1))

      case (2)
         ! Slab: construct the normal to the periodic plane
         dir(:, 1) = crossprod(grid_basis(:, p_axes(1)), grid_basis(:, p_axes(2)))
         dir(:, 1) = dir(:, 1) / norm2(dir(:, 1))

      case default
         ! Fully periodic: the basis is already complete

      end select

      ! Replace the nonperiodic basis vectors with the atomic extent along them
      k = 0
      do i = 1, 3
         if (grid%pbc(i)) cycle
         k = k + 1

         lower = minval(matmul(dir(:, k), mol%xyz)) - buffer
         upper = maxval(matmul(dir(:, k), mol%xyz)) + buffer

         ! Artificial grid vector, the origin is shifted to the lower bound
         grid_basis(:, i) = (upper - lower) * dir(:, k)
         grid_origin = grid_origin + lower * dir(:, k)
      end do

      det = matdet_3x3(grid_basis)

      if (present(lat_inv)) lat_inv = matinv_3x3(grid_basis)

      ! Perpendicular height Hi along a_i is the volume over the area of the
      ! opposite face (a2 x a3, a3 x a1, a1 x a2). Number of cells: must be at
      ! least 1, and linked cell height >= cutoff
      do i = 1, 3
         normal = crossprod(grid_basis(:, mod(i, 3) + 1), &
            & grid_basis(:, mod(i + 1, 3) + 1))
         height(i) = abs(det) / norm2(normal)
         grid%n_xyz(i) = max(1, floor(height(i) / (cutoff + tiny(1.0_wp))))
      end do

      if (present(cell_w)) cell_w = height / real(grid%n_xyz, wp)
   end if

   grid%ncell = product(grid%n_xyz)

   if (present(origin)) origin = grid_origin

end subroutine compute_grid

!> Build a linked cell list on the grid obtained from `compute_grid`. Returns the
!> chain-ordered lists `head` and `nxt`, the atoms of cell `ic` are `head(ic)`,
!> `nxt(head(ic))`, ... until the index is zero.
!>
!> Atoms are wrapped into the central cell along the periodic directions only.
!> Along the nonperiodic directions of molecules, wires and slabs the grid
!> encloses all atoms.
subroutine get_linked_cell(mol, n_xyz, head, nxt, lat_inv, cell_w)

   !> Structure type
   type(structure_type), intent(in) :: mol

   !> Number of linked cells along the x, y, and z directions
   integer, intent(in) :: n_xyz(3)

   !> First atom of each linked cell, zero for an empty cell
   integer, intent(out) :: head(:)

   !> Next atom in each linked-cell chain, indexed by atom
   integer, intent(out) :: nxt(:)

   !> Inverse of the grid basis from compute_grid, required for periodic systems
   real(wp), intent(in), optional :: lat_inv(3, 3)

   !> Width of each grid cell, required for molecular systems
   real(wp), intent(in), optional :: cell_w(3)

   integer :: iat, ic, dim, ndim, p_axes(3)
   real(wp) :: pos(3), lower(3)
   logical :: pbc(3), use_fract, shifted

   head(:) = 0
   nxt(:) = 0

   call get_periodic_axes(mol%periodic, ndim, p_axes)
   pbc(:) = .false.
   pbc(p_axes(:ndim)) = .true.

   use_fract = ndim > 0 .and. present(lat_inv)
   if (use_fract) then
      ! Fractional coordinate of the lower grid bound, which is the padded extent
      ! of the atoms along the nonperiodic directions
      lower(:) = 0.0_wp
      do dim = 1, 3
         if (pbc(dim)) cycle
         lower(dim) = minval(matmul(lat_inv(dim, :), mol%xyz)) &
            & - buffer*norm2(lat_inv(dim, :))
      end do
   else if (present(cell_w)) then
      lower(:) = minval(mol%xyz, dim=2) - buffer
   else
      return
   end if

   !$omp parallel do default(none) schedule(static) &
   !$omp shared(mol, n_xyz, head, nxt, lat_inv, cell_w, pbc, lower, use_fract) &
   !$omp private(iat, ic, pos, shifted)
   do iat = 1, mol%nat
      if (use_fract) then
         pos(:) = matmul(lat_inv, mol%xyz(:, iat)) - lower
         call wrap_fractional(pbc, pos, shifted)
         pos(:) = pos*n_xyz
      else
         pos(:) = (mol%xyz(:, iat) - lower)/cell_w
      end if
      ic = get_cell_index(n_xyz, pos)

      !$omp atomic capture
      nxt(iat) = head(ic)
      head(ic) = iat
      !$omp end atomic
   end do
   !$omp end parallel do

end subroutine get_linked_cell


end module mctc_csrlist_type
