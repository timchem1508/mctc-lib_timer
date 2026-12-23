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

!> Unit tests for compressed sparse row neighborlists
module test_csrlist
   use mctc_csrlist, only : csr_list, new_csr_list, reduce_list, compute_grid, &
      & get_linked_cell, grid_type, distance_screening, screening_type
   use mctc_cutoff, only : get_lattice_points, wrap_to_central_cell
   use mctc_env, only : wp, i8, timer_type, format_time
   use mctc_env_testing, only : new_unittest, unittest_type, error_type, &
      & test_failed, check
   use mctc_io_math, only : outerprod
   use mctc_io_resize, only : resize
   use mctc_io_structure, only : structure_type, new
   use mctc_wignerseitz, only : wignerseitz_cell, new_wignerseitz_cell
   use testsuite_structure, only : get_structure
   implicit none
   private

   public :: collect_csrlist

   !> Tolerance for floating-point comparisons
   real(wp), parameter :: thr = 100*epsilon(1.0_wp)

   !> Tolerance for comparing image vectors built from different translations
   real(wp), parameter :: thr2 = sqrt(epsilon(1.0_wp))


   !> Distance screening which additionally rejects every pair involving
   !> one element
   type, extends(distance_screening) :: element_screening

      !> Atomic number of the element excluded from all pairs
      integer :: exclude = 1
   contains

      !> Reject pairs containing the excluded element
      procedure :: check_pair => check_pair_element

   end type element_screening

   !> Screening by a user-defined distance threshold, which the neighborlist
   !> construction leaves untouched in contrast to the distance screening
   type, extends(screening_type) :: radius_screening
   contains

      !> Include pairs within the user-defined threshold
      procedure :: check_pair => check_pair_radius

   end type radius_screening

   !> Screening rejecting every candidate pair
   type, extends(screening_type) :: reject_screening
   contains

      !> Reject every pair
      procedure :: check_pair => check_pair_reject

   end type reject_screening


contains


!> Collect all exported unit tests
subroutine collect_csrlist(testsuite)

   !> Collection of tests
   type(unittest_type), allocatable, intent(out) :: testsuite(:)

   testsuite = [ &
      & new_unittest("grid-fullerene-cut-1", test_grid_fullerene_cut_1), &
      & new_unittest("grid-water-cut-1", test_grid_water_cut_1), &
      & new_unittest("grid-x02-1x1x4", test_grid_x02_114), &
      & new_unittest("linked-cell-fullerene", test_linked_cell_fullerene), &
      & new_unittest("linked-cell-x02-1x1x4", test_linked_cell_x02_114), &
      & new_unittest("linked-cell-slab-2d", test_linked_cell_slab), &
      & new_unittest("linked-cell-wire-1d", test_linked_cell_wire), &
      & new_unittest("csr-vs-verlet-mb01", test_list_mb01), &
      & new_unittest("csr-vs-verlet-fullerene-cut-5", test_list_fullerene_cut_5), &
      & new_unittest("csr-vs-verlet-feo2", test_list_feo2), &
      & new_unittest("csr-vs-verlet-x02-1x1x4", test_list_x02_114), &
      & new_unittest("csr-vs-verlet-slab-2d", test_list_slab), &
      & new_unittest("csr-vs-verlet-wire-1d", test_list_wire), &
      & new_unittest("csr-vs-verlet-nacl-reordered", test_list_nacl_reordered), &
      & new_unittest("single-atom-large-cell", test_single_atom_large_cell), &
      & new_unittest("single-atom-small-cell", test_single_atom_small_cell), &
      & new_unittest("feo2-wsc", test_feo2_wsc), &
      & new_unittest("wsc-parity-skewed", test_wsc_parity_skewed), &
      & new_unittest("wsc-parity-dense-images", test_wsc_parity_dense_images), &
      & new_unittest("wsc-parity-slab-2d", test_wsc_parity_slab), &
      & new_unittest("wsc-parity-wire-1d", test_wsc_parity_wire), &
      & new_unittest("screen-distance-thresh", test_screen_distance_thresh), &
      & new_unittest("screen-element-mb01", test_screen_element_mb01), &
      & new_unittest("screen-element-feo2", test_screen_element_feo2), &
      & new_unittest("screen-radius-nacl", test_screen_radius_nacl), &
      & new_unittest("screen-reject-feo2", test_screen_reject_feo2), &
      & new_unittest("screen-wsc-element-feo2", test_screen_wsc_element_feo2), &
      & new_unittest("reduce-element-mb01", test_reduce_element_mb01), &
      & new_unittest("reduce-radius-nacl", test_reduce_radius_nacl), &
      & new_unittest("reduce-radius-slab-2d", test_reduce_radius_slab), &
      & new_unittest("reduce-reject-feo2", test_reduce_reject_feo2), &
      & new_unittest("wsc-reuse", test_wsc_reuse), &
      & new_unittest("empty-structure", test_empty_structure) &
      & ]

end subroutine collect_csrlist

!> Generate reference 1-based CSR list
subroutine gen_verlet(mol, trans, cutoff, row_ptr, col_ind, nltr, complete, screen)

   !> Molecular structure data
   type(structure_type), intent(in) :: mol

   !> Translation vectors for all images
   real(wp), intent(in) :: trans(:, :)

   !> Realspace cutoff for neighborlist generation
   real(wp), intent(in) :: cutoff

   !> Standard 1-based row pointer array of size (nat + 1)
   integer, intent(inout) :: row_ptr(:)

   !> Column indices / neighboring atom indices (nlat)
   integer, allocatable, intent(out) :: col_ind(:)

   !> Cell index of the neighboring atom
   integer, allocatable, intent(out) :: nltr(:)

   !> Whether a complete or a symmetrical upper-triangular map should be generated
   logical, intent(in) :: complete

   !> Screening applied to every off-diagonal pair within the cutoff
   class(screening_type), intent(in), optional :: screen

   integer :: iat, jat, itr, nnz
   real(wp) :: r2, vec(3), cutoff2
   logical :: include

   nnz = 0
   cutoff2 = cutoff**2

   call resize(col_ind, 10*mol%nat)
   call resize(nltr, 10*mol%nat)
   row_ptr(1) = 1

   do iat = 1, mol%nat
      ! 1. Insert Diagonal Element at start of row
      nnz = nnz + 1
      if (size(col_ind) < nnz) call resize(col_ind)
      if (size(nltr) < nnz) call resize(nltr)

      col_ind(nnz) = iat
      nltr(nnz) = 1

      ! 2. Off-Diagonal neighbors (inverse to fit the linked-cell list ordering)
      do jat = 1, mol%nat
         ! Skip lower triangle if incomplete
         if (.not. complete .and. jat < iat) cycle

         do itr = 1, size(trans, 2)
            ! The identity self-interaction (already added as diagonal) is
            ! skipped by the distance check, wherever the zero translation is
            vec(:) = mol%xyz(:, iat) - mol%xyz(:, jat) - trans(:, itr)
            r2 = sum(vec**2)
            if (r2 < epsilon(cutoff2) .or. r2 > cutoff2) cycle
            if (present(screen)) then
               call screen%check_pair(mol, iat, jat, r2, include)
               if (.not. include) cycle
            end if

            nnz = nnz + 1
            if (size(col_ind) < nnz) call resize(col_ind)
            if (size(nltr) < nnz) call resize(nltr)
            col_ind(nnz) = jat
            nltr(nnz) = itr
         end do
      end do
      row_ptr(iat + 1) = nnz + 1
   end do

   call resize(col_ind, nnz)
   call resize(nltr, nnz)

end subroutine gen_verlet

!> Replicate a structure along each lattice-vector direction
subroutine make_supercell(mol, rep)

   !> Structure to replicate
   type(structure_type), intent(inout) :: mol

   !> Replication factors along the three lattice vectors
   integer, intent(in) :: rep(3)

   real(wp), allocatable :: xyz(:, :), lattice(:, :)
   integer, allocatable :: num(:)
   integer :: i, j, k, l, c

   num = [(mol%num(mol%id), i=1, product(rep))]
   lattice = reshape(&
      [rep(1)*mol%lattice(:, 1), rep(2)*mol%lattice(:, 2), rep(3)*mol%lattice(:, 3)], &
      shape(mol%lattice))
   allocate(xyz(3, product(rep)*mol%nat))
   c = 0
   do i = 0, rep(1)-1
      do j = 0, rep(2)-1
         do k = 0, rep(3)-1
            xyz(:, c+1:c+mol%nat) = mol%xyz &
               & + outerprod(matmul(mol%lattice, [real(wp):: i, j, k]), &
               & [(1.0_wp, l=1, mol%nat)])
            c = c + mol%nat
         end do
      end do
   end do

   call new(mol, num, xyz, lattice=lattice)
end subroutine make_supercell

subroutine test_grid_gen(error, mol, cutoff, ref_nxyz)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   !> Molecular structure data
   type(structure_type), intent(in) :: mol

   !> Cutoff radius
   real(wp), intent(in) :: cutoff

   !> Reference grid dimensions
   integer, intent(in) :: ref_nxyz(3)

   type(grid_type) :: grid

   integer :: n_xyz(3)
   real(wp) :: lat_inv(3, 3), cell_w(3), det

   if (any(mol%periodic)) then
      call compute_grid(mol=mol, cutoff=cutoff, grid=grid, det=det, lat_inv=lat_inv)
      if (any(grid%n_xyz /= ref_nxyz)) then
         call test_failed(error, "Grid dimensions do not match reference.")
         write(*,*) "Generated grid:", grid%n_xyz
         write(*,*) "Reference grid:", ref_nxyz
      end if
   else
      call compute_grid(mol=mol, cutoff=cutoff, grid=grid, det=det, cell_w=cell_w)
      if (any(grid%n_xyz /= ref_nxyz)) then
         call test_failed(error, "Grid dimensions do not match reference.")
         write(*,*) "Generated grid:", grid%n_xyz
         write(*,*) "Reference grid:", ref_nxyz
      end if

      if (any(cell_w <= cutoff .and. grid%n_xyz > 1)) then
         call test_failed(error, "Linked-cell width is smaller than cutoff radius.")
         write(*,*) "Generated cell_width:", cell_w
         write(*,*) "Cutoff:", cutoff
      end if

   end if

end subroutine test_grid_gen


subroutine test_wsc(error, mol, cutoff, cmp, ref_list, ref_nimg)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   !> Molecular structure data
   type(structure_type), intent(in) :: mol

   !> Cutoff radius
   real(wp), intent(in) :: cutoff

   !> Whether a complete or a symmetrical reduced map should be generated
   logical, intent(in) :: cmp

   !> Reference neighborlist
   integer, intent(in) :: ref_list(:)

   !> Reference array of the number of translation images
   integer, intent(in) :: ref_nimg(:)

   type(csr_list), allocatable :: list
   type(distance_screening) :: screen
   type(wignerseitz_cell) :: wsc
   integer :: iat, jat, ntr, tridx
   integer(i8) :: itr, kat
   real(wp) :: vec(3)

   allocate(list)
   call new_csr_list(list, screen, mol, error, wsc, cutoff=cutoff, complete=cmp)
   if (allocated(error)) return

   do iat = 1, mol%nat
      do kat = list%inl(iat), list%inl(iat+1) - 1
         jat = list%nlat(kat)
         ntr = wsc%nimg_list(kat)
         if (.not. any(jat == ref_list(list%inl(iat): list%inl(iat+1) - 1))) then
            call test_failed(error, "neighborlist array does not match reference.")
            print"(20a)", "Generated list:"
            print"(10i6)", list%nlat
            print"(20a)", "Reference list:"
            print"(10i6)", ref_list
            exit
         end if
         if (.not. ntr == ref_nimg(kat)) then
            call test_failed(error, &
               & "neighborlist WSC translations number array does not match " // &
               & "reference.")
            print"(20a)", "Generated translations:"
            print"(10i6)", wsc%nimg_list
            print"(20a)", "Reference translations:"
            print"(10i6)", ref_nimg
            exit
         end if
         do itr = wsc%itr_list(kat), wsc%itr_list(kat+1) - 1
            tridx = wsc%tridx_list(itr)
            vec = mol%xyz(:, jat) - mol%xyz(:, iat) &
               & + wsc%trans(:, wsc%tridx_list(itr))
            if (sum(vec**2) >= cutoff**2) then
               call test_failed(error, &
                  & "The pair in the neighborlist is outside the cutoff radius.")
               exit
            end if
         end do
      end do
   end do

end subroutine test_wsc


subroutine test_grid_fullerene_cut_1(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   integer, parameter :: ref_nxyz(3) = [ 13, 13, 13 ]

   type(structure_type) :: mol

   real(wp), parameter :: cutoff = 1.0_wp

   call get_structure(mol, "fullerene")

   call test_grid_gen(error, mol, cutoff, ref_nxyz)

end subroutine test_grid_fullerene_cut_1


subroutine test_grid_water_cut_1(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   integer, parameter :: ref_nxyz(3) = [ 1, 3, 1 ]

   type(structure_type) :: mol

   real(wp), parameter :: cutoff = 1.0_wp

   call get_structure(mol, "water")

   call test_grid_gen(error, mol, cutoff, ref_nxyz)

end subroutine test_grid_water_cut_1


subroutine test_grid_x02_114(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   integer, parameter :: ref_nxyz(3) = [ 1, 1, 3 ]

   type(structure_type) :: mol

   real(wp), parameter :: cutoff = 29.0_wp
   integer, parameter :: supercell(3) = [1, 1, 4]

   call get_structure(mol, "x02")
   call make_supercell(mol, supercell)

   call test_grid_gen(error, mol, cutoff, ref_nxyz)

end subroutine test_grid_x02_114


!> Check that every atom is in one linked cell and that all neighbors within the
!> cutoff are in the same or in adjacent cells
subroutine test_linked_cell_gen(error, mol, cutoff)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   !> Molecular structure data
   type(structure_type), intent(in) :: mol

   !> Cutoff radius
   real(wp), intent(in) :: cutoff

   type(grid_type) :: grid
   integer :: iat, jat, itr, ic, dist(3)
   real(wp) :: lat_inv(3, 3), cell_w(3), det, r2
   integer, allocatable :: head(:), nxt(:), cell(:, :)
   real(wp), allocatable :: trans(:, :)

   call compute_grid(mol, cutoff, grid, det, lat_inv, cell_w)
   if (maxval(grid%n_xyz) < 3) then
      call test_failed(error, "Structure does not spread over several linked cells")
      return
   end if

   allocate(head(grid%ncell), nxt(mol%nat), cell(3, mol%nat))
   call get_linked_cell(mol, grid%n_xyz, head, nxt, lat_inv, cell_w)

   cell(:, :) = 0
   do ic = 1, grid%ncell
      iat = head(ic)
      do while (iat > 0)
         if (any(cell(:, iat) /= 0)) then
            call test_failed(error, "Atom is linked more than once")
            return
         end if
         cell(1, iat) = mod(ic - 1, grid%n_xyz(1)) + 1
         cell(2, iat) = mod((ic - 1)/grid%n_xyz(1), grid%n_xyz(2)) + 1
         cell(3, iat) = (ic - 1)/(grid%n_xyz(1)*grid%n_xyz(2)) + 1
         iat = nxt(iat)
      end do
   end do
   if (any(cell == 0)) then
      call test_failed(error, "Atom is missing in the linked cells")
      return
   end if

   call get_lattice_points(mol%periodic, mol%lattice, 3*cutoff, trans, error)
   if (allocated(error)) return

   do iat = 1, mol%nat
      do jat = 1, iat - 1
         ! Only periodic directions connect the first and the last cell
         dist(:) = abs(cell(:, iat) - cell(:, jat))
         where (grid%pbc) dist = min(dist, grid%n_xyz - dist)
         if (all(dist <= 1)) cycle
         do itr = 1, size(trans, 2)
            r2 = sum((mol%xyz(:, iat) - mol%xyz(:, jat) - trans(:, itr))**2)
            if (r2 <= cutoff**2) then
               call test_failed(error, "Neighbors are not in adjacent linked cells")
               print "(a,2i6)", "Atoms:", iat, jat
               return
            end if
         end do
      end do
   end do

end subroutine test_linked_cell_gen


subroutine test_linked_cell_fullerene(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol

   call get_structure(mol, "fullerene")
   call test_linked_cell_gen(error, mol, 3.0_wp)

end subroutine test_linked_cell_fullerene


subroutine test_linked_cell_x02_114(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol

   call get_structure(mol, "x02")
   call make_supercell(mol, [1, 1, 4])
   call test_linked_cell_gen(error, mol, 10.0_wp)

end subroutine test_linked_cell_x02_114


subroutine test_linked_cell_slab(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol

   call get_slab(mol)
   call test_linked_cell_gen(error, mol, 3.5_wp)

end subroutine test_linked_cell_slab


subroutine test_linked_cell_wire(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol

   call get_wire(mol)
   call test_linked_cell_gen(error, mol, 3.3_wp)

end subroutine test_linked_cell_wire


!> Compare a neighborlist entry by entry against the Verlet reference built
!> with the same screening, matching both the neighbors and their translations
subroutine check_list(error, mol, cutoff, trans, cmp, screen)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   !> Molecular structure data
   type(structure_type), intent(in) :: mol

   !> Cutoff radius
   real(wp), intent(in) :: cutoff

   !> Translation vectors for all images
   real(wp), intent(in) :: trans(:, :)

   !> Whether a complete or a symmetrical reduced map should be generated
   logical, intent(in) :: cmp

   !> Screening applied to the neighborlist and the reference
   class(screening_type), intent(inout) :: screen

   type(csr_list) :: list
   integer, allocatable :: ref_ptr(:), ref_list(:), ref_nltr(:), nimg(:)
   integer :: iat, jat, ref, nref
   integer(i8) :: kat, img, imgfin
   logical :: found

   call new_csr_list(list, screen, mol, error, cutoff=cutoff, trans=trans, complete=cmp)
   if (allocated(error)) return

   allocate(ref_ptr(mol%nat + 1))
   call gen_verlet(mol, trans, cutoff, ref_ptr, ref_list, ref_nltr, cmp, screen)

   if (allocated(list%nltr)) then
      ! The translation offsets cover the complete translation map
      if (size(list%inltr) /= size(list%nlat) + 1 .or. list%inltr(1) /= 1_i8 &
         & .or. list%inltr(size(list%inltr)) /= size(list%nltr, kind=i8) + 1_i8) then
         call test_failed(error, "Translation offsets do not cover the translation map")
         return
      end if
   end if

   allocate(nimg(mol%nat))
   do iat = 1, mol%nat
      ! Reference images of every neighbor, the first entry of the reference
      ! row is the atom itself and not an image
      nimg(:) = 0
      do ref = ref_ptr(iat) + 1, ref_ptr(iat + 1) - 1
         nimg(ref_list(ref)) = nimg(ref_list(ref)) + 1
      end do

      ! The diagonal entry is present even without periodic self-images
      nref = count(nimg > 0)
      if (nimg(iat) == 0) nref = nref + 1
      call check(error, int(list%inl(iat + 1) - list%inl(iat)), nref, &
         & "Number of neighbors does not match the reference")
      if (allocated(error)) return

      call check(error, list%nlat(list%inl(iat)), iat, &
         & "Diagonal entry is not stored first in the row")
      if (allocated(error)) return

      do kat = list%inl(iat), list%inl(iat + 1) - 1
         jat = list%nlat(kat)
         if (any(list%nlat(kat + 1:list%inl(iat + 1) - 1) == jat)) then
            call test_failed(error, "Neighborlist contains duplicates")
            return
         end if
         if (jat /= iat .and. nimg(jat) == 0) then
            call test_failed(error, "Neighborlist contains a pair missing in the reference")
            print "(a,2i6)", "Atom, neighbor:", iat, jat
            return
         end if
         if (.not. allocated(list%nltr)) cycle

         ! Equal counts and no duplicates make the images identical
         imgfin = list%inltr(kat + 1) - 1
         call check(error, int(imgfin - list%inltr(kat)) + 1, nimg(jat), &
            & "Number of images does not match the reference")
         if (allocated(error)) return

         do img = list%inltr(kat), imgfin
            if (any(list%nltr(img + 1:imgfin) == list%nltr(img))) then
               call test_failed(error, "Translation is stored more than once")
               return
            end if

            found = .false.
            do ref = ref_ptr(iat) + 1, ref_ptr(iat + 1) - 1
               found = found .or. &
                  & (ref_list(ref) == jat .and. ref_nltr(ref) == list%nltr(img))
            end do
            if (.not. found) then
               call test_failed(error, "Translation does not match the reference")
               print "(a,3i6)", "Atom, neighbor, translation:", iat, jat, list%nltr(img)
               return
            end if
         end do
      end do
   end do

end subroutine check_list


!> Check the reduced and the complete neighborlist against the reference
subroutine test_list_gen(error, mol, cutoff, screen, trans)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   !> Molecular structure data
   type(structure_type), intent(in) :: mol

   !> Cutoff radius
   real(wp), intent(in) :: cutoff

   !> Screening of the neighborlist, distance screening if absent
   class(screening_type), intent(inout), optional :: screen

   !> Translation vectors, all lattice points within the cutoff if absent
   real(wp), intent(in), optional :: trans(:, :)

   type(distance_screening) :: dist
   real(wp), allocatable :: lattr(:, :)
   logical :: cmp
   integer :: imode

   if (present(trans)) then
      lattr = trans
   else if (any(mol%periodic)) then
      call get_lattice_points(mol%periodic, mol%lattice, cutoff, lattr, error)
      if (allocated(error)) return
   else
      allocate(lattr(3, 1), source=0.0_wp)
   end if

   do imode = 1, 2
      cmp = imode == 2
      if (present(screen)) then
         call check_list(error, mol, cutoff, lattr, cmp, screen)
      else
         call check_list(error, mol, cutoff, lattr, cmp, dist)
      end if
      if (allocated(error)) then
         error%message = trim(merge("complete list: ", "reduced list:  ", cmp)) &
            & // " " // error%message
         return
      end if
   end do

end subroutine test_list_gen


!> Molecule within a single linked cell
subroutine test_list_mb01(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol

   call get_structure(mol, "mindless01")
   call test_list_gen(error, mol, 29.0_wp)

end subroutine test_list_mb01


!> Molecule spread over many linked cells
subroutine test_list_fullerene_cut_5(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol

   call get_structure(mol, "fullerene")
   call test_list_gen(error, mol, 5.0_wp)

end subroutine test_list_fullerene_cut_5


!> Periodic cell much smaller than the cutoff, many periodic self images
subroutine test_list_feo2(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol

   call get_structure(mol, "feo2")
   call test_list_gen(error, mol, 29.0_wp)

end subroutine test_list_feo2


!> Elongated supercell with several linked cells along one lattice vector
subroutine test_list_x02_114(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   integer, parameter :: supercell(3) = [1, 1, 4]

   call get_structure(mol, "x02")
   call make_supercell(mol, supercell)
   call test_list_gen(error, mol, 29.0_wp)

end subroutine test_list_x02_114


subroutine test_list_slab(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol

   call get_slab(mol)
   call test_list_gen(error, mol, 3.5_wp)
   if (allocated(error)) return

   ! Wrapped atoms and three cells along the periodic directions use the
   ! direct translation lookup of the linked cells
   call wrap_to_central_cell(mol%xyz, mol%lattice, mol%periodic)
   call test_list_gen(error, mol, 3.5_wp)

end subroutine test_list_slab


subroutine test_list_wire(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol

   call get_wire(mol)
   call test_list_gen(error, mol, 6.0_wp)
   if (allocated(error)) return

   ! Wrapped atoms and three cells along the periodic direction use the
   ! direct translation lookup of the linked cells
   call wrap_to_central_cell(mol%xyz, mol%lattice, mol%periodic)
   call test_list_gen(error, mol, 3.3_wp)

end subroutine test_list_wire


!> The neighborlist does not depend on the order of the translation vectors
subroutine test_list_nacl_reordered(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp
   real(wp), allocatable :: trans(:, :)

   call get_structure(mol, "nacl")
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   ! Reverse the translations, the zero translation is no longer the first one
   trans = trans(:, size(trans, 2):1:-1)

   call test_list_gen(error, mol, cutoff, trans=trans)

end subroutine test_list_nacl_reordered


!> A single atom in a cell larger than the cutoff has no periodic self-images,
!> its diagonal entry carries an empty image list
subroutine test_single_atom_large_cell(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   type(csr_list) :: list
   type(distance_screening) :: screen
   real(wp), allocatable :: trans(:, :)

   real(wp), parameter :: cutoff = 5.0_wp
   real(wp), parameter :: xyz(3, 1) = 0.0_wp
   real(wp), parameter :: lattice(3, 3) = reshape([ &
      & 20.0_wp, 0.0_wp, 0.0_wp, &
      & 0.0_wp, 20.0_wp, 0.0_wp, &
      & 0.0_wp, 0.0_wp, 20.0_wp], &
      & [3, 3])

   call new(mol, [6], xyz, lattice=lattice, periodic=[.true., .true., .true.])
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call new_csr_list(list, screen, mol, error, cutoff=cutoff, trans=trans)
   if (allocated(error)) return

   call check(error, size(list%nlat), 1)
   if (allocated(error)) return
   call check(error, size(list%inltr), 2)
   if (allocated(error)) return
   call check(error, size(list%nltr), 0)
   if (allocated(error)) return

   call test_list_gen(error, mol, cutoff, trans=trans)

end subroutine test_single_atom_large_cell


!> A single atom in a cell smaller than the cutoff interacts only with its own
!> periodic images, all of them belong to the diagonal entry
subroutine test_single_atom_small_cell(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   type(csr_list) :: list
   type(distance_screening) :: screen
   real(wp), allocatable :: trans(:, :)

   real(wp), parameter :: cutoff = 7.0_wp
   real(wp), parameter :: xyz(3, 1) = 0.0_wp
   real(wp), parameter :: lattice(3, 3) = reshape([ &
      & 3.0_wp, 0.0_wp, 0.0_wp, &
      & 0.0_wp, 3.0_wp, 0.0_wp, &
      & 0.0_wp, 0.0_wp, 3.0_wp], &
      & [3, 3])

   call new(mol, [6], xyz, lattice=lattice, periodic=[.true., .true., .true.])
   call get_lattice_points(mol%periodic, mol%lattice, cutoff, trans, error)
   if (allocated(error)) return

   call new_csr_list(list, screen, mol, error, cutoff=cutoff, trans=trans)
   if (allocated(error)) return

   call check(error, size(list%nlat), 1)
   if (allocated(error)) return
   if (size(list%nltr) <= 1) then
      call test_failed(error, "Periodic self-images are missing.")
      return
   end if

   call test_list_gen(error, mol, cutoff, trans=trans)

end subroutine test_single_atom_small_cell


subroutine test_feo2_wsc(error)
   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   real(wp), parameter :: cutoff = 29.0_wp

   ! Reference neighborlist
   integer, parameter :: ref_list(6) = [1, 3, 2, 2, 3, 3]
   ! Reference array of the number of translation images
   integer, parameter :: ref_nimg(6) = [6, 3, 3, 6, 3, 6]

   call get_structure(mol, "feo2")
   call test_wsc(error, mol, cutoff, .false., ref_list, ref_nimg)

end subroutine test_feo2_wsc


!> Compare the CSR Wigner-Seitz images with the dense Wigner-Seitz cell
subroutine test_wsc_parity_gen(error, mol, cutoff)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   !> Molecular structure data
   type(structure_type), intent(in) :: mol

   !> Cutoff radius
   real(wp), intent(in) :: cutoff

   type(csr_list) :: list
   type(distance_screening) :: screen
   type(wignerseitz_cell) :: dense, wsc
   integer :: iat, jat, img, jmg, nimg, nref
   integer(i8) :: kat, itr
   real(wp) :: rij(3), vec(3), ref(3), r2
   logical :: found

   call new_wignerseitz_cell(dense, mol, error)
   if (allocated(error)) return

   call new_csr_list(list, screen, mol, error, wsc, cutoff=cutoff, complete=.true.)
   if (allocated(error)) return

   do iat = 1, mol%nat
      ! Every pair whose nearest image lies within the cutoff must be listed
      nref = 0
      do jat = 1, mol%nat
         if (jat == iat .or. dense%nimg(jat, iat) == 0) cycle
         rij = mol%xyz(:, iat) - mol%xyz(:, jat)
         r2 = sum((rij - dense%trans(:, dense%tridx(1, jat, iat)))**2)
         if (r2 <= cutoff**2) nref = nref + 1
      end do
      call check(error, int(list%inl(iat + 1) - list%inl(iat)) - 1, nref)
      if (allocated(error)) return

      do kat = list%inl(iat), list%inl(iat + 1) - 1
         jat = list%nlat(kat)
         nimg = wsc%nimg_list(kat)
         ! Diagonal entries carry no images if the self images lie beyond the cutoff
         if (jat == iat .and. nimg == 0) cycle

         call check(error, nimg, dense%nimg(jat, iat))
         if (allocated(error)) return

         ! Compare the physical image vectors, which are independent of the
         ! translation ordering
         rij = mol%xyz(:, iat) - mol%xyz(:, jat)
         do img = 0, nimg - 1
            itr = wsc%itr_list(kat) + img
            vec = rij - wsc%trans(:, wsc%tridx_list(itr))
            found = .false.
            do jmg = 1, dense%nimg(jat, iat)
               ref = rij - dense%trans(:, dense%tridx(jmg, jat, iat))
               found = found .or. maxval(abs(vec - ref)) < thr2
            end do
            if (.not. found) then
               call test_failed(error, "CSR Wigner-Seitz image not selected by dense cell")
               return
            end if
         end do
      end do
   end do

end subroutine test_wsc_parity_gen


subroutine test_wsc_parity_skewed(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol

   integer, parameter :: nat = 3
   integer, parameter :: num(nat) = [6, 8, 1]
   real(wp), parameter :: xyz(3, nat) = reshape([ &
      &  0.0_wp, 0.0_wp, 0.0_wp, &
      & 12.5_wp, 0.5_wp, 0.0_wp, &
      & -7.3_wp, 0.9_wp, 11.2_wp], &
      & [3, nat])
   real(wp), parameter :: lattice(3, 3) = reshape([ &
      &  5.0_wp, 0.0_wp, 0.0_wp, &
      & 25.0_wp, 1.0_wp, 0.0_wp, &
      &  0.0_wp, 0.0_wp, 5.0_wp], &
      & [3, 3])

   ! Strongly skewed cell, nearest images lie several translations away
   call new(mol, num, xyz, lattice=lattice, periodic=[.true., .true., .true.])
   call test_wsc_parity_gen(error, mol, 29.0_wp)

end subroutine test_wsc_parity_skewed


subroutine test_wsc_parity_dense_images(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol

   integer, parameter :: nat = 2
   integer, parameter :: num(nat) = [6, 8]
   real(wp), parameter :: xyz(3, nat) = reshape([ &
      & 0.0_wp, 0.0_wp, 0.0_wp, &
      & 0.125_wp, 0.125_wp, 0.05_wp], &
      & [3, nat])
   real(wp), parameter :: lattice(3, 3) = reshape([ &
      & 0.25_wp, 0.0_wp, 0.0_wp, &
      & 0.0_wp, 0.25_wp, 0.0_wp, &
      & 0.0_wp, 0.0_wp, 0.25_wp], &
      & [3, 3])

   ! Small cubic cell, more than 27 images compete within the switching interval
   call new(mol, num, xyz, lattice=lattice, periodic=[.true., .true., .true.])
   call test_wsc_parity_gen(error, mol, 29.0_wp)

end subroutine test_wsc_parity_dense_images


!> Slab periodic in two directions with unwrapped atoms spread perpendicular
!> to the periodic plane, the nonperiodic lattice vector is zero. Atoms 1 and 3
!> are neighbors across a periodic boundary of the central cell.
subroutine get_slab(mol)

   !> Molecular structure data
   type(structure_type), intent(out) :: mol

   integer, parameter :: nat = 8
   integer, parameter :: num(nat) = [6, 8, 1, 1, 6, 8, 1, 7]
   real(wp), parameter :: xyz(3, nat) = reshape([ &
      &  0.5_wp,  0.3_wp,  0.0_wp, &
      &  3.1_wp,  1.8_wp,  2.5_wp, &
      & 23.3_wp,  0.8_wp, -1.2_wp, &
      & -5.6_wp,  7.7_wp,  6.8_wp, &
      &  8.0_wp, -9.5_wp, 12.3_wp, &
      &  2.2_wp, 20.1_wp, 18.9_wp, &
      & 10.1_wp,  5.5_wp, 25.0_wp, &
      & -1.3_wp, -2.6_wp, 29.4_wp], &
      & [3, nat])
   real(wp), parameter :: lattice(3, 3) = reshape([ &
      & 12.4_wp, 0.0_wp, 0.0_wp, &
      & 6.2_wp, 10.7387_wp, 0.0_wp, &
      & 0.0_wp, 0.0_wp, 0.0_wp], &
      & [3, 3])

   call new(mol, num, xyz, lattice=lattice, periodic=[.true., .true., .false.])

end subroutine get_slab


!> Wire periodic along the second lattice vector with unwrapped atoms, the
!> nonperiodic lattice vectors are zero and arbitrary. Atoms 1 and 7 are
!> neighbors across a periodic boundary of the central cell.
subroutine get_wire(mol)

   !> Molecular structure data
   type(structure_type), intent(out) :: mol

   integer, parameter :: nat = 8
   integer, parameter :: num(nat) = [6, 8, 1, 1, 6, 8, 1, 7]
   real(wp), parameter :: xyz(3, nat) = reshape([ &
      &  0.0_wp,  0.0_wp,  0.0_wp, &
      &  1.5_wp, -0.5_wp,  2.0_wp, &
      &  7.2_wp,  9.1_wp, -1.5_wp, &
      & -4.0_wp, -7.5_wp,  3.3_wp, &
      &  2.5_wp,  1.0_wp, -6.0_wp, &
      & 13.0_wp, 15.5_wp,  4.4_wp, &
      & -7.0_wp, -8.5_wp,  0.8_wp, &
      &  5.5_wp, -2.2_wp, -3.7_wp], &
      & [3, nat])
   real(wp), parameter :: lattice(3, 3) = reshape([ &
      & 0.0_wp, 0.0_wp, 0.0_wp, &
      & 6.0_wp, 8.0_wp, 0.0_wp, &
      & 0.0_wp, 0.0_wp, 60.0_wp], &
      & [3, 3])

   call new(mol, num, xyz, lattice=lattice, periodic=[.false., .true., .false.])

end subroutine get_wire


subroutine test_wsc_parity_slab(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol

   ! Cutoffs giving three, two, and one linked cells along the periodic directions
   call get_slab(mol)
   call test_wsc_parity_gen(error, mol, 3.5_wp)
   if (allocated(error)) return

   call test_wsc_parity_gen(error, mol, 5.0_wp)
   if (allocated(error)) return

   call test_wsc_parity_gen(error, mol, 29.0_wp)

end subroutine test_wsc_parity_slab


subroutine test_wsc_parity_wire(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol

   call get_wire(mol)
   call test_wsc_parity_gen(error, mol, 6.0_wp)

end subroutine test_wsc_parity_wire


!> Reject pairs containing the excluded element, otherwise screen by distance
subroutine check_pair_element(self, mol, iatom, jatom, r2, include)

   !> Element screening instance
   class(element_screening), intent(in) :: self

   !> Structure type
   type(structure_type), intent(in) :: mol

   !> Index of the first atom
   integer, intent(in) :: iatom

   !> Index of the second atom
   integer, intent(in) :: jatom

   !> Squared distance between the two atoms
   real(wp), intent(in) :: r2

   !> Return true if the pair should be included
   logical, intent(out) :: include

   call self%distance_screening%check_pair(mol, iatom, jatom, r2, include)
   include = include .and. mol%num(mol%id(iatom)) /= self%exclude &
      & .and. mol%num(mol%id(jatom)) /= self%exclude

end subroutine check_pair_element


!> Include a pair within the user-defined distance threshold
subroutine check_pair_radius(self, mol, iatom, jatom, r2, include)

   !> Radius screening instance
   class(radius_screening), intent(in) :: self

   !> Structure type
   type(structure_type), intent(in) :: mol

   !> Index of the first atom
   integer, intent(in) :: iatom

   !> Index of the second atom
   integer, intent(in) :: jatom

   !> Squared distance between the two atoms
   real(wp), intent(in) :: r2

   !> Return true if the pair should be included
   logical, intent(out) :: include

   include = r2 <= self%thresh

end subroutine check_pair_radius


!> Reject every pair
subroutine check_pair_reject(self, mol, iatom, jatom, r2, include)

   !> Reject screening instance
   class(reject_screening), intent(in) :: self

   !> Structure type
   type(structure_type), intent(in) :: mol

   !> Index of the first atom
   integer, intent(in) :: iatom

   !> Index of the second atom
   integer, intent(in) :: jatom

   !> Squared distance between the two atoms
   real(wp), intent(in) :: r2

   !> Return true if the pair should be included
   logical, intent(out) :: include

   include = .false.

end subroutine check_pair_reject


!> Compare a screened Wigner-Seitz neighborlist against the dense
!> Wigner-Seitz cell with the screening applied to the nearest images
subroutine test_screen_wsc_gen(error, mol, cutoff, screen)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   !> Molecular structure data
   type(structure_type), intent(in) :: mol

   !> Cutoff radius
   real(wp), intent(in) :: cutoff

   !> Screening applied to the neighborlist and the reference
   class(screening_type), intent(inout) :: screen

   type(csr_list) :: list
   type(wignerseitz_cell) :: dense, wsc
   integer :: iat, jat, nimg, nref, nexp
   integer(i8) :: kat
   real(wp) :: rij(3), r2
   logical :: include

   call new_wignerseitz_cell(dense, mol, error)
   if (allocated(error)) return

   call new_csr_list(list, screen, mol, error, wsc, cutoff=cutoff, complete=.true.)
   if (allocated(error)) return

   do iat = 1, mol%nat
      ! Every screened pair whose nearest image lies within the cutoff is listed
      nref = 0
      do jat = 1, mol%nat
         if (jat == iat .or. dense%nimg(jat, iat) == 0) cycle
         rij = mol%xyz(:, iat) - mol%xyz(:, jat)
         r2 = sum((rij - dense%trans(:, dense%tridx(1, jat, iat)))**2)
         if (r2 > cutoff**2) cycle
         call screen%check_pair(mol, iat, jat, r2, include)
         if (include) nref = nref + 1
      end do
      call check(error, int(list%inl(iat + 1) - list%inl(iat)) - 1, nref, &
         & "Number of neighbors does not match the screened reference")
      if (allocated(error)) return

      do kat = list%inl(iat), list%inl(iat + 1) - 1
         jat = list%nlat(kat)
         nimg = wsc%nimg_list(kat)

         ! The image offsets must agree with the stored image count
         call check(error, int(wsc%itr_list(kat + 1) - wsc%itr_list(kat)), nimg, &
            & "Image offsets do not match the image count of a pair")
         if (allocated(error)) return

         ! Expected image count, zero if the nearest image is screened out
         nexp = 0
         if (dense%nimg(jat, iat) > 0) then
            rij = mol%xyz(:, iat) - mol%xyz(:, jat)
            r2 = sum((rij - dense%trans(:, dense%tridx(1, jat, iat)))**2)
            call screen%check_pair(mol, iat, jat, r2, include)
            if (include .and. r2 <= cutoff**2) nexp = dense%nimg(jat, iat)
         end if
         if (jat /= iat .and. nexp == 0) then
            call test_failed(error, "Screened Wigner-Seitz list contains a rejected pair")
            print "(a,2i6)", "Atom, neighbor:", iat, jat
            return
         end if

         call check(error, nimg, nexp, &
            & "Image count does not match the screened dense Wigner-Seitz cell")
         if (allocated(error)) return
      end do
   end do

end subroutine test_screen_wsc_gen


!> The distance screening threshold follows the cutoff, also for extended
!> types, while other screenings keep their user-defined threshold
subroutine test_screen_distance_thresh(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   type(csr_list) :: list
   type(distance_screening) :: dist
   type(element_screening) :: elem
   type(radius_screening) :: radius
   real(wp), parameter :: cutoff = 7.0_wp

   call get_structure(mol, "feo2")

   dist%thresh = 1.0_wp
   call new_csr_list(list, dist, mol, error, cutoff=cutoff)
   if (allocated(error)) return

   call check(error, dist%thresh, cutoff**2, thr=thr, &
      & message="Distance screening threshold is not the squared cutoff")
   if (allocated(error)) return

   elem%thresh = 1.0_wp
   call new_csr_list(list, elem, mol, error, cutoff=cutoff)
   if (allocated(error)) return

   call check(error, elem%thresh, cutoff**2, thr=thr, &
      & message="Extended distance screening threshold is not the squared cutoff")
   if (allocated(error)) return

   radius%thresh = 4.0_wp
   call new_csr_list(list, radius, mol, error, cutoff=cutoff)
   if (allocated(error)) return

   call check(error, radius%thresh, 4.0_wp, thr=thr, &
      & message="User-defined screening threshold was overwritten")

end subroutine test_screen_distance_thresh


!> Element screening on a molecule spread over several linked cells
subroutine test_screen_element_mb01(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   type(element_screening) :: screen

   call get_structure(mol, "mindless01")

   ! Remove every pair with a hydrogen atom
   screen%exclude = 1
   call test_list_gen(error, mol, 5.0_wp, screen)

end subroutine test_screen_element_mb01


!> Element screening rejecting the periodic self images of an element
subroutine test_screen_element_feo2(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   type(element_screening) :: screen

   call get_structure(mol, "feo2")

   ! Remove every pair with an oxygen atom
   screen%exclude = 8
   call test_list_gen(error, mol, 12.0_wp, screen)

end subroutine test_screen_element_feo2


!> User-defined threshold well below the cutoff of the linked cells
subroutine test_screen_radius_nacl(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   type(radius_screening) :: screen

   call get_structure(mol, "nacl")

   screen%thresh = 6.0_wp**2
   call test_list_gen(error, mol, 15.0_wp, screen)

end subroutine test_screen_radius_nacl


!> Rejecting every pair leaves only the diagonal, also for periodic self images
subroutine test_screen_reject_feo2(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   type(reject_screening) :: screen

   call get_structure(mol, "feo2")
   call test_list_gen(error, mol, 12.0_wp, screen)

end subroutine test_screen_reject_feo2


!> Screened Wigner-Seitz list, the diagonal of the oxygen atoms is rejected
!> together with its periodic self images
subroutine test_screen_wsc_element_feo2(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   type(element_screening) :: screen

   call get_structure(mol, "feo2")

   screen%exclude = 8
   call test_screen_wsc_gen(error, mol, 29.0_wp, screen)

end subroutine test_screen_wsc_element_feo2


!> Compare a reduced neighborlist against the list built with the same screening,
!> both searches use the same grid and give the same order of the entries
subroutine test_reduce_gen(error, mol, cutoff, screen)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   !> Molecular structure data
   type(structure_type), intent(in) :: mol

   !> Cutoff radius of the initial list
   real(wp), intent(in) :: cutoff

   !> Screening applied to the initial list
   class(screening_type), intent(inout) :: screen

   type(csr_list) :: list, ref, reduced
   type(distance_screening) :: dist
   integer :: imode

   do imode = 1, 2
      call new_csr_list(list, dist, mol, error, cutoff=cutoff, complete=imode == 2)
      if (allocated(error)) return

      call new_csr_list(ref, screen, mol, error, cutoff=cutoff, complete=imode == 2)
      if (allocated(error)) return

      call reduce_list(list, screen, mol, reduced)

      if (size(reduced%nlat) >= size(list%nlat)) then
         call test_failed(error, "Screening does not reduce the neighborlist")
         return
      end if

      call check(error, reduced%complete .eqv. list%complete, &
         & "Reduced list changes between half and complete")
      if (allocated(error)) return

      call check(error, size(reduced%nlat), size(ref%nlat), &
         & "Number of entries does not match the reference")
      if (allocated(error)) return

      if (any(reduced%inl /= ref%inl) .or. any(reduced%nlat /= ref%nlat)) then
         call test_failed(error, "Neighbors do not match the reference")
         return
      end if

      call check(error, allocated(reduced%nltr), any(mol%periodic), &
         & "Images are not stored for periodic systems only")
      if (allocated(error)) return

      if (.not. allocated(reduced%nltr)) cycle
      call check(error, size(reduced%nltr), size(ref%nltr), &
         & "Number of images does not match the reference")
      if (allocated(error)) return

      if (any(reduced%inltr /= ref%inltr) .or. any(reduced%nltr /= ref%nltr) &
         & .or. any(abs(reduced%trans - ref%trans) > thr)) then
         call test_failed(error, "Images do not match the reference")
         return
      end if
   end do

end subroutine test_reduce_gen


!> Molecular neighborlist without the pairs of one element
subroutine test_reduce_element_mb01(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   type(element_screening) :: screen

   call get_structure(mol, "mindless01")

   screen%exclude = 1
   call test_reduce_gen(error, mol, 15.0_wp, screen)

end subroutine test_reduce_element_mb01


!> Reduction of the cutoff in a periodic system
subroutine test_reduce_radius_nacl(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   type(radius_screening) :: screen

   call get_structure(mol, "nacl")
   call make_supercell(mol, [2, 2, 2])

   screen%thresh = 6.0_wp**2
   call test_reduce_gen(error, mol, 15.0_wp, screen)

end subroutine test_reduce_radius_nacl


!> Reduction of the cutoff in a system with two periodic directions
subroutine test_reduce_radius_slab(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   type(radius_screening) :: screen

   call get_slab(mol)

   screen%thresh = 3.5_wp**2
   call test_reduce_gen(error, mol, 12.0_wp, screen)

end subroutine test_reduce_radius_slab


!> Rejecting every pair leaves only the diagonal without periodic self images
subroutine test_reduce_reject_feo2(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol
   type(reject_screening) :: screen

   call get_structure(mol, "feo2")
   call test_reduce_gen(error, mol, 12.0_wp, screen)

end subroutine test_reduce_reject_feo2


!> Regression test for reusing a wignerseitz_cell across new_csr_list calls
subroutine test_wsc_reuse(error)
   type(error_type), allocatable, intent(out) :: error
   type(structure_type) :: mol
   type(csr_list) :: list
   type(distance_screening) :: screen
   type(wignerseitz_cell) :: wsc

   call get_structure(mol, "nacl")
   call new_csr_list(list, screen, mol, error, wsc=wsc, cutoff=5.0_wp)
   if (allocated(error)) return
   call new_csr_list(list, screen, mol, error, wsc=wsc, cutoff=29.0_wp)
   if (allocated(error)) return
   if (any(wsc%nimg_list /= [12, 6, 12])) then
      call test_failed(error, "Unexpected image counts after reusing wignerseitz_cell")
      return
   end if

   mol%nat = 0
   call new_csr_list(list, screen, mol, error, wsc=wsc, cutoff=5.0_wp)
   if (allocated(error)) return
   call check(error, size(wsc%nimg_list), 0)

end subroutine test_wsc_reuse


!> Index arrays of an empty structure are allocated with zero size
subroutine test_empty_structure(error)
   type(error_type), allocatable, intent(out) :: error
   type(structure_type) :: mol
   type(csr_list) :: list
   type(distance_screening) :: screen

   call get_structure(mol, "nacl")
   mol%nat = 0
   call new_csr_list(list, screen, mol, error, cutoff=5.0_wp)
   if (allocated(error)) return
   if (.not.allocated(list%nlat) .or. .not.allocated(list%nltr) &
      & .or. .not.allocated(list%inltr)) then
      call test_failed(error, "Index arrays of an empty structure are not allocated")
      return
   end if
   call check(error, size(list%nlat) + size(list%nltr), 0)
   if (allocated(error)) return
   call check(error, size(list%inltr), 1)

end subroutine test_empty_structure


end module test_csrlist
