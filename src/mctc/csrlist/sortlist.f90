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

!> @file mctc/csrlist/sortlist.f90
!> In-place sorting of the rows of a neighborlist.

!> Sorts the neighbors in each row of a neighborlist in descending order of
!> their index, the atom itself stays first:
!>
!>   row i = i | neighbors j >= i, descending | neighbors j < i, descending
!>
!> The first part of each row of a sorted complete list is the upper triangle
!> of the neighbor map, which serves as a half list, the neighbors of lower
!> index start at `find_lower_start(list, i)`.
module mctc_csrlist_sortlist
   use mctc_csrlist_type, only : csr_list
   use mctc_env, only : i8
   use mctc_wignerseitz, only : wignerseitz_cell
   implicit none
   private

   public :: sort_neighborlist, find_lower_start

contains

!> Sort the neighbors of each atom in descending order of their index, the
!> atom itself stays first in its row. The rows are sorted in place, the
!> translations and the Wigner-Seitz images of the entries move with them.
subroutine sort_neighborlist(list, wsc)

   !> Neighborlist, its rows are sorted on exit
   type(csr_list), intent(inout) :: list

   !> Wigner-Seitz cell with the images of the entries of the list
   type(wignerseitz_cell), intent(inout), optional :: wsc

   integer :: iat, nat, nrow, nmax, k
   integer(i8) :: first, last, kat
   logical :: use_wsc
   integer, allocatable :: perm(:)
   integer(i8), allocatable :: key(:), work(:)

   nat = size(list%inl) - 1
   use_wsc = .false.
   if (present(wsc)) then
      if (allocated(wsc%nimg_list)) then
         use_wsc = size(wsc%nimg_list, kind=i8) == size(list%nlat, kind=i8)
      end if
   end if

   nmax = 0
   do iat = 1, nat
      nmax = max(nmax, int(list%inl(iat + 1) - list%inl(iat)))
   end do

   !$omp parallel default(none) &
   !$omp shared(list, wsc, nat, nmax, use_wsc) &
   !$omp private(iat, nrow, k, first, last, kat, perm, key, work)
   allocate(key(nmax), work(nmax), perm(nmax))
   !$omp do schedule(runtime)
   do iat = 1, nat
      ! Neighbors of the atom, without the atom itself
      first = list%inl(iat) + 1
      last = list%inl(iat + 1) - 1
      nrow = int(last - first) + 1
      if (nrow < 2) cycle

      ! The neighbor in the upper bits orders the keys, the lower bits keep
      ! its position in the unsorted row
      do k = 1, nrow
         key(k) = shiftl(int(list%nlat(first + k - 1), i8), 32) + int(k, i8)
      end do
      call sort_descending(key(:nrow), work(:nrow))
      do k = 1, nrow
         list%nlat(first + k - 1) = int(shiftr(key(k), 32))
         perm(k) = int(iand(key(k), maskr(32, i8)))
      end do

      if (allocated(list%nltr)) then
         call reorder_images(perm(:nrow), first, list%inltr, list%nltr)
      end if

      if (use_wsc) then
         call reorder_images(perm(:nrow), first, wsc%itr_list, wsc%tridx_list)
         do kat = first, last
            wsc%nimg_list(kat) = int(wsc%itr_list(kat + 1) - wsc%itr_list(kat))
         end do
      end if
   end do
   !$omp end do
   deallocate(key, work, perm)
   !$omp end parallel

end subroutine sort_neighborlist

!> Move the images of the neighbors in one row to their sorted position
pure subroutine reorder_images(perm, first, offset, tridx)

   !> Unsorted position in the row of each sorted neighbor
   integer, intent(in) :: perm(:)

   !> Entry of the first neighbor of the row in the neighborlist
   integer(i8), intent(in) :: first

   !> Offset of each neighborlist entry in the image list
   integer(i8), intent(inout) :: offset(:)

   !> Translation index of each image
   integer, intent(inout) :: tridx(:)

   integer :: k
   integer(i8) :: old, new, nimg
   integer, allocatable :: tridx_old(:)
   integer(i8), allocatable :: offset_old(:)

   offset_old = offset(first:first + size(perm))
   tridx_old = tridx(offset_old(1):offset_old(size(perm) + 1) - 1)

   new = offset_old(1)
   do k = 1, size(perm)
      old = offset_old(perm(k)) - offset_old(1)
      nimg = offset_old(perm(k) + 1) - offset_old(perm(k))
      offset(first + k - 1) = new
      tridx(new:new + nimg - 1) = tridx_old(old + 1:old + nimg)
      new = new + nimg
   end do

end subroutine reorder_images

!> Sort keys in descending order by a bottom-up merge sort.
pure subroutine sort_descending(key, work)

   !> Keys to sort
   integer(i8), intent(inout) :: key(:)

   !> Workspace of the size of the keys
   integer(i8), intent(out) :: work(:)

   integer :: n, width, lo, mid, hi, i, j, k

   n = size(key)
   width = 1
   do while (width < n)
      do lo = 1, n, 2 * width
         mid = min(lo + width - 1, n)
         hi = min(lo + 2 * width - 1, n)
         i = lo
         j = mid + 1
         k = lo
         do while (i <= mid .and. j <= hi)
            if (key(j) > key(i)) then
               work(k) = key(j)
               j = j + 1
            else
               work(k) = key(i)
               i = i + 1
            end if
            k = k + 1
         end do
         work(k:k + mid - i) = key(i:mid)
         k = k + mid - i + 1
         work(k:k + hi - j) = key(j:hi)
      end do
      key(:n) = work(:n)
      width = 2 * width
   end do

end subroutine sort_descending

!> Position of the first neighbor of lower index
pure function find_lower_start(list, iat) result(kat)

   !> Sorted neighborlist
   type(csr_list), intent(in) :: list

   !> Atom of the row
   integer, intent(in) :: iat

   !> Position of the first neighbor of lower index
   integer(i8) :: kat

   do kat = list%inl(iat) + 1, list%inl(iat + 1) - 1
      if (list%nlat(kat) < iat) exit
   end do

end function find_lower_start

end module mctc_csrlist_sortlist
