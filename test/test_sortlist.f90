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

!> Unit tests for sorted neighbor lists
module test_sortlist
   use mctc_csrlist, only : csr_list, new_csr_list, distance_screening, &
      & sort_neighborlist, find_lower_start
   use mctc_env, only : wp, i8
   use mctc_env_testing, only : new_unittest, unittest_type, error_type, &
      & test_failed
   use mctc_io_structure, only : structure_type
   use mctc_wignerseitz, only : wignerseitz_cell
   use testsuite_structure, only : get_structure
   implicit none
   private

   public :: collect_sortlist

contains

!> Collect all exported unit tests
subroutine collect_sortlist(testsuite)

   !> Collection of tests
   type(unittest_type), allocatable, intent(out) :: testsuite(:)

   testsuite = [ &
      & new_unittest("sorted-list-fullerene", test_sorted_list_fullerene), &
      & new_unittest("sorted-list-x02", test_sorted_list_x02), &
      & new_unittest("half-list-fullerene", test_half_list_fullerene), &
      & new_unittest("half-list-x02", test_half_list_x02) &
      & ]

end subroutine collect_sortlist

!> Check the rows of a sorted list against the unsorted list: the atom itself
!> first, its neighbors in descending order with the same translations, and the
!> start of the neighbors of lower index
subroutine check_sorted(error, ref, list)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   !> Unsorted neighbor list
   type(csr_list), intent(in) :: ref

   !> Sorted neighbor list
   type(csr_list), intent(in) :: list

   integer :: iat, nat
   integer(i8) :: kat, lat

   nat = size(ref%inl) - 1
   if (any(list%inl /= ref%inl)) then
      call test_failed(error, "Row offsets of the sorted list changed")
      return
   end if

   do iat = 1, nat
      if (list%nlat(list%inl(iat)) /= iat) then
         call test_failed(error, "Row of the sorted list does not start with the atom")
         return
      end if
      do kat = list%inl(iat) + 2, list%inl(iat + 1) - 1
         if (list%nlat(kat) > list%nlat(kat - 1)) then
            call test_failed(error, "Neighbors of the sorted list are not descending")
            return
         end if
      end do

      lat = find_lower_start(list, iat)
      if (any(list%nlat(list%inl(iat):lat - 1) < iat) &
         & .or. any(list%nlat(lat:list%inl(iat + 1) - 1) >= iat)) then
         call test_failed(error, "Wrong start of the neighbors of lower index")
         return
      end if

      ! Each neighbor of the unsorted row is in the sorted row with its images
      do kat = ref%inl(iat), ref%inl(iat + 1) - 1
         lat = find_entry(list, iat, ref%nlat(kat))
         if (lat == 0) then
            call test_failed(error, "Entries of a row changed by the sorting")
            return
         end if
         if (.not. allocated(ref%nltr)) cycle
         if (.not. same_images(ref%inltr, ref%nltr, kat, list%inltr, list%nltr, lat)) then
            call test_failed(error, "Translations of an entry changed")
            return
         end if
      end do
   end do

end subroutine check_sorted

!> Position of a neighbor in the row of an atom, zero if it is not listed
pure function find_entry(list, iat, jat) result(kat)

   !> Neighborlist
   type(csr_list), intent(in) :: list

   !> Atom of the row
   integer, intent(in) :: iat

   !> Neighbor to search
   integer, intent(in) :: jat

   !> Position of the neighbor
   integer(i8) :: kat

   kat = findloc(list%nlat(list%inl(iat):list%inl(iat + 1) - 1), jat, 1, kind=i8)
   if (kat > 0) kat = kat + list%inl(iat) - 1

end function find_entry

!> Whether two entries of image lists hold the same images in the same order
pure function same_images(offset1, image1, kat1, offset2, image2, kat2) result(same)

   !> Offset of each entry in the first image list
   integer(i8), intent(in) :: offset1(:)

   !> First image list
   integer, intent(in) :: image1(:)

   !> Entry of the first list
   integer(i8), intent(in) :: kat1

   !> Offset of each entry in the second image list
   integer(i8), intent(in) :: offset2(:)

   !> Second image list
   integer, intent(in) :: image2(:)

   !> Entry of the second list
   integer(i8), intent(in) :: kat2

   !> Images are the same
   logical :: same

   same = offset1(kat1 + 1) - offset1(kat1) == offset2(kat2 + 1) - offset2(kat2)
   if (same) same = all(image1(offset1(kat1):offset1(kat1 + 1) - 1) &
      & == image2(offset2(kat2):offset2(kat2 + 1) - 1))

end function same_images

!> The upper triangles of the rows of a sorted complete list of a molecule
!> hold the entries of the half list
subroutine test_sorted_list_fullerene(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   real(wp), parameter :: cutoff = 10.0_wp
   type(structure_type) :: mol
   type(distance_screening) :: screen
   type(csr_list) :: ref, list, half
   integer :: iat

   call get_structure(mol, "fullerene")
   call new_csr_list(ref, screen, mol, error, cutoff=cutoff, complete=.true.)
   if (allocated(error)) return
   call new_csr_list(half, screen, mol, error, cutoff=cutoff)
   if (allocated(error)) return

   list = ref
   call sort_neighborlist(list)
   call check_sorted(error, ref, list)
   if (allocated(error)) return

   do iat = 1, mol%nat
      if (find_lower_start(list, iat) - list%inl(iat) &
         & /= half%inl(iat + 1) - half%inl(iat)) then
         call test_failed(error, "Upper triangle of a row differs from the half list")
         return
      end if
   end do

end subroutine test_sorted_list_fullerene

!> Sorted complete lists of a periodic structure, the translations and the
!> Wigner-Seitz images move with their entries
subroutine test_sorted_list_x02(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   real(wp), parameter :: cutoff = 12.0_wp
   type(structure_type) :: mol
   type(distance_screening) :: screen
   type(csr_list) :: ref, list
   type(wignerseitz_cell) :: wscref, wsc
   integer :: iat, nimg
   integer(i8) :: kat, lat

   call get_structure(mol, "x02")

   ! An entry for each neighbor with all its images within the cutoff
   call new_csr_list(ref, screen, mol, error, cutoff=cutoff, complete=.true.)
   if (allocated(error)) return
   list = ref
   call sort_neighborlist(list)
   call check_sorted(error, ref, list)
   if (allocated(error)) return

   ! An entry for each neighbor with its Wigner-Seitz images
   call new_csr_list(ref, screen, mol, error, wscref, cutoff, complete=.true.)
   if (allocated(error)) return
   list = ref
   wsc = wscref
   call sort_neighborlist(list, wsc)
   call check_sorted(error, ref, list)
   if (allocated(error)) return

   do iat = 1, mol%nat
      do kat = list%inl(iat), list%inl(iat + 1) - 1
         lat = find_entry(ref, iat, list%nlat(kat))
         nimg = int(wsc%itr_list(kat + 1) - wsc%itr_list(kat))
         if (wsc%nimg_list(kat) /= nimg .or. wscref%nimg_list(lat) /= nimg) then
            call test_failed(error, "Number of images of an entry changed")
            return
         end if
         if (.not. same_images(wscref%itr_list, wscref%tridx_list, lat, &
            & wsc%itr_list, wsc%tridx_list, kat)) then
            call test_failed(error, "Images of an entry changed")
            return
         end if
      end do
   end do

end subroutine test_sorted_list_x02

!> Compare the completed pattern of a half list with the complete list
subroutine check_half(error, mol, cutoff)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   !> Molecular structure data
   type(structure_type), intent(in) :: mol

   !> Realspace cutoff
   real(wp), intent(in) :: cutoff

   type(distance_screening) :: screen
   type(csr_list) :: list, half, full

   call new_csr_list(list, screen, mol, error, cutoff=cutoff, complete=.true.)
   if (allocated(error)) return

   call new_csr_list(half, screen, mol, error, cutoff=cutoff)
   if (allocated(error)) return

   call sort_neighborlist(list)
   call half%get_complete_pattern(full)
   if (size(full%nlat) /= size(list%nlat)) then
      call test_failed(error, "Completed half list has a wrong number of entries")
      return
   end if
   if (any(full%inl /= list%inl) .or. any(full%nlat /= list%nlat)) then
      call test_failed(error, "Completed half list differs from the complete list")
      return
   end if

end subroutine check_half

subroutine test_half_list_fullerene(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol

   call get_structure(mol, "fullerene")
   call check_half(error, mol, 5.0_wp)

end subroutine test_half_list_fullerene

subroutine test_half_list_x02(error)

   !> Error handling
   type(error_type), allocatable, intent(out) :: error

   type(structure_type) :: mol

   call get_structure(mol, "x02")
   call check_half(error, mol, 8.0_wp)

end subroutine test_half_list_x02

end module test_sortlist
