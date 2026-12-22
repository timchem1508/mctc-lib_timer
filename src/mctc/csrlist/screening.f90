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

!> @file mctc/csrlist/screening.f90
!> Provides the screening criteria for the construction of a neighborlist.

!> Screening deciding which atom pairs enter the neighborlist
module mctc_csrlist_screening
   use mctc_env, only : wp
   use mctc_io, only : structure_type
   implicit none
   private

   public :: screening_type, distance_screening


   !> Screening criterion applied to every candidate pair of the neighborlist
   type, abstract :: screening_type

      !> Screening threshold for the neighborlist
      real(wp) :: thresh
   contains

      !> Check if a pair of atoms should be included in the neighborlist
      procedure(check_pair), deferred :: check_pair

   end type screening_type

   abstract interface
      !> Check if a pair of atoms should be included in the neighborlist
      subroutine check_pair(self, mol, iatom, jatom, r2, include)
         import :: screening_type, wp, structure_type

         !> Screening instance
         class(screening_type), intent(in) :: self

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

      end subroutine check_pair
   end interface

   !> Screening by the interatomic distance, the threshold is set to the
   !> squared cutoff of the neighborlist on construction
   type, extends(screening_type) :: distance_screening
   contains

      !> Include pairs within the cutoff radius
      procedure :: check_pair => check_pair_distance

   end type distance_screening


contains


!> Include a pair of atoms if it lies within the cutoff radius
subroutine check_pair_distance(self, mol, iatom, jatom, r2, include)

   !> Distance screening type instance
   class(distance_screening), intent(in) :: self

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

end subroutine check_pair_distance


end module mctc_csrlist_screening
