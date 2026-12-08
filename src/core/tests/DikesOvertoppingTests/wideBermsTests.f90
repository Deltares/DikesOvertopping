! Copyright (C) Stichting Deltares and State of the Netherlands 2025. All rights reserved.
!
! This file is part of the Dikes Overtopping Kernel.
!
! The Dikes Overtopping Kernel is free software: you can redistribute it and/or modify
! it under the terms of the GNU Affero General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
! 
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
! GNU Affero General Public License for more details.
!
! You should have received a copy of the GNU Affero General Public License
! along with this program. If not, see <http://www.gnu.org/licenses/>.
!
! All names, logos, and references to "Deltares" are registered trademarks of
! Stichting Deltares and remain full property of Stichting Deltares at all times.
! All rights reserved.
!

!> @file
!! Contains the module wideBermTests of the DikesOvertopping dll
!
!> 
!! Module, holding tests of the geometries with a wide berm
!!
!! @ingroup DikeOvertoppingTests
module wideBermTests
use precision, only : wp
use typeDefinitionsOvertopping
use overtoppingInterface
use ModuleLogging
use errorMessages, only : tMessage
use ftnunit
use testHelper, only : init_modelfactors_and_load
use omkeerVariantModule

implicit none

private

public :: allWideBermTests

contains

!> Performs all tests
subroutine allWideBermTests
    call testWithLevel(wideBermTest1, "Issue with wide berm and origin of x coordinates 1", 1)
    call testWithLevel(wideBermTest2, "Issue with wide berm and origin of x coordinates 2", 1)
    call testWithLevel(wideBermTest2WithTwoBerms, "Issue with two berms and origin of x coordinates", 1)
end subroutine allWideBermTests

subroutine wideBermTest1
    integer, parameter             :: npoints = 4
    type (tpOvertopping)           :: overtopping
    type (tpLoad)                  :: load              !< structure with load data
    type(OvertoppingGeometryTypeF) :: geometryF1, geometryF2
    real(kind=wp)                  :: dikeHeight
    type(tpOvertoppingInput)       :: modelFactors
    real(kind=wp)                  :: givenDischarge    !< discharge to iterate to
    real(kind=wp), parameter       :: expected_dikeheight = 5.01428_wp
    real(kind=wp), parameter       :: expected_z2         = 2.88462_wp
    real(kind=wp)                  :: shift_xcoords
    type(tMessage)                 :: error

    call init_modelfactors_and_load(modelFactors)
    modelFactors%m_z2 = 1.07_wp
    modelFactors%fShallow = 0.6778_wp
    modelFactors%criticalOvertopping = 5d-2

    allocate(geometryF1%xcoords(npoints), geometryF1%ycoords(npoints), geometryF1%roughness(npoints-1))
    geometryF1%roughness = 1.0_wp
    geometryF1%nPoints   = npoints
    geometryF1%xcoords   = [64.246_wp, 84.000_wp, 98.500_wp, 102.190_wp]
    geometryF1%ycoords   = [-0.510_wp,  5.640_wp,  6.600_wp,   8.280_wp]
    geometryF1%normal    = 23.431_wp

    load%h        =    4.0_wp
    load%phi      = 344.94_wp
    load%Hm0      =  1.497_wp
    load%Tm_10    =  3.751_wp

    givenDischarge = 5.0e-2_wp
    dikeHeight     = 8.28_wp
    call iterateToGivenDischarge(load, geometryF1, givenDischarge, dikeHeight, modelFactors, overtopping, error)

    call assert_comparable(dikeHeight, expected_dikeheight, 1d-4, "compare dike height, geometry 1")
    call assert_comparable(overtopping%z2, expected_z2, 1d-4, "compare z 2%, geometry 1")
    call assert_comparable(overtopping%qo, givenDischarge, 1d-4, "compare computed discharge, geometry 1")

    geometryF2 = geometryF1
    shift_xcoords = geometryF1%xcoords(1)
    geometryF2%xcoords = geometryF1%xcoords - shift_xcoords
    call iterateToGivenDischarge(load, geometryF2, givenDischarge, dikeHeight, modelFactors, overtopping, error)

    call assert_comparable(dikeHeight, expected_dikeheight, 1d-4, "compare dike height, geometry 2")
    call assert_comparable(overtopping%z2, expected_z2, 1d-4, "compare z 2%, geometry 2")
    call assert_comparable(overtopping%qo, givenDischarge, 1d-4, "compare computed discharge, geometry 2")

end subroutine wideBermTest1

subroutine wideBermTest2
    integer, parameter             :: npoints = 4
    type (tpOvertopping)           :: overtopping
    type (tpLoad)                  :: load              !< structure with load data
    type(OvertoppingGeometryTypeF) :: geometryF1, geometryF2
    real(kind=wp)                  :: dikeHeight
    type(tpOvertoppingInput)       :: modelFactors
    real(kind=wp)                  :: givenDischarge    !< discharge to iterate to
    real(kind=wp), parameter       :: expected_dikeheight = 6.16232_wp
    real(kind=wp), parameter       :: expected_z2         = 3.27121_wp
    real(kind=wp)                  :: shift_xcoords
    type(tMessage)                 :: error

    call init_modelfactors_and_load(modelFactors)
    modelFactors%m_z2 = 1.07_wp
    modelFactors%fShallow = 0.6778_wp
    modelFactors%criticalOvertopping = 5d-2

    allocate(geometryF1%xcoords(npoints), geometryF1%ycoords(npoints), geometryF1%roughness(npoints-1))
    geometryF1%roughness = 0.75_wp
    geometryF1%nPoints   = npoints
    geometryF1%xcoords   = [64.246_wp, 84.000_wp, 98.500_wp, 102.190_wp]
    geometryF1%ycoords   = [-0.510_wp,  5.640_wp,  6.600_wp,   8.280_wp]
    geometryF1%normal    = 89.0_wp

    load%h        =  4.0_wp
    load%phi      = 89.0_wp
    load%Hm0      =  2.5_wp
    load%Tm_10    =  6.0_wp

    givenDischarge = 5d-2
    dikeHeight     =  6.6_wp
    call iterateToGivenDischarge(load, geometryF1, givenDischarge, dikeHeight, modelFactors, overtopping, error)

    call assert_comparable(dikeHeight, expected_dikeheight, 1d-4, "compare dike height, geometry 1")
    call assert_comparable(overtopping%z2, expected_z2, 1d-4, "compare z 2%, geometry 1")
    call assert_comparable(overtopping%qo, givenDischarge, 1d-4, "compare computed discharge, geometry 1")

    geometryF2 = geometryF1
    shift_xcoords = geometryF1%xcoords(1)
    geometryF2%xcoords = geometryF1%xcoords - shift_xcoords
    call iterateToGivenDischarge(load, geometryF2, givenDischarge, dikeHeight, modelFactors, overtopping, error)

    call assert_comparable(dikeHeight, expected_dikeheight, 1d-4, "compare dike height, geometry 2")
    call assert_comparable(overtopping%z2, expected_z2, 1d-4, "compare z 2%, geometry 2")
    call assert_comparable(overtopping%qo, givenDischarge, 1d-4, "compare computed discharge, geometry 2")

end subroutine wideBermTest2

subroutine wideBermTest2WithTwoBerms
    integer, parameter             :: npoints = 6
    type (tpOvertopping)           :: overtopping
    type (tpLoad)                  :: load              !< structure with load data
    type(OvertoppingGeometryTypeF) :: geometryF1, geometryF2
    real(kind=wp)                  :: dikeHeight, reference_dikeheight, reference_z2
    type(tpOvertoppingInput)       :: modelFactors
    real(kind=wp)                  :: givenDischarge    !< discharge to iterate to
    real(kind=wp)                  :: shift_xcoords
    type(tMessage)                 :: error

    call init_modelfactors_and_load(modelFactors)
    modelFactors%m_z2 = 1.07_wp
    modelFactors%fShallow = 0.6778_wp
    modelFactors%criticalOvertopping = 5d-2

    allocate(geometryF1%xcoords(npoints), geometryF1%ycoords(npoints), geometryF1%roughness(npoints-1))
    geometryF1%roughness = 0.75_wp
    geometryF1%nPoints   = npoints
    geometryF1%xcoords   = [44.246_wp, 54.000_wp, 77.000_wp, 81.500_wp, 98.500_wp, 102.190_wp]
    geometryF1%ycoords   = [-0.510_wp,  4.640_wp,  5.640_wp,  6.600_wp,  7.600_wp,   9.280_wp]
    geometryF1%normal    = 89.0_wp

    load%h        =  5.0_wp
    load%phi      = 89.0_wp
    load%Hm0      =  2.5_wp
    load%Tm_10    =  6.0_wp

    givenDischarge = 5d-2
    dikeHeight     =  6.6_wp
    call iterateToGivenDischarge(load, geometryF1, givenDischarge, dikeHeight, modelFactors, overtopping, error)

    reference_dikeheight = dikeHeight
    reference_z2 = overtopping%z2
    call assert_comparable(overtopping%qo, givenDischarge, 1d-4, "compare computed discharge, geometry 1")

    geometryF2 = geometryF1
    shift_xcoords = geometryF1%xcoords(1)
    geometryF2%xcoords = geometryF1%xcoords - shift_xcoords
    call iterateToGivenDischarge(load, geometryF2, givenDischarge, dikeHeight, modelFactors, overtopping, error)

    call assert_comparable(dikeHeight, reference_dikeheight, 1d-4, "compare dike height, geometry 2")
    call assert_comparable(overtopping%z2, reference_z2, 1d-4, "compare z 2%, geometry 2")
    call assert_comparable(overtopping%qo, givenDischarge, 1d-4, "compare computed discharge, geometry 2")

end subroutine wideBermTest2WithTwoBerms

end module wideBermTests
