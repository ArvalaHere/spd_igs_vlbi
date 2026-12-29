! constants.f90
! Shared physical and geodetic constants for the SPD/IGS processing workflow.

MODULE physical_constants
    USE, INTRINSIC :: iso_fortran_env, ONLY: real64
    IMPLICIT NONE
    PRIVATE

    PUBLIC :: dp, pi, speed_of_light
    PUBLIC :: grs80_a, grs80_f, grs80_e2

    INTEGER, PARAMETER :: dp = real64

    REAL(dp), PARAMETER :: pi = 3.1415926535897932384626433832795_dp
    REAL(dp), PARAMETER :: speed_of_light = 299792458.0_dp  ! m/s

    ! GRS80 reference ellipsoid.
    REAL(dp), PARAMETER :: grs80_a  = 6378137.0_dp
    REAL(dp), PARAMETER :: grs80_f  = 1.0_dp / 298.257222101_dp
    REAL(dp), PARAMETER :: grs80_e2 = grs80_f * (2.0_dp - grs80_f)

END MODULE physical_constants
