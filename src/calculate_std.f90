! calculate_std.f90
!
! Combines hydrostatic, wet, and horizontal-gradient contributions
! to calculate slant total delay.
!
! Inputs:
!   zhd_m  : zenith hydrostatic delay (m)
!   zwd_m  : zenith wet delay (m)
!   gmfh   : hydrostatic mapping factor (dimensionless)
!   gmfw   : wet mapping factor (dimensionless)
!   htg_m  : horizontal-gradient contribution (m)
!
! Outputs:
!   std_m       : slant total delay (m)
!   std_seconds : equivalent propagation delay (s)
!
!=======================================================================

MODULE std_calculation

    USE physical_constants, ONLY: dp, speed_of_light
    USE, INTRINSIC :: ieee_arithmetic, ONLY: ieee_is_finite

    IMPLICIT NONE
    PRIVATE

    PUBLIC :: calculate_std

CONTAINS

    SUBROUTINE calculate_std(zhd_m, zwd_m, gmfh, gmfw, htg_m, &
                             std_m, std_seconds, status)

        REAL(dp), INTENT(IN)  :: zhd_m, zwd_m
        REAL(dp), INTENT(IN)  :: gmfh, gmfw
        REAL(dp), INTENT(IN)  :: htg_m
        REAL(dp), INTENT(OUT) :: std_m, std_seconds
        INTEGER, INTENT(OUT), OPTIONAL :: status

        std_m = 0.0_dp
        std_seconds = 0.0_dp

        IF (PRESENT(status)) status = 1

        ! Validate inputs before calculating.
        IF (.NOT. ieee_is_finite(zhd_m)) RETURN
        IF (.NOT. ieee_is_finite(zwd_m)) RETURN
        IF (.NOT. ieee_is_finite(gmfh)) RETURN
        IF (.NOT. ieee_is_finite(gmfw)) RETURN
        IF (.NOT. ieee_is_finite(htg_m)) RETURN

        IF (zhd_m < 0.0_dp .OR. zwd_m < 0.0_dp) RETURN
        IF (gmfh <= 0.0_dp .OR. gmfw <= 0.0_dp) RETURN

        ! Slant total delay in metres.
        std_m = zhd_m * gmfh + zwd_m * gmfw + htg_m

        IF (.NOT. ieee_is_finite(std_m)) THEN
            std_m = 0.0_dp
            RETURN
        END IF

        ! Convert propagation path delay (metres) to time delay (seconds).
        std_seconds = std_m / speed_of_light

        IF (.NOT. ieee_is_finite(std_seconds)) THEN
            std_m = 0.0_dp
            std_seconds = 0.0_dp
            RETURN
        END IF

        IF (PRESENT(status)) status = 0

    END SUBROUTINE calculate_std

END MODULE std_calculation
