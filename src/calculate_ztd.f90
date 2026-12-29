! calculate_ztd.f90
!
! Combines Zenith Hydrostatic Delay (ZHD) and Zenith Wet Delay (ZWD)
! to obtain Zenith Total Delay (ZTD).
!
! Inputs:
!   zhd_m : Zenith Hydrostatic Delay in metres
!   zwd_m : Zenith Wet Delay in metres
!
! Output:
!   ztd_m : Zenith Total Delay in metres
!
! Optional status:
!   0 = successful calculation
!   1 = invalid input
!=======================================================================

MODULE ztd_calculation

    USE physical_constants, ONLY: dp
    USE, INTRINSIC :: ieee_arithmetic, ONLY: ieee_is_finite

    IMPLICIT NONE
    PRIVATE

    PUBLIC :: calculate_ztd

CONTAINS

    SUBROUTINE calculate_ztd(zhd_m, zwd_m, ztd_m, status)

        REAL(dp), INTENT(IN)  :: zhd_m
        REAL(dp), INTENT(IN)  :: zwd_m
        REAL(dp), INTENT(OUT) :: ztd_m
        INTEGER, INTENT(OUT), OPTIONAL :: status

        ztd_m = 0.0_dp

        IF (PRESENT(status)) status = 1

        IF (.NOT. ieee_is_finite(zhd_m)) RETURN
        IF (.NOT. ieee_is_finite(zwd_m)) RETURN

        IF (zhd_m < 0.0_dp) RETURN
        IF (zwd_m < 0.0_dp) RETURN

        ztd_m = zhd_m + zwd_m

        IF (.NOT. ieee_is_finite(ztd_m)) THEN
            ztd_m = 0.0_dp
            RETURN
        END IF

        IF (PRESENT(status)) status = 0

    END SUBROUTINE calculate_ztd

END MODULE ztd_calculation
