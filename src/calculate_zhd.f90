! calculate_zhd.f90
!
! Calculates Zenith Hydrostatic Delay (ZHD) using the Saastamoinen
! surface-pressure formula.
!
! Inputs:
!   atmosphere%pressure_hpa : GPT3 surface pressure in hPa
!   latitude                : geodetic latitude in radians
!   height                  : station ellipsoidal height in metres
!
! Output:
!   zhd_m                   : Zenith Hydrostatic Delay in metres
!=======================================================================

MODULE zhd_calculation

    USE physical_constants, ONLY: dp
    USE atmospheric_parameters, ONLY: atmospheric_state
    USE, INTRINSIC :: ieee_arithmetic, ONLY: ieee_is_finite

    IMPLICIT NONE
    PRIVATE

    PUBLIC :: calculate_zhd

CONTAINS

    SUBROUTINE calculate_zhd(atmosphere, latitude, height, zhd_m, status)

        TYPE(atmospheric_state), INTENT(IN) :: atmosphere
        REAL(dp), INTENT(IN)  :: latitude
        REAL(dp), INTENT(IN)  :: height
        REAL(dp), INTENT(OUT) :: zhd_m
        INTEGER, INTENT(OUT), OPTIONAL :: status

        REAL(dp) :: pressure_hpa
        REAL(dp) :: denominator

        zhd_m = 0.0_dp

        IF (PRESENT(status)) status = 1

        pressure_hpa = atmosphere%pressure_hpa

        ! Check that the input values
        IF (.NOT. ieee_is_finite(pressure_hpa)) RETURN
        IF (.NOT. ieee_is_finite(latitude)) RETURN
        IF (.NOT. ieee_is_finite(height)) RETURN

        IF (pressure_hpa <= 0.0_dp) RETURN
        IF (ABS(latitude) > 1.5707963267948966_dp) RETURN

        ! Saastamoinen ZHD formula
        ! Pressure must be in hPa; latitude in radians; height in metres.
        denominator = 1.0_dp - 0.00266_dp * COS(2.0_dp * latitude) &
                      - 0.00000028_dp * height

        IF (denominator <= 0.0_dp) RETURN

        zhd_m = 0.0022768_dp * pressure_hpa / denominator

        IF (PRESENT(status)) status = 0

    END SUBROUTINE calculate_zhd

END MODULE zhd_calculation
