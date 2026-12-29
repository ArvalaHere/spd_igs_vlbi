! calculate_zwd.f90
!
! Calculates Zenith Wet Delay (ZWD) using the Askne-Nordius relation.
!
! Inputs:
!   mean_temperature_k       : weighted mean atmospheric temperature (K)
!   vapour_pressure_hpa      : water vapour pressure (hPa)
!   water_vapour_lambda      : water vapour decrease parameter (dimensionless)
!
! Output:
!   zwd_m                    : Zenith Wet Delay (m)
!=======================================================================

MODULE zwd_calculation

    USE physical_constants, ONLY: dp
    USE atmospheric_parameters, ONLY: atmospheric_state
    USE, INTRINSIC :: ieee_arithmetic, ONLY: ieee_is_finite

    IMPLICIT NONE
    PRIVATE

    PUBLIC :: calculate_zwd

    ! Refractivity constants.
    REAL(dp), PARAMETER :: k1 = 77.604_dp
    REAL(dp), PARAMETER :: k2 = 64.79_dp
    REAL(dp), PARAMETER :: k3 = 377600.0_dp

    ! Other physical constants.
    REAL(dp), PARAMETER :: molar_mass_water = 18.0152_dp
    REAL(dp), PARAMETER :: molar_mass_dry_air = 28.9644_dp
    REAL(dp), PARAMETER :: universal_gas_constant = 8.3143_dp
    REAL(dp), PARAMETER :: molar_mass_dry_air_kg = 0.028965_dp
    REAL(dp), PARAMETER :: gravity_mean = 9.80665_dp

CONTAINS

    SUBROUTINE calculate_zwd(atmosphere, zwd_m, status)

        TYPE(atmospheric_state), INTENT(IN) :: atmosphere
        REAL(dp), INTENT(OUT) :: zwd_m
        INTEGER, INTENT(OUT), OPTIONAL :: status

        REAL(dp) :: mean_temperature_k
        REAL(dp) :: vapour_pressure_hpa
        REAL(dp) :: water_vapour_lambda
        REAL(dp) :: k2_prime
        REAL(dp) :: dry_air_gas_constant
        REAL(dp) :: denominator

        zwd_m = 0.0_dp

        IF (PRESENT(status)) status = 1

        mean_temperature_k = atmosphere%mean_temperature_k
        vapour_pressure_hpa = atmosphere%vapour_pressure_hpa
        water_vapour_lambda = atmosphere%water_vapour_lambda

        IF (.NOT. ieee_is_finite(mean_temperature_k)) RETURN
        IF (.NOT. ieee_is_finite(vapour_pressure_hpa)) RETURN
        IF (.NOT. ieee_is_finite(water_vapour_lambda)) RETURN

        IF (mean_temperature_k <= 0.0_dp) RETURN
        IF (vapour_pressure_hpa < 0.0_dp) RETURN
        IF (water_vapour_lambda <= -1.0_dp) RETURN

        k2_prime = k2 - k1 * (molar_mass_water / molar_mass_dry_air)
        dry_air_gas_constant = universal_gas_constant / molar_mass_dry_air_kg

        denominator = (water_vapour_lambda + 1.0_dp) * gravity_mean

        ! Askne-Nordius wet-delay equation.
        zwd_m = 1.0e-6_dp * &
                ((k2_prime + k3 / mean_temperature_k) * &
                dry_air_gas_constant * vapour_pressure_hpa) / denominator

        IF (.NOT. ieee_is_finite(zwd_m)) THEN
            zwd_m = 0.0_dp
            RETURN
        END IF

        IF (PRESENT(status)) status = 0

    END SUBROUTINE calculate_zwd

END MODULE zwd_calculation
