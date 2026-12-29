! Wrapper around the TU Wien GPT3_1 routine.
MODULE atmospheric_parameters
    USE, INTRINSIC :: iso_fortran_env, ONLY: real64
    USE physical_constants, ONLY: dp
    IMPLICIT NONE
    PRIVATE

    PUBLIC :: atmospheric_state
    PUBLIC :: get_atmospheric_parameters

    TYPE :: atmospheric_state
        REAL(dp) :: pressure_hpa       = 0.0_dp
        REAL(dp) :: temperature_c      = 0.0_dp
        REAL(dp) :: temperature_change = 0.0_dp
        REAL(dp) :: mean_temperature_k = 0.0_dp
        REAL(dp) :: vapour_pressure_hpa = 0.0_dp

        REAL(dp) :: ah = 0.0_dp
        REAL(dp) :: aw = 0.0_dp
        REAL(dp) :: water_vapour_lambda = 0.0_dp
        REAL(dp) :: geoid_undulation_m = 0.0_dp

        REAL(dp) :: north_hydrostatic_gradient = 0.0_dp
        REAL(dp) :: east_hydrostatic_gradient  = 0.0_dp
        REAL(dp) :: north_wet_gradient = 0.0_dp
        REAL(dp) :: east_wet_gradient  = 0.0_dp
    END TYPE atmospheric_state

    INTERFACE
        SUBROUTINE gpt3_1(mjd, latitude, longitude, height, nstat, it, &
                         pressure, temperature, dtemperature, tm, vapour_pressure, &
                         ah, aw, lambda, undulation, gn_h, ge_h, gn_w, ge_w)
            USE, INTRINSIC :: iso_fortran_env, ONLY: real64
            REAL(real64), INTENT(IN)  :: mjd, latitude, longitude, height
            INTEGER, INTENT(IN)      :: nstat, it
            REAL(real64), INTENT(OUT) :: pressure, temperature, dtemperature
            REAL(real64), INTENT(OUT) :: tm, vapour_pressure
            REAL(real64), INTENT(OUT) :: ah, aw, lambda, undulation
            REAL(real64), INTENT(OUT) :: gn_h, ge_h, gn_w, ge_w
        END SUBROUTINE gpt3_1
    END INTERFACE

CONTAINS

    SUBROUTINE get_atmospheric_parameters(mjd, latitude, longitude, height, &
                                          state, nstat, it)
        REAL(dp), INTENT(IN) :: mjd
        REAL(dp), INTENT(IN) :: latitude
        REAL(dp), INTENT(IN) :: longitude
        REAL(dp), INTENT(IN) :: height
        TYPE(atmospheric_state), INTENT(OUT) :: state


        INTEGER, INTENT(IN), OPTIONAL :: nstat
        INTEGER, INTENT(IN), OPTIONAL :: it

        INTEGER :: grid_points
        INTEGER :: time_variation

        grid_points = default_nstat()
        time_variation = 0

        IF (PRESENT(nstat)) grid_points = nstat
        IF (PRESENT(it))   time_variation = it

        IF (grid_points < 1) ERROR STOP "get_atmospheric_parameters: nstat must be positive"
        IF (height < -1000.0_dp .OR. height > 100000.0_dp) &
            ERROR STOP "get_atmospheric_parameters: implausible ellipsoidal height"

        CALL gpt3_1(mjd, latitude, longitude, height, grid_points, time_variation, &
                    state%pressure_hpa, state%temperature_c, state%temperature_change, &
                    state%mean_temperature_k, state%vapour_pressure_hpa, &
                    state%ah, state%aw, state%water_vapour_lambda, &
                    state%geoid_undulation_m, &
                    state%north_hydrostatic_gradient, state%east_hydrostatic_gradient, &
                    state%north_wet_gradient, state%east_wet_gradient)

    END SUBROUTINE get_atmospheric_parameters


    INTEGER FUNCTION default_nstat()
        default_nstat = 1
    END FUNCTION default_nstat

END MODULE atmospheric_parameters
