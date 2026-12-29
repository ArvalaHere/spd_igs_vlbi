! calculate_gmf.f90
!
! Wrapper around the TU Wien Global Mapping Function (GMF).
! Requires the original gmf.f routine at link time.
!
! Inputs: MJD (days), latitude/longitude (radians), height (m),
!         elevation angle (degrees).
! Outputs: hydrostatic and wet mapping factors (dimensionless).
!=======================================================================

MODULE gmf_calculation
    USE physical_constants, ONLY: dp, pi
    IMPLICIT NONE
    PRIVATE
    PUBLIC :: calculate_gmf

    INTERFACE
        SUBROUTINE gmf(dmjd, dlat, dlon, dhgt, zd, gmfh, gmfw)
            IMPORT :: dp
            REAL(dp), INTENT(IN)  :: dmjd, dlat, dlon, dhgt, zd
            REAL(dp), INTENT(OUT) :: gmfh, gmfw
        END SUBROUTINE gmf
    END INTERFACE

CONTAINS

    SUBROUTINE calculate_gmf(mjd, latitude, longitude, height, &
                             elevation_deg, gmfh, gmfw)
        REAL(dp), INTENT(IN)  :: mjd, latitude, longitude, height
        REAL(dp), INTENT(IN)  :: elevation_deg
        REAL(dp), INTENT(OUT) :: gmfh, gmfw
        REAL(dp) :: zenith_distance

        zenith_distance = 0.5_dp * pi - elevation_deg * pi / 180.0_dp

        CALL gmf(mjd, latitude, longitude, height, zenith_distance, &
                 gmfh, gmfw)
    END SUBROUTINE calculate_gmf

END MODULE gmf_calculation
