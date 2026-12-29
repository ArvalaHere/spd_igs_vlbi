! calculate_htg.f90
!
! Calculates the horizontal-tropospheric-gradient delay (HTG).
!
! Inputs:
!   grad_n_m      : north gradient (metres)
!   grad_e_m      : east gradient (metres)
!   elevation_deg : elevation angle (degrees)
!   azimuth_deg   : azimuth clockwise from north (degrees)
!
! Output:
!   htg_m         : gradient slant-delay contribution (metres)
!
! Formula adopted for this project:
!   m_g = 1 / (sin(E)*tan(E) + 0.0032)
!   HTG = m_g * (G_N*cos(A) + G_E*sin(A))
!
! Optional status: 0 = success, 1 = invalid input.
!=======================================================================

MODULE htg_calculation

    USE physical_constants, ONLY: dp, pi
    USE, INTRINSIC :: ieee_arithmetic, ONLY: ieee_is_finite

    IMPLICIT NONE
    PRIVATE

    PUBLIC :: calculate_htg

CONTAINS

    SUBROUTINE calculate_htg(grad_n_m, grad_e_m, elevation_deg, &
                             azimuth_deg, htg_m, status)

        REAL(dp), INTENT(IN) :: grad_n_m, grad_e_m
        REAL(dp), INTENT(IN) :: elevation_deg, azimuth_deg
        REAL(dp), INTENT(OUT) :: htg_m
        INTEGER, INTENT(OUT), OPTIONAL :: status

        REAL(dp) :: elevation_rad, azimuth_rad, mapping_gradient

        htg_m = 0.0_dp
        IF (PRESENT(status)) status = 1

        IF (.NOT. ieee_is_finite(grad_n_m)) RETURN
        IF (.NOT. ieee_is_finite(grad_e_m)) RETURN
        IF (.NOT. ieee_is_finite(elevation_deg)) RETURN
        IF (.NOT. ieee_is_finite(azimuth_deg)) RETURN

        IF (elevation_deg <= 0.0_dp .OR. elevation_deg > 90.0_dp) RETURN

        elevation_rad = elevation_deg * pi / 180.0_dp
        azimuth_rad = MODULO(azimuth_deg, 360.0_dp) * pi / 180.0_dp

        mapping_gradient = 1.0_dp / &
            (SIN(elevation_rad) * TAN(elevation_rad) + 0.0032_dp)

        htg_m = mapping_gradient * &
            (grad_n_m * COS(azimuth_rad) + grad_e_m * SIN(azimuth_rad))

        IF (.NOT. ieee_is_finite(htg_m)) THEN
            htg_m = 0.0_dp
            RETURN
        END IF

        IF (PRESENT(status)) status = 0

    END SUBROUTINE calculate_htg

END MODULE htg_calculation
