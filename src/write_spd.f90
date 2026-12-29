! modify_spd.f90
!
! Applies a caller-supplied slant-delay correction to one explicitly
! selected SPD station and component.
!
! The correction and SPD delay values must both be in seconds.
! This routine adds the correction; it does not decide which component
! is scientifically appropriate or whether the correction sign is correct.
!
! Depends on:
!   read_spd.f90 (module spd_reader, type spd_data)
!
! Compile order:
!   gfortran -std=f2008 -Wall -Wextra -c read_spd.f90
!   gfortran -std=f2008 -Wall -Wextra -c modify_spd.f90
! ===============================================================================
MODULE spd_modifier

    USE, INTRINSIC :: iso_fortran_env, ONLY: real64
    USE, INTRINSIC :: ieee_arithmetic, ONLY: ieee_is_finite
    USE spd_reader, ONLY: spd_data

    IMPLICIT NONE
    PRIVATE

    PUBLIC :: apply_spd_correction

CONTAINS

    SUBROUTINE apply_spd_correction(data, station_index, component_index, &
                                    correction, status)

        TYPE(spd_data), INTENT(INOUT) :: data
        INTEGER, INTENT(IN) :: station_index
        INTEGER, INTENT(IN) :: component_index
        REAL(real64), INTENT(IN) :: correction(:,:)
        INTEGER, INTENT(OUT) :: status

        status = 1

        ! Confirm that the SPD delay array exists before accessing it.
        IF (.NOT. ALLOCATED(data%delay)) THEN
            status = 3
            RETURN
        END IF

        ! The first dimension of delay is the component index.
        IF (component_index < 1 .OR. &
            component_index > SIZE(data%delay, 1)) THEN
            status = 2
            RETURN
        END IF

        ! The second dimension of delay is the station index.
        IF (station_index < 1 .OR. &
            station_index > SIZE(data%delay, 2)) THEN
            status = 1
            RETURN
        END IF

        ! Correction rows correspond to elevation; columns to azimuth.
        IF (SIZE(correction, 1) /= SIZE(data%delay, 3) .OR. &
            SIZE(correction, 2) /= SIZE(data%delay, 4)) THEN
            status = 4
            RETURN
        END IF

        ! Do not insert undefined or infinite corrections into the SPD.
        IF (ANY(.NOT. ieee_is_finite(correction))) THEN
            status = 5
            RETURN
        END IF

        ! Add the correction to the selected component only.
        data%delay(component_index, station_index, :, :) = &
            data%delay(component_index, station_index, :, :) + correction

        status = 0

    END SUBROUTINE apply_spd_correction

END MODULE spd_modifier
