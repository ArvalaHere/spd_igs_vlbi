PROGRAM MAIN

    USE spd_reader
    USE zpd_reader

    IMPLICIT NONE

    TYPE(spd_data) :: spd
    TYPE(zpd_record), ALLOCATABLE :: tro(:)

    INTEGER :: n_tro

    ! Read SPD file
    CALL read_spd("spd_geosfpit_20250101_0000.spd", spd)

    ! Read IGS TRO file
    CALL read_zpd("IGS0OPSFIN_20250010000_01D_05M_AIRA00JPN_TRO.TRO", &
                  tro, n_tro)

    PRINT *, "SPD INFORMATION"
    PRINT *, "Stations:", spd%nsta
    PRINT *, "Elevations:", spd%nel
    PRINT *, "Azimuths:", spd%naz

    PRINT *, "IGS TRO INFORMATION"
    PRINT *, "Number of epochs:", n_tro

    PRINT *, "First IGS station:", TRIM(tro(1)%site)
    PRINT *, "First ZTD:", tro(1)%ztd
    PRINT *, "First north gradient:", tro(1)%grad_n
    PRINT *, "First east gradient:", tro(1)%grad_e

    ! Example: inspect the first SPD value for AIRA.
    PRINT *, "AIRA SPD1:", spd%delay(1,2,1,1)

END PROGRAM MAIN