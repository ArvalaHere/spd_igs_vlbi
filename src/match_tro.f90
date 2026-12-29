! match_tro.f90
!
! Matches station identifiers in an SPD data set to station identifiers
! in the IGS SINEX_TRO records.
!
! This module performs exact, case-insensitive identifier matching.
! It does NOT match coordinates or interpolate epochs.
!
! Output:
!   first_tro_record(i) = first TRO record belonging to SPD station i
!   0                     = no matching TRO station found
!   nmatched              = number of SPD stations with a match
!=======================================================================

MODULE tro_matching

    USE spd_reader, ONLY: spd_data
    USE zpd_reader, ONLY: zpd_record

    IMPLICIT NONE
    PRIVATE

    PUBLIC :: match_tro_sites

CONTAINS

    SUBROUTINE match_tro_sites(spd, tro, nrecords, &
                               first_tro_record, nmatched)

        TYPE(spd_data), INTENT(IN) :: spd
        TYPE(zpd_record), INTENT(IN) :: tro(:)
        INTEGER, INTENT(IN) :: nrecords

        INTEGER, ALLOCATABLE, INTENT(OUT) :: first_tro_record(:)
        INTEGER, INTENT(OUT) :: nmatched

        INTEGER :: i, j
        INTEGER :: number_to_check
        CHARACTER(LEN=32) :: spd_site
        CHARACTER(LEN=32) :: tro_site

        number_to_check = MIN(nrecords, SIZE(tro))

        ALLOCATE(first_tro_record(spd%nsta))
        first_tro_record = 0
        nmatched = 0

        DO i = 1, spd%nsta

            spd_site = normalize_site(spd%station(i))

            DO j = 1, number_to_check

                tro_site = normalize_site(tro(j)%site)

                IF (spd_site == tro_site) THEN
                    first_tro_record(i) = j
                    nmatched = nmatched + 1
                    EXIT
                END IF

            END DO

        END DO

    END SUBROUTINE match_tro_sites


    FUNCTION normalize_site(site_name) RESULT(site_id)

        CHARACTER(LEN=*), INTENT(IN) :: site_name
        CHARACTER(LEN=32) :: site_id
        INTEGER :: i, code

        site_id = ADJUSTL(TRIM(site_name))

        DO i = 1, LEN_TRIM(site_id)
            code = IACHAR(site_id(i:i))
            IF (code >= IACHAR('a') .AND. code <= IACHAR('z')) THEN
                site_id(i:i) = ACHAR(code - 32)
            END IF
        END DO

    END FUNCTION normalize_site

END MODULE tro_matching
