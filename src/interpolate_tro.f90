MODULE tro_interpolation
    USE physical_constants, ONLY: dp
    USE zpd_reader, ONLY: zpd_record
    USE, INTRINSIC :: ieee_arithmetic, ONLY: ieee_is_finite
    IMPLICIT NONE
    PRIVATE

    PUBLIC :: interpolate_tro

CONTAINS

    SUBROUTINE interpolate_tro(tro, nrecords, site_name, target_year, &
                                target_doy, target_sod, ztd_m, grad_n_m, &
                                grad_e_m, status)

        TYPE(zpd_record), INTENT(IN) :: tro(:)
        INTEGER, INTENT(IN) :: nrecords
        CHARACTER(LEN=*), INTENT(IN) :: site_name
        INTEGER, INTENT(IN) :: target_year, target_doy
        REAL(dp), INTENT(IN) :: target_sod

        REAL(dp), INTENT(OUT) :: ztd_m, grad_n_m, grad_e_m
        INTEGER, INTENT(OUT) :: status

        INTEGER :: i
        REAL(dp) :: target_time, record_time
        REAL(dp) :: before_time, after_time
        INTEGER :: before_index, after_index, exact_index
        REAL(dp) :: fraction

        ztd_m = 0.0_dp
        grad_n_m = 0.0_dp
        grad_e_m = 0.0_dp
        status = 1

        IF (nrecords < 1 .OR. nrecords > SIZE(tro)) RETURN
        IF (LEN_TRIM(site_name) == 0) RETURN

        IF (.NOT. valid_epoch(target_year, target_doy, target_sod)) RETURN

        target_time = epoch_seconds(target_year, target_doy, target_sod)

        before_time = -HUGE(1.0_dp)
        after_time = HUGE(1.0_dp)
        before_index = 0
        after_index = 0
        exact_index = 0

        DO i = 1, nrecords
            IF (uppercase(TRIM(tro(i)%site)) /= uppercase(TRIM(site_name))) CYCLE

            IF (.NOT. valid_epoch(tro(i)%epoch%year, tro(i)%epoch%doy, &
                                  tro(i)%epoch%sod)) CYCLE

            record_time = epoch_seconds(tro(i)%epoch%year, &
                                        tro(i)%epoch%doy, &
                                        tro(i)%epoch%sod)

            IF (ABS(record_time - target_time) < 0.000001_dp) THEN
                exact_index = i
                EXIT
            END IF

            IF (record_time < target_time .AND. record_time > before_time) THEN
                before_time = record_time
                before_index = i
            END IF

            IF (record_time > target_time .AND. record_time < after_time) THEN
                after_time = record_time
                after_index = i
            END IF
        END DO

        IF (exact_index > 0) THEN
            IF (.NOT. valid_values(tro(exact_index))) THEN
                status = 3
                RETURN
            END IF

            ztd_m = tro(exact_index)%ztd
            grad_n_m = tro(exact_index)%grad_n
            grad_e_m = tro(exact_index)%grad_e
            status = 0
            RETURN
        END IF

        ! Do not extrapolate beyond the available TRO epochs.
        IF (before_index == 0 .OR. after_index == 0) THEN
            status = 2
            RETURN
        END IF

        IF (.NOT. valid_values(tro(before_index)) .OR. &
            .NOT. valid_values(tro(after_index))) THEN
            status = 3
            RETURN
        END IF

        fraction = (target_time - before_time) / (after_time - before_time)

        ztd_m = tro(before_index)%ztd + fraction * &
                (tro(after_index)%ztd - tro(before_index)%ztd)

        grad_n_m = tro(before_index)%grad_n + fraction * &
                   (tro(after_index)%grad_n - tro(before_index)%grad_n)

        grad_e_m = tro(before_index)%grad_e + fraction * &
                   (tro(after_index)%grad_e - tro(before_index)%grad_e)

        status = 0

    END SUBROUTINE interpolate_tro


    LOGICAL FUNCTION valid_values(record)
        TYPE(zpd_record), INTENT(IN) :: record

        valid_values = ieee_is_finite(record%ztd) .AND. &
                       ieee_is_finite(record%grad_n) .AND. &
                       ieee_is_finite(record%grad_e) .AND. &
                       record%ztd >= 0.0_dp
    END FUNCTION valid_values


    LOGICAL FUNCTION valid_epoch(year, doy, sod)
        INTEGER, INTENT(IN) :: year, doy
        REAL(dp), INTENT(IN) :: sod
        INTEGER :: days_in_year

        valid_epoch = .FALSE.

        IF (year < 1) RETURN

        days_in_year = 365
        IF (is_leap_year(year)) days_in_year = 366

        IF (doy < 1 .OR. doy > days_in_year) RETURN
        IF (.NOT. ieee_is_finite(sod)) RETURN
        IF (sod < 0.0_dp .OR. sod >= 86400.0_dp) RETURN

        valid_epoch = .TRUE.
    END FUNCTION valid_epoch


    REAL(dp) FUNCTION epoch_seconds(year, doy, sod)
        INTEGER, INTENT(IN) :: year, doy
        REAL(dp), INTENT(IN) :: sod
        INTEGER(KIND=8) :: previous_year, days

        previous_year = INT(year - 1, KIND=8)

        days = 365_8 * previous_year + previous_year / 4_8 - &
               previous_year / 100_8 + previous_year / 400_8
        days = days + INT(doy - 1, KIND=8)

        epoch_seconds = REAL(days, dp) * 86400.0_dp + sod
    END FUNCTION epoch_seconds


    LOGICAL FUNCTION is_leap_year(year)
        INTEGER, INTENT(IN) :: year

        is_leap_year = MOD(year, 400) == 0 .OR. &
                       (MOD(year, 4) == 0 .AND. MOD(year, 100) /= 0)
    END FUNCTION is_leap_year


    FUNCTION uppercase(input_text) RESULT(output_text)
        CHARACTER(LEN=*), INTENT(IN) :: input_text
        CHARACTER(LEN=LEN(input_text)) :: output_text
        INTEGER :: i, character_code

        output_text = input_text

        DO i = 1, LEN(input_text)
            character_code = IACHAR(input_text(i:i))
            IF (character_code >= IACHAR('a') .AND. &
                character_code <= IACHAR('z')) THEN
                output_text(i:i) = ACHAR(character_code - 32)
            END IF
        END DO
    END FUNCTION uppercase

END MODULE tro_interpolation