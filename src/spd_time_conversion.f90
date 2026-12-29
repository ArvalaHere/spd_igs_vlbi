MODULE spd_time_conversion
    USE physical_constants, ONLY: dp
    USE, INTRINSIC :: ieee_arithmetic, ONLY: ieee_is_finite
    IMPLICIT NONE
    PRIVATE

    PUBLIC :: convert_tai_to_utc

CONTAINS

    SUBROUTINE convert_tai_to_utc(year_tai, month_tai, day_tai, &
                                  sod_tai, tai_minus_utc, &
                                  year_utc, doy_utc, sod_utc, status)

        INTEGER, INTENT(IN) :: year_tai, month_tai, day_tai
        REAL(dp), INTENT(IN) :: sod_tai
        INTEGER, INTENT(IN) :: tai_minus_utc

        INTEGER, INTENT(OUT) :: year_utc, doy_utc
        REAL(dp), INTENT(OUT) :: sod_utc
        INTEGER, INTENT(OUT) :: status

        INTEGER :: month_utc, day_utc, month_days(12)

        year_utc = 0
        doy_utc = 0
        sod_utc = 0.0_dp
        status = 1

        IF (.NOT. valid_date(year_tai, month_tai, day_tai)) RETURN
        IF (.NOT. ieee_is_finite(sod_tai)) RETURN
        IF (sod_tai < 0.0_dp .OR. sod_tai >= 86400.0_dp) RETURN
        IF (tai_minus_utc < 0) RETURN

        year_utc = year_tai
        month_utc = month_tai
        day_utc = day_tai
        sod_utc = sod_tai - REAL(tai_minus_utc, dp)

        ! Adjust the calendar date if the converted time crosses midnight.
        DO WHILE (sod_utc < 0.0_dp)
            sod_utc = sod_utc + 86400.0_dp
            CALL shift_date(year_utc, month_utc, day_utc, -1, status)
            IF (status /= 0) THEN
                year_utc = 0
                month_utc = 0
                day_utc = 0
                sod_utc = 0.0_dp
                RETURN
            END IF
        END DO

        DO WHILE (sod_utc >= 86400.0_dp)
            sod_utc = sod_utc - 86400.0_dp
            CALL shift_date(year_utc, month_utc, day_utc, 1, status)
            IF (status /= 0) THEN
                year_utc = 0
                month_utc = 0
                day_utc = 0
                sod_utc = 0.0_dp
                RETURN
            END IF
        END DO

        month_days = days_in_month(year_utc)
        doy_utc = day_utc
        IF (month_utc > 1) doy_utc = doy_utc + SUM(month_days(1:month_utc-1))

        status = 0

    END SUBROUTINE convert_tai_to_utc


    SUBROUTINE shift_date(year, month, day, day_change, status)
        INTEGER, INTENT(INOUT) :: year, month, day
        INTEGER, INTENT(IN) :: day_change
        INTEGER, INTENT(OUT) :: status

        INTEGER :: month_days(12)

        status = 0

        IF (day_change == -1) THEN
            day = day - 1

            IF (day < 1) THEN
                month = month - 1

                IF (month < 1) THEN
                    year = year - 1
                    month = 12
                END IF

                IF (year < 1) THEN
                    status = 1
                    RETURN
                END IF

                month_days = days_in_month(year)
                day = month_days(month)
            END IF

        ELSE IF (day_change == 1) THEN
            month_days = days_in_month(year)
            day = day + 1

            IF (day > month_days(month)) THEN
                day = 1
                month = month + 1

                IF (month > 12) THEN
                    month = 1
                    year = year + 1
                END IF
            END IF
        END IF
    END SUBROUTINE shift_date


    LOGICAL FUNCTION valid_date(year, month, day)
        INTEGER, INTENT(IN) :: year, month, day
        INTEGER :: month_days(12)

        valid_date = .FALSE.
        IF (year < 1 .OR. month < 1 .OR. month > 12) RETURN

        month_days = days_in_month(year)
        IF (day < 1 .OR. day > month_days(month)) RETURN

        valid_date = .TRUE.
    END FUNCTION valid_date


    FUNCTION days_in_month(year) RESULT(month_days)
        INTEGER, INTENT(IN) :: year
        INTEGER :: month_days(12)

        month_days = [31, 28, 31, 30, 31, 30, &
                      31, 31, 30, 31, 30, 31]

        IF (is_leap_year(year)) month_days(2) = 29
    END FUNCTION days_in_month


    LOGICAL FUNCTION is_leap_year(year)
        INTEGER, INTENT(IN) :: year

        is_leap_year = MOD(year, 400) == 0 .OR. &
                       (MOD(year, 4) == 0 .AND. MOD(year, 100) /= 0)
    END FUNCTION is_leap_year

END MODULE spd_time_conversion
