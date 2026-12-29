module time_match
    use, intrinsic :: iso_fortran_env, only: dp => real64
    implicit none
    private
    public :: parse_spd_time, mjd_from_date, doy_from_date, mjd_from_year_doy

contains
    ! "2025.01.01-00:00:00.0000"  ->  y, mo, d, h, mi, s
    subroutine parse_spd_time(str, y, mo, d, h, mi, s, ierr)
        character(len=*), intent(in)  :: str
        integer,          intent(out) :: y, mo, d, h, mi, ierr
        real(dp),         intent(out) :: s

        read(str, '(i4,1x,i2,1x,i2,1x,i2,1x,i2,1x,f7.4)', iostat=ierr) y, mo, d, h, mi, s
    end subroutine parse_spd_time

    ! Gregorian to MJD
    function mjd_from_date(y, mo, d, h, mi, s) result(mjd)
        integer,  intent(in) :: y, mo, d, h, mi
        real(dp), intent(in) :: s
        real(dp) :: mjd
        integer  :: yy, mm, a, b

        yy = y
        mm = mo
        if (mm <= 2) then
        yy = yy - 1
        mm = mm + 12
        end if
        a = yy / 100                    ! integer division truncates
        b = 2 - a + a / 4
        ! 1720994.5 - 2400000.5 = -679006  (JD offset minus MJD offset)
        mjd = real(floor(365.25_dp*yy) + floor(30.6001_dp*(mm+1)) + d + b - 679006, dp) &
            + (h + mi/60.0_dp + s/3600.0_dp) / 24.0_dp
    end function mjd_from_date

    ! Day of Year (doy)
    function doy_from_date(y, mo, d) result(doy)
        integer, intent(in) :: y, mo, d
        integer :: doy
        doy = nint(mjd_from_date(y, mo, d, 0, 0, 0.0_dp) - mjd_from_date(y, 1, 1, 0, 0, 0.0_dp)) + 1
    end function doy_from_date

    ! Year + day of year + seconds of year -> MJD
    function mjd_from_year_doy(y, doy, sec) result(mjd)
        integer, intent(in) :: y, doy
        real(dp), intent(in) :: sec
        real(dp) :: mjd
        mjd = mjd_from_date(y, 1, 1, 0, 0, 0.0_dp) + real(doy - 1, dp) + sec / 86400.0_dp
    end function mjd_from_year_doy
end module time_match


