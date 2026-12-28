module read_zpd
  implicit none
  private

  integer, parameter :: dp = selected_real_kind(15, 307)

  type, public :: tro_record_t
    character(len=4) :: sta_code = ""
    integer          :: year     = 0
    integer          :: doy      = 0
    real(dp)         :: sec_day  = 0.0_dp
    real(dp)         :: mjd      = 0.0_dp
    real(dp)         :: trotot   = 0.0_dp   ! Total zenith troposphere delay [mm]
    real(dp)         :: std_tro  = 0.0_dp   ! Std dev of TROTOT [mm]
    real(dp)         :: tgntot   = 0.0_dp   ! North gradient total [mm]
    real(dp)         :: std_tgn  = 0.0_dp   ! Std dev of TGNTOT [mm]
    real(dp)         :: tgetot   = 0.0_dp   ! East gradient total [mm]
    real(dp)         :: std_tge  = 0.0_dp   ! Std dev of TGETOT [mm]
  end type tro_record_t

  public :: dp, read_tro_file, doy_to_mjd

contains

  subroutine read_tro_file(filepath, records, n_rec, iostat_out)
    character(len=*), intent(in)                :: filepath
    type(tro_record_t), allocatable, intent(out) :: records(:)
    integer, intent(out)                        :: n_rec
    integer, intent(out), optional              :: iostat_out

    integer :: unit_num, io, cap, colon1, colon2
    character(len=512) :: line, trimmed
    character(len=4)   :: sta
    character(len=16)  :: epoch_str
    integer :: yy, yyyy, doy, sec_int
    real(dp) :: tro, s_tro, tgn, s_tgn, tge, s_tge
    logical :: in_solution
    type(tro_record_t), allocatable :: tmp(:)

    n_rec = 0
    in_solution = .false.
    cap = 256
    allocate(records(cap))

    open(newunit=unit_num, file=filepath, status='old', action='read', iostat=io)
    if (io /= 0) then
      deallocate(records)
      if (present(iostat_out)) iostat_out = io
      return
    end if

    do
      read(unit_num, '(A)', iostat=io) line
      if (io /= 0) exit

      trimmed = adjustl(line)
      if (len_trim(trimmed) == 0) cycle
      if (trimmed(1:1) == '*') cycle

      if (index(trimmed, '+TROP/SOLUTION') == 1) then
        in_solution = .true.
        cycle
      else if (index(trimmed, '-TROP/SOLUTION') == 1) then
        in_solution = .false.
        exit
      end if

      if (.not. in_solution) cycle

      ! Expected format:
      !  AIRA 25:001:00000 2260.8    3.3  -1.862  0.432   0.385  0.338
      read(trimmed, *, iostat=io) sta, epoch_str, tro, s_tro, tgn, s_tgn, tge, s_tge
      if (io /= 0) cycle

      colon1 = index(epoch_str, ':')
      colon2 = index(epoch_str(colon1+1:), ':') + colon1
      if (colon1 <= 1 .or. colon2 <= colon1 + 1) cycle

      read(epoch_str(1:colon1-1), *, iostat=io) yy
      if (io /= 0) cycle
      read(epoch_str(colon1+1:colon2-1), *, iostat=io) doy
      if (io /= 0) cycle
      read(epoch_str(colon2+1:), *, iostat=io) sec_int
      if (io /= 0) cycle

      if (yy >= 80) then
        yyyy = 1900 + yy
      else
        yyyy = 2000 + yy
      end if

      if (n_rec == cap) then
        cap = cap * 2
        allocate(tmp(cap))
        tmp(1:n_rec) = records(1:n_rec)
        call move_alloc(tmp, records)
      end if

      n_rec = n_rec + 1
      records(n_rec)%sta_code = sta
      records(n_rec)%year     = yyyy
      records(n_rec)%doy      = doy
      records(n_rec)%sec_day  = real(sec_int, dp)
      records(n_rec)%mjd      = doy_to_mjd(yyyy, doy) + real(sec_int, dp) / 86400.0_dp
      records(n_rec)%trotot   = tro
      records(n_rec)%std_tro  = s_tro
      records(n_rec)%tgntot   = tgn
      records(n_rec)%std_tgn  = s_tgn
      records(n_rec)%tgetot   = tge
      records(n_rec)%std_tge  = s_tge
    end do

    close(unit_num)

    if (n_rec > 0) then
      allocate(tmp(n_rec))
      tmp(1:n_rec) = records(1:n_rec)
      call move_alloc(tmp, records)
    else
      deallocate(records)
    end if

    if (present(iostat_out)) iostat_out = 0
  end subroutine read_tro_file


  pure function is_leap_year(year) result(leap)
    integer, intent(in) :: year
    logical :: leap
    leap = (mod(year, 4) == 0 .and. mod(year, 100) /= 0) .or. (mod(year, 400) == 0)
  end function is_leap_year


  pure function doy_to_mjd(year, doy) result(mjd_day)
    integer, intent(in) :: year, doy
    real(dp) :: mjd_day

    integer, parameter :: base_days(12) = [31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31]
    integer :: month, day, rem, m_days(12), jd0, mjd_int, y, m

    m_days = base_days
    if (is_leap_year(year)) m_days(2) = 29

    rem = doy
    month = 1
    do while (month <= 12 .and. rem > m_days(month))
      rem = rem - m_days(month)
      month = month + 1
    end do
    day = rem

    y = year
    m = month
    jd0 = (1461 * (y + 4800 + (m - 14) / 12)) / 4 &
        + (367 * (m - 2 - 12 * ((m - 14) / 12))) / 12 &
        - (3 * ((y + 4900 + (m - 14) / 12) / 100)) / 4 &
        + day - 32075

    mjd_int = jd0 - 2400001
    mjd_day = real(mjd_int, dp)
  end function doy_to_mjd

end module read_zpd