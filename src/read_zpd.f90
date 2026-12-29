module zpd_reader
  use iso_fortran_env, only: real64, error_unit
  implicit none
  private
  public :: zpd_epoch, zpd_record, read_zpd

  type :: zpd_epoch
     integer :: year = 0
     integer :: doy = 0
     real(real64) :: sod = 0.0_real64
  end type

  type :: zpd_record
     character(len=8) :: site = ''
     type(zpd_epoch) :: epoch
     real(real64) :: ztd = 0.0_real64           ! TROTOT  [m]
     real(real64) :: ztd_sigma = 0.0_real64     ! std_tot [m]
     real(real64) :: grad_n = 0.0_real64        ! TGNTOT  [m]
     real(real64) :: grad_n_sigma = 0.0_real64  ! std_tgn [m]
     real(real64) :: grad_e = 0.0_real64        ! TGETOT  [m]
     real(real64) :: grad_e_sigma = 0.0_real64  ! std_tge [m]
  end type

contains

  subroutine read_zpd(filename, records, nrecords, site_xyz, site_height)
    character(len=*), intent(in) :: filename
    type(zpd_record), allocatable, intent(out) :: records(:)
    integer, intent(out) :: nrecords
    real(real64), intent(out), optional :: site_xyz(3), site_height

    character(len=1024) :: line
    character(len=8) :: site, pt, soln, flag
    character(len=16) :: epoch_text
    integer :: u, ios, count, year2, doy, sod_int
    real(real64) :: v1, s1, v2, s2, v3, s3
    real(real64) :: x, y, z
    logical :: in_solution

    nrecords = 0
    if (present(site_xyz)) site_xyz = 0.0_real64
    if (present(site_height)) site_height = 0.0_real64

    open(newunit=u, file=filename, status='old', action='read', iostat=ios)
    if (ios /= 0) call die('Cannot open TRO file: '//trim(filename))

    ! First pass: count solution records.
    count = 0
    in_solution = .false.
    do
       read(u,'(A)',iostat=ios) line
       if (ios /= 0) exit
       if (index(line, '+TROP/SOLUTION') == 1) then
          in_solution = .true.
       else if (index(line, '-TROP/SOLUTION') == 1) then
          in_solution = .false.
       else if (in_solution) then
          if (len_trim(line) > 0 .and. line(1:1) /= '*') count = count + 1
       end if
    end do
    rewind(u)
    allocate(records(count))
    count = 0
    in_solution = .false.

    do
       read(u,'(A)',iostat=ios) line
       if (ios /= 0) exit

       ! Read station Cartesian coordinates from TROP/STA_COORDINATES.
       if (index(line, '+TROP/STA_COORDINATES') == 1) cycle
       if (len_trim(line) > 0) then
          if (line(1:1) /= '*' .and. line(1:1) /= '+' .and. line(1:1) /= '-') then
             if (index(line, 'TROP/SOLUTION') == 0 .and. index(line, 'TROPO') == 0) then
                read(line,*,iostat=ios) site, pt, soln, flag, x, y, z
                if (ios == 0 .and. present(site_xyz)) site_xyz = [x,y,z]
             end if
          end if
       end if

       if (index(line, '+TROP/SOLUTION') == 1) then
          in_solution = .true.
          cycle
       else if (index(line, '-TROP/SOLUTION') == 1) then
          in_solution = .false.
          cycle
       end if

       if (.not. in_solution) cycle
       if (len_trim(line) == 0 .or. line(1:1) == '*') cycle

       ! Expected solution columns:
       ! SITE YY:DDD:SSSSS TROTOT STDDEV TGNTOT STDDEV TGETOT STDDEV
       read(line,*,iostat=ios) site, epoch_text, v1, s1, v2, s2, v3, s3
       if (ios /= 0) cycle

       call parse_sinex_epoch(trim(epoch_text), year2, doy, sod_int)
       count = count + 1
       records(count)%site = site
       records(count)%epoch%year = year2
       records(count)%epoch%doy = doy
       records(count)%epoch%sod = real(sod_int,real64)

       records(count)%ztd = v1 / 1000.0_real64
       records(count)%ztd_sigma = s1 / 1000.0_real64
       records(count)%grad_n = v2 / 1000.0_real64
       records(count)%grad_n_sigma = s2 / 1000.0_real64
       records(count)%grad_e = v3 / 1000.0_real64
       records(count)%grad_e_sigma = s3 / 1000.0_real64
    end do
    close(u)
    nrecords = count
    if (nrecords == 0) call die('No TROP/SOLUTION records found.')
  end subroutine read_zpd

  subroutine parse_sinex_epoch(text, year2, doy, sod)
    character(len=*), intent(in) :: text
    integer, intent(out) :: year2, doy, sod
    integer :: ios
    if (len_trim(text) < 10) call die('Invalid SINEX epoch: '//trim(text))
    read(text(1:2),*,iostat=ios) year2
    if (ios /= 0) call die('Cannot parse year in epoch: '//trim(text))
    read(text(4:6),*,iostat=ios) doy
    if (ios /= 0) call die('Cannot parse day-of-year: '//trim(text))
    read(text(8:12),*,iostat=ios) sod
    if (ios /= 0) call die('Cannot parse seconds-of-day: '//trim(text))
    if (year2 >= 80) then
       year2 = 1900 + year2
    else
       year2 = 2000 + year2
    end if
  end subroutine parse_sinex_epoch

  subroutine die(message)
    character(len=*), intent(in) :: message
    write(error_unit,'(A)') 'read_zpd: ERROR: '//trim(message)
    error stop 1
  end subroutine die

end module zpd_reader