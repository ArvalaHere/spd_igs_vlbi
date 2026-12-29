module spd_reader
  use iso_fortran_env, only: real64, error_unit
  implicit none
  private
  public :: spd_data, read_spd

  type :: spd_data
     integer :: nsta = 0, nel = 0, naz = 0, nfreq = 0
     integer :: year = 0, month = 0, day = 0
     real(real64) :: sod_tai = 0.0_real64
     real(real64) :: tai_minus_utc = 0.0_real64
     character(len=32) :: component1 = ''
     character(len=32) :: component2 = ''
     character(len=8), allocatable :: station(:)
     real(real64), allocatable :: xyz(:,:)       ! (3,nsta), metres
     real(real64), allocatable :: elevation(:)    ! degrees
     real(real64), allocatable :: azimuth(:)      ! degrees
     real(real64), allocatable :: delay(:,:,:,:)  ! (ncomponent,nsta,nel,naz), seconds
  end type

contains

  subroutine read_spd(filename, data)
    character(len=*), intent(in) :: filename
    type(spd_data), intent(out) :: data
    character(len=2048) :: line
    character(len=32) :: word1
    integer :: u, ios, ncomp, nmeta, nM
    integer :: is, ie, ia, idx
    real(real64) :: a, b, c, val1, val2
    logical :: got_n, got_t

    open(newunit=u,file=filename,status='old',action='read',iostat=ios)
    if (ios /= 0) call die('Cannot open SPD file: '//trim(filename))

    got_n = .false.
    got_t = .false.
    ncomp = 0

    ! obtain dimensions and component names.
    do
       read(u,'(A)',iostat=ios) line
       if (ios /= 0) exit
       if (index(line,'N ') == 1) then
          read(line,*,iostat=ios) word1, nmeta, nM, data%nsta, data%nel, data%naz, data%nfreq
          if (ios == 0) got_n = .true.
       else if (index(line,'U ') == 1) then
          read(line,*,iostat=ios) word1, data%component1, data%component2
          if (ios == 0) ncomp = 2
       end if
    end do

    if (.not. got_n) call die('SPD N-record was not found or could not be parsed.')
    if (data%nsta <= 0 .or. data%nel <= 0 .or. data%naz <= 0) &
         call die('Invalid dimensions in SPD N-record.')
    if (ncomp == 0) call die('SPD U-record was not found; component layout is unknown.')

    allocate(data%station(data%nsta), data%xyz(3,data%nsta))
    allocate(data%elevation(data%nel), data%azimuth(data%naz))
    allocate(data%delay(ncomp,data%nsta,data%nel,data%naz))
    data%xyz = 0.0_real64
    data%elevation = 0.0_real64
    data%azimuth = 0.0_real64
    data%delay = 0.0_real64

    rewind(u)
    do
       read(u,'(A)',iostat=ios) line
       if (ios /= 0) exit
       if (len_trim(line) == 0) cycle

       select case (line(1:1))
       case ('T')
          ! T YYYY.MM.DD-HH:MM:SS.ssss TAI_minus_UTC
          read(line(2:),*,iostat=ios) word1, data%tai_minus_utc
          if (ios == 0) call parse_spd_epoch(trim(word1),data)
          got_t = (ios == 0)
       case ('S')
          read(line,*,iostat=ios) word1, idx, data%station(1), a, b, c
          if (ios == 0 .and. idx >= 1 .and. idx <= data%nsta) then
             ! Re-read the station identifier and XYZ into the indexed row.
             read(line,*,iostat=ios) word1, idx, data%station(idx), &
                  data%xyz(1,idx), data%xyz(2,idx), data%xyz(3,idx)
          end if
       case ('E')
          read(line,*,iostat=ios) word1, idx, a
          if (ios == 0 .and. idx >= 1 .and. idx <= data%nel) data%elevation(idx)=a
       case ('A')
          read(line,*,iostat=ios) word1, idx, a
          if (ios == 0 .and. idx >= 1 .and. idx <= data%naz) data%azimuth(idx)=a
       case ('D')
          read(line,*,iostat=ios) word1, is, ie, ia, val1, val2
          if (ios == 0) then
             if (is < 1 .or. is > data%nsta .or. ie < 1 .or. ie > data%nel .or. &
                 ia < 1 .or. ia > data%naz) call die('D-record index outside declared dimensions.')
             data%delay(1,is,ie,ia)=val1
             data%delay(2,is,ie,ia)=val2
          end if
       case default
          cycle
       end select
    end do
    close(u)

    if (.not. got_t) call die('SPD T-record was not found or could not be parsed.')
    if (any(data%station == '')) call die('At least one station record is missing.')
    if (any(data%elevation == 0.0_real64)) call die('At least one elevation record is missing.')
    if (any(data%azimuth == 0.0_real64)) then
    end if
  end subroutine read_spd

  subroutine parse_spd_epoch(text,data)
    character(len=*), intent(in) :: text
    type(spd_data), intent(inout) :: data
    integer :: ios, hh, mm
    real(real64) :: ss
    if (len_trim(text) < 21) call die('Invalid SPD epoch: '//trim(text))
    read(text(1:4),*,iostat=ios) data%year
    if (ios /= 0) call die('Cannot parse SPD year.')
    read(text(6:7),*,iostat=ios) data%month
    if (ios /= 0) call die('Cannot parse SPD month.')
    read(text(9:10),*,iostat=ios) data%day
    if (ios /= 0) call die('Cannot parse SPD day.')
    read(text(12:13),*,iostat=ios) hh
    if (ios /= 0) call die('Cannot parse SPD hour.')
    read(text(15:16),*,iostat=ios) mm
    if (ios /= 0) call die('Cannot parse SPD minute.')
    read(text(18:),*,iostat=ios) ss
    if (ios /= 0) call die('Cannot parse SPD seconds.')
    data%sod_tai = real(hh*3600+mm*60,real64)+ss
  end subroutine parse_spd_epoch

  subroutine die(message)
    character(len=*), intent(in) :: message
    write(error_unit,'(A)') 'read_spd: ERROR: '//trim(message)
    error stop 1
  end subroutine die

end module spd_reader
