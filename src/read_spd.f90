module read_spd
  use, intrinsic :: iso_fortran_env, only: dp => real64
  implicit none
  private
  public :: spd_data, read_spd_file

  type :: spd_data
     integer :: nD = 0, nS = 0, nE = 0, nA = 0, nT = 0
     real(dp),          allocatable :: D(:,:)       ! sta elev_idx az_idx SPD1 SPD2
     real(dp),          allocatable :: S(:,:)       ! id + 7 numbers
     character(len=16), allocatable :: station(:)   ! station names
     real(dp),          allocatable :: E(:,:)       ! elevation table (index, value)
     real(dp),          allocatable :: A(:,:)       ! azimuth table   (index, value)
     character(len=32), allocatable :: T(:)         ! time strings
  end type spd_data

contains

  subroutine read_spd_file(filename, spd, ierr)
    character(len=*), intent(in)  :: filename
    type(spd_data),   intent(out) :: spd
    integer,          intent(out) :: ierr

    character(len=512) :: line
    character(len=16)  :: name_tmp
    real(dp) :: tmp2(2), tmp5(5), tmp7(7), sid
    integer  :: u, ios
    integer  :: nD, nS, nE, nA, nT       ! counts
    integer  :: iD, iS, iE, iA, iT       ! fill positions

    ierr = 0
    open(newunit=u, file=filename, status='old', action='read', iostat=ios)
    if (ios /= 0) then
       ierr = 1
       return
    end if

    ! Count lines per record type
    nD = 0; nS = 0; nE = 0; nA = 0; nT = 0
    do
       read(u, '(a)', iostat=ios) line
       if (ios /= 0) exit
       line = adjustl(line)
       select case (line(1:1))
       case ('D'); nD = nD + 1
       case ('S'); nS = nS + 1
       case ('E'); nE = nE + 1
       case ('A'); nA = nA + 1
       case ('T'); nT = nT + 1
       end select
    end do

    allocate(spd%D(nD,5), spd%S(nS,8), spd%station(nS))
    allocate(spd%E(nE,2), spd%A(nA,2), spd%T(nT))

    ! Read values
    rewind(u)
    iD = 0; iS = 0; iE = 0; iA = 0; iT = 0
    do
       read(u, '(a)', iostat=ios) line
       if (ios /= 0) exit
       line = adjustl(line)

       select case (line(1:1))
       case ('D')
          read(line(2:), *, iostat=ios) tmp5
          if (ios == 0) then
             iD = iD + 1;  spd%D(iD,:) = tmp5
          end if
       case ('S')
          read(line(2:), *, iostat=ios) sid, name_tmp, tmp7
          if (ios == 0) then
             iS = iS + 1
             spd%station(iS) = name_tmp
             spd%S(iS,1)     = sid
             spd%S(iS,2:8)   = tmp7
          end if
       case ('E')
          read(line(2:), *, iostat=ios) tmp2
          if (ios == 0) then
             iE = iE + 1;  spd%E(iE,:) = tmp2
          end if
       case ('A')
          read(line(2:), *, iostat=ios) tmp2
          if (ios == 0) then
             iA = iA + 1;  spd%A(iA,:) = tmp2
          end if
       case ('T')
          iT = iT + 1
          spd%T(iT) = adjustl(line(2:))
       end select
    end do
    close(u)

    ! Counts of rows that were actually valid
    spd%nD = iD; spd%nS = iS; spd%nE = iE; spd%nA = iA; spd%nT = iT
  end subroutine read_spd_file

end module read_spd
