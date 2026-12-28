! Program to read IGS/CDDIS troposphere SINEX (SINEX_TRO)
MODULE read_tro
    IMPLICIT NONE
    INTEGER :: n = 0

    TYPE :: tro_series
        REAL(dp), allocatable :: mjd(:), trotot(:), tgn(:), tge(:)
        REAL(dp) :: lat_deg = 0.0_dp, lon_deg = 0.0_dp, h_m = 0.0_dp
        logical :: has_xyz = .false.
    END TYPE tro_series

CONTAINS
    SUBROUTINE read_tro_file(filename, site, tro, ierr)
        ! Read station time series from a TRO file
        CHARACTER(len=*), INTENT(IN) :: filename, site
        type(tro_series), INTENT(OUT) :: tro
        INTEGER, INTENT(OUT) :: ierr

        CHARACTER(len=1024) :: line
        


