module coordinate_conversion
    use, intrinsic :: iso_fortran_env, only: dp => real64
    implicit none
    private
    public :: xyz_to_geodetic

contains

    subroutine xyz_to_geodetic(x, y, z, lat_deg, lon_deg, h)
        real(dp), intent(in)  :: x, y, z
        real(dp), intent(out) :: lat_deg, lon_deg, h
        real(dp), parameter :: a  = 6378137.0_dp
        real(dp), parameter :: f  = 1.0_dp / 298.257222101_dp
        real(dp), parameter :: e2 = f * (2.0_dp - f)
        real(dp), parameter :: r2d = 180.0_dp / (4.0_dp*atan(1.0_dp))
        real(dp) :: p, lat, lat_old, nn
        integer  :: it

        p   = sqrt(x*x + y*y)
        lat = atan2(z, p*(1.0_dp - e2))
        h   = 0.0_dp
        do it = 1, 20
        nn  = a / sqrt(1.0_dp - e2*sin(lat)**2)
        h   = p/cos(lat) - nn
        lat_old = lat
        lat = atan2(z, p*(1.0_dp - e2*nn/(nn + h)))
        if (abs(lat - lat_old) < 1.0e-13_dp) exit
        end do
        lat_deg = lat * r2d
        lon_deg = atan2(y, x) * r2d
    end subroutine xyz_to_geodetic

end module coordinate_conversion
