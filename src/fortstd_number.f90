module fortstd_number
    !! The numbers of fortrt, the runtime library in Fortran, under the name of this library.
    use fortrt_number, only: write_number, write_fixed, write_scientific, read_number
    implicit none
    private
    public :: write_number, write_fixed, write_scientific, read_number
end module fortstd_number
