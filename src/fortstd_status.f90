module fortstd_status
    !! Outcome of an operation: a code (0 for success) and a message. Codes map
    !! one to one onto C status codes and JSON errors.
    implicit none
    private

    integer, parameter, public :: STD_OK = 0, STD_ERR_IO = 1, STD_ERR_FORMAT = 2, &
        STD_ERR_NOT_FOUND = 3, STD_ERR_UNSUPPORTED = 4, STD_ERR_ARGUMENT = 5, &
        STD_ERR_EXISTS = 6, STD_ERR_DENIED = 7, STD_ERR_BUSY = 8

    type, public :: status_t
        integer :: code = STD_OK
        character(len=:), allocatable :: message
        integer :: system_error = 0     ! number the operating system gave, 0 if none
    contains
        procedure :: ok => status_ok
    end type status_t

    public :: status_fail

contains

    pure logical function status_ok(self)
        class(status_t), intent(in) :: self
        status_ok = self%code == STD_OK
    end function status_ok

    pure function status_fail(code, message) result(st)
        integer, intent(in) :: code
        character(*), intent(in) :: message
        type(status_t) :: st
        st%code = code
        st%message = message
    end function status_fail

end module fortstd_status
