module fortstd_terminal_types
    !! Types and constants shared by the interface for the terminal and its
    !! version for each operating system.
    use iso_fortran_env, only: int64
    use fortstd_system_types, only: NO_HANDLE
    implicit none
    private

    type, public :: terminal_t
        !! The terminal in which this program runs, open for single keys.
        integer(int64) :: input = NO_HANDLE, output = NO_HANDLE
        integer(int64) :: notice = NO_HANDLE    ! ready after a change of size, where that is no input
    end type terminal_t

    type, public :: terminal_size_t
        integer :: columns = 80, rows = 24
        integer :: width = 0, height = 0        ! in pixels, 0 if not known
    end type terminal_size_t

    ! beside the error numbers of the system, which are positive
    integer, parameter, public :: TERMINAL_NONE = -1, TERMINAL_TAKEN = -2

end module fortstd_terminal_types
