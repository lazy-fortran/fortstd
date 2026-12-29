#ifdef FORTSTD_WEB
#define FORTSTD_NO_TERMINAL
#endif
#ifndef FORTSTD_POSIX
#ifndef FORTSTD_WINDOWS
#ifndef FORTSTD_FORTOS
#define FORTSTD_NO_TERMINAL
#endif
#endif
#endif
module fortstd_terminal_none
#ifdef FORTSTD_NO_TERMINAL
    !! Systems without terminals, such as the browser.
    use iso_c_binding, only: c_int
    use iso_fortran_env, only: int64
    use fortstd_terminal_types
    implicit none
    private

    public :: term_open, term_close, term_size, term_write, term_read

    integer(c_int), parameter :: MISSING = 1

contains

    integer(c_int) function term_open(terminal) result(e)
        type(terminal_t), intent(inout) :: terminal
        e = MISSING
    end function term_open

    integer(c_int) function term_close(terminal) result(e)
        type(terminal_t), intent(in) :: terminal
        e = MISSING
    end function term_close

    integer(c_int) function term_size(terminal, size) result(e)
        type(terminal_t), intent(in) :: terminal
        type(terminal_size_t), intent(inout) :: size
        e = MISSING
    end function term_size

    integer(c_int) function term_write(terminal, text) result(e)
        type(terminal_t), intent(in) :: terminal
        character(*), intent(in) :: text
        e = MISSING
    end function term_write

    integer(c_int) function term_read(terminal, limit, text, resized) result(e)
        type(terminal_t), intent(in) :: terminal
        integer(int64), intent(in) :: limit
        character(len=:), allocatable, intent(inout) :: text
        logical, intent(inout) :: resized
        e = MISSING
    end function term_read
#endif
end module fortstd_terminal_none
