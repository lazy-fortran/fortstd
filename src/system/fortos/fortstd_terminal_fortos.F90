module fortstd_terminal_fortos
#ifdef FORTSTD_FORTOS
    !! Console terminal on FortOS (operations 17 look and 2 write).
    use iso_c_binding, only: c_int, c_loc
    use iso_fortran_env, only: int64
    use fortstd_wait_fortos, only: system_call, sleep_fortos
    use fortstd_terminal_types
    implicit none
    private

    public :: term_open, term_close, term_size, term_write, term_read

    integer(c_int), parameter :: CLOSED = 32
    integer(int64), parameter :: MILLISECOND = 1000000_int64

contains

    integer(c_int) function term_open(terminal) result(e)
        type(terminal_t), intent(inout) :: terminal
        terminal%input = 1
        terminal%output = 2
        e = 0
    end function term_open

    integer(c_int) function term_close(terminal) result(e)
        type(terminal_t), intent(in) :: terminal
        e = 0
    end function term_close

    integer(c_int) function term_size(terminal, size) result(e)
        type(terminal_t), intent(in) :: terminal
        type(terminal_size_t), intent(inout) :: size
        size%columns = 80
        size%rows = 25
        e = 0
    end function term_size

    integer(c_int) function term_write(terminal, text) result(e)
        type(terminal_t), intent(in) :: terminal
        character(*), intent(in), target :: text
        e = 0
        if (system_call(2, terminal%output, transfer(c_loc(text), 0_int64), len(text, int64)) /= 0) e = CLOSED
    end function term_write

    integer(c_int) function term_read(terminal, limit, text, resized) result(e)
        type(terminal_t), intent(in) :: terminal
        integer(int64), intent(in) :: limit
        character(len=:), allocatable, intent(inout) :: text
        logical, intent(inout) :: resized
        integer(int64) :: byte
        e = 0
        resized = .false.
        text = ''
        do
            byte = system_call(17, terminal%input)
            if (byte < 0) exit
            text = text // achar(int(byte))
        end do
        if (len(text) == 0 .and. limit /= 0) call sleep_fortos(MILLISECOND)
    end function term_read
#endif
end module fortstd_terminal_fortos
