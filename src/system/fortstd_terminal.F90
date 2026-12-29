module fortstd_terminal
    !! The terminal in which this program runs, for programs that draw on it:
    !! every key at once, the size, and what is written goes there unchanged,
    !! wherever standard input and output lead. Keys, the mouse and answers of
    !! the terminal arrive as the usual escape sequences on every system.
    !! To wait for other sources too, give it to `queue_read` of
    !! `fortstd_program`. A program in a new terminal is started with
    !! `job%new_terminal`.
    use iso_c_binding, only: c_int
    use iso_fortran_env, only: int64
    use fortstd_status
    use fortstd_system, only: system_can, time_steady, CAN_USE_TERMINAL
    use fortstd_system_types, only: NO_HANDLE
    use fortstd_terminal_types
    use fortstd_host, only: report
    ! As in fortstd_host, one of the three has contents.
    use fortstd_terminal_posix
    use fortstd_terminal_windows
    use fortstd_terminal_fortos
    use fortstd_terminal_none
    implicit none
    private

    public :: terminal_t, terminal_size_t
    public :: terminal_open, terminal_close, terminal_size, terminal_write, terminal_read
    public :: terminal_default_shell

    integer(int64), parameter :: LONGEST = 2_int64**62     ! 146 years, so that no deadline overflows

contains

    function terminal_default_shell() result(shell)
        character(len=:), allocatable :: shell
#ifdef FORTSTD_FORTOS
        shell = 'shell'
#else
        integer :: length, status
#ifdef FORTSTD_WINDOWS
        character(*), parameter :: variable = 'COMSPEC', fallback = 'cmd.exe'
#else
        character(*), parameter :: variable = 'SHELL', fallback = '/bin/sh'
#endif
        call get_environment_variable(variable, length=length, status=status)
        if (status == 0 .and. length > 0) then
            allocate(character(length) :: shell)
            call get_environment_variable(variable, value=shell, status=status)
            if (status == 0 .and. len_trim(shell) > 0) return
        end if
        shell = fallback
#endif
    end function terminal_default_shell

    subroutine terminal_open(terminal, status)
        !! Keys are neither shown nor collected to lines from now on, and
        !! control-C is a key like all others. Once at a time.
        !! STD_ERR_NOT_FOUND if the program runs in no terminal. The former
        !! mode returns with `terminal_close` or the normal end of the program,
        !! also after `error stop`, but not if a signal ends it.
        type(terminal_t), intent(out) :: terminal
        type(status_t), intent(out) :: status
        if (.not. system_can(CAN_USE_TERMINAL)) then
            status = status_fail(STD_ERR_UNSUPPORTED, 'open terminal: this system has none')
            return
        end if
        call conclude(term_open(terminal), 'open terminal', status)
    end subroutine terminal_open

    subroutine terminal_close(terminal, status)
        !! Keys that nobody has read are lost.
        type(terminal_t), intent(inout) :: terminal
        type(status_t), intent(out) :: status
        if (terminal%input == NO_HANDLE) return
        call conclude(term_close(terminal), 'close terminal', status)
        terminal = terminal_t()
    end subroutine terminal_close

    subroutine terminal_size(terminal, size, status)
        type(terminal_t), intent(in) :: terminal
        type(terminal_size_t), intent(out) :: size
        type(status_t), intent(out) :: status
        if (is_open(terminal, 'size of terminal', status)) &
            call conclude(term_size(terminal, size), 'size of terminal', status)
    end subroutine terminal_size

    subroutine terminal_write(terminal, text, status)
        !! Returns once the terminal has taken everything.
        type(terminal_t), intent(in) :: terminal
        character(*), intent(in) :: text
        type(status_t), intent(out) :: status
        if (is_open(terminal, 'write to terminal', status)) &
            call conclude(term_write(terminal, text), 'write to terminal', status)
    end subroutine terminal_write

    subroutine terminal_read(terminal, text, resized, status, limit)
        !! What was typed, at most 64 KiB, as soon as there is something. The
        !! text is empty if the size has changed, and with STD_ERR_BUSY after
        !! `limit` nanoseconds. A key may come in several parts.
        type(terminal_t), intent(in) :: terminal
        character(len=:), allocatable, intent(out) :: text
        logical, intent(out) :: resized
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: limit
        integer(int64) :: deadline, rest
        integer(c_int) :: e
        resized = .false.
        text = ''
        if (.not. is_open(terminal, 'read from terminal', status)) return
        rest = -1
        if (present(limit)) then
            rest = min(max(0_int64, limit), LONGEST)
            deadline = time_steady() + rest
        end if
        do
            e = term_read(terminal, rest, text, resized)
            if (e /= 0 .or. resized .or. len(text) > 0) exit
            if (.not. present(limit)) cycle
            rest = max(0_int64, deadline - time_steady())
            if (rest > 0) cycle
            status = status_fail(STD_ERR_BUSY, 'read from terminal: nothing came in time')
            return
        end do
        call conclude(e, 'read from terminal', status)
    end subroutine terminal_read

    logical function is_open(terminal, action, status)
        type(terminal_t), intent(in) :: terminal
        character(*), intent(in) :: action
        type(status_t), intent(out) :: status
        is_open = terminal%input /= NO_HANDLE
        if (.not. is_open) status = status_fail(STD_ERR_ARGUMENT, action // ': not open')
    end function is_open

    subroutine conclude(e, action, status)
        integer(c_int), intent(in) :: e
        character(*), intent(in) :: action
        type(status_t), intent(out) :: status
        select case (e)
        case (TERMINAL_NONE)
            status = status_fail(STD_ERR_NOT_FOUND, action // ': this program runs in no terminal')
        case (TERMINAL_TAKEN)
            status = status_fail(STD_ERR_BUSY, action // ': it is open already')
        case default
            call report(status, e, action)
        end select
    end subroutine conclude

end module fortstd_terminal
