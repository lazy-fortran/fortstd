module fortstd_usage_posix
#ifndef FORTSTD_WINDOWS
#ifndef FORTSTD_WEB
#ifdef FORTSTD_POSIX
    !! What a running program uses, on Linux from /proc, on macOS from libproc.
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_program_types, only: program_usage_t
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_read_all, folder_list
    implicit none
    private

    public :: append, children_of, usage_add, own_peak

    integer, parameter :: DEEPEST = 64
#ifdef FORTSTD_LINUX
    integer(int64), parameter :: TICK = 10000000        ! nanoseconds
#endif
#ifdef FORTSTD_MACOS
    integer(c_int), parameter :: RUSAGE_V4 = 4
#endif

    interface
#ifdef FORTSTD_LINUX
        function c_getrusage(who, usage) bind(C, name='getrusage') result(rc)
            import :: c_int, c_int64_t
            integer(c_int), value :: who
            integer(c_int64_t), intent(inout) :: usage(*)
            integer(c_int) :: rc
        end function c_getrusage
#endif

#ifdef FORTSTD_MACOS
        function c_children(pid, children, size) bind(C, name='proc_listchildpids') result(n)
            import :: c_int
            integer(c_int), value :: pid, size
            integer(c_int), intent(inout) :: children(*)
            integer(c_int) :: n
        end function c_children

        function c_process_usage(pid, version, usage) bind(C, name='proc_pid_rusage') result(rc)
            import :: c_int, c_int64_t
            integer(c_int), value :: pid, version
            integer(c_int64_t), intent(inout) :: usage(*)
            integer(c_int) :: rc
        end function c_process_usage

        function c_time_base(ratio) bind(C, name='mach_timebase_info') result(rc)
            import :: c_int
            integer(c_int), intent(out) :: ratio(2)
            integer(c_int) :: rc
        end function c_time_base
#endif
    end interface

contains

    integer(int64) function own_peak()
        !! What Linux counts for a started program too. macOS does not.
#ifdef FORTSTD_LINUX
        integer(c_int64_t) :: usage(32)
        integer(c_int) :: rc
        usage = 0
        rc = c_getrusage(0_c_int, usage)
        own_peak = usage(5) * 1024
#endif
#ifdef FORTSTD_MACOS
        own_peak = 0
#endif
    end function own_peak

    recursive subroutine usage_add(pid, depth, usage)
        !! Adds a process with its descendants. The time is that of the first
        !! one, or -1 if it does not exist.
        integer(c_int), intent(in) :: pid
        integer, intent(in) :: depth
        type(program_usage_t), intent(inout) :: usage
        integer(c_int), allocatable :: children(:)
        integer(int64) :: time
        integer :: k
        call usage_of(pid, time, usage)
        if (depth == 0) usage%user_time = time
        if (time < 0 .or. depth == DEEPEST) return
        call children_of(pid, children)
        do k = 1, size(children)
            call usage_add(children(k), depth + 1, usage)
        end do
    end subroutine usage_add

    subroutine usage_of(pid, time, usage)
        integer(c_int), intent(in) :: pid
        integer(int64), intent(out) :: time
        type(program_usage_t), intent(inout) :: usage
#ifdef FORTSTD_LINUX
        character(len=:), allocatable :: text
        type(status_t) :: status
        integer :: first
        time = -1
        call file_read_all(process_file(pid, 'stat'), text, status)
        if (.not. status%ok()) return
        ! The name before it can contain blanks and parentheses.
        first = index(text, ')', back=.true.) + 2
        if (first <= 2) return
        if (text(first:first) == 'D' .and. usage%blocked == 0) usage%blocked = pid
        time = number_after(text(first:), 11) * TICK
        call file_read_all(process_file(pid, 'status'), text, status)
        if (status%ok()) usage%peak_memory = usage%peak_memory + 1024 * number_of('VmHWM:')
        call file_read_all(process_file(pid, 'io'), text, status)
        if (status%ok()) usage%written = usage%written + number_of('write_bytes:', 'cancelled_')

    contains

        integer(int64) function number_of(name, other)
            character(*), intent(in) :: name
            character(*), intent(in), optional :: other
            integer :: at
            number_of = 0
            at = index(text, name)
            if (at == 0) return
            if (present(other)) then
                if (at > len(other)) then
                    if (text(at - len(other):at - 1) == other) return
                end if
            end if
            number_of = number_after(text(at:), 1)
        end function number_of
#endif
#ifdef FORTSTD_MACOS
        ! 16 bytes of identity, then 35 numbers
        integer(c_int64_t) :: values(64)
        integer(c_int) :: ratio(2)
        time = -1
        values = 0
        if (c_process_usage(pid, RUSAGE_V4, values) /= 0) return
        ratio = 1
        if (c_time_base(ratio) /= 0) return
        time = int(real(values(3), kind(1d0)) * ratio(1) / ratio(2), int64)
        usage%written = usage%written + values(20)
        usage%peak_memory = usage%peak_memory + values(31)
#endif
    end subroutine usage_of

#ifdef FORTSTD_LINUX
    pure function process_file(pid, name) result(path)
        integer(c_int), intent(in) :: pid
        character(*), intent(in) :: name
        character(len=:), allocatable :: path
        character(len=12) :: number
        write (number, '(i0)') pid
        path = '/proc/' // trim(number) // '/' // name
    end function process_file

    pure integer(int64) function number_after(text, words) result(number)
        !! The number behind that many words.
        character(*), intent(in) :: text
        integer, intent(in) :: words
        integer :: at, word
        character(*), parameter :: GAPS = ' ' // achar(9)
        number = 0
        at = 1
        do word = 1, words
            do while (at < len(text) .and. scan(text(at:at), GAPS) == 0)
                at = at + 1
            end do
            do while (at < len(text) .and. scan(text(at:at), GAPS) > 0)
                at = at + 1
            end do
        end do
        do while (at <= len(text))
            if (text(at:at) < '0' .or. text(at:at) > '9') exit
            number = 10 * number + ichar(text(at:at)) - ichar('0')
            at = at + 1
        end do
    end function number_after
#endif

    subroutine append(numbers, number)
        integer(c_int), allocatable, intent(inout) :: numbers(:)
        integer(c_int), intent(in) :: number
        integer(c_int), allocatable :: grown(:)
        allocate (grown(size(numbers) + 1))
        grown(1:size(numbers)) = numbers
        grown(size(grown)) = number
        call move_alloc(grown, numbers)
    end subroutine append

    subroutine children_of(pid, children)
        integer(c_int), intent(in) :: pid
        integer(c_int), allocatable, intent(out) :: children(:)
#ifdef FORTSTD_LINUX
        type(string_list_t) :: threads
        type(status_t) :: status
        character(len=:), allocatable :: text
        integer, allocatable :: kinds(:)
        integer(c_int) :: child
        integer :: k, first, last
        allocate (children(0))
        call folder_list(process_file(pid, 'task'), threads, kinds, status)
        do k = 1, threads%n
            call file_read_all(process_file(pid, 'task/' // threads%items(k)%s // '/children'), text, status)
            first = 1
            do
                last = index(text(first:), ' ') + first - 2
                if (last < first) exit
                read (text(first:last), *) child
                call append(children, child)
                first = last + 2
            end do
        end do
#endif
#ifdef FORTSTD_MACOS
        integer(c_int) :: found(4096)
        integer(c_int) :: n
        n = c_children(pid, found, int(4096 * 4, c_int))
        allocate (children(max(0, n)))
        children(:) = found(1:max(0, n))
#endif
    end subroutine children_of
#endif
#endif
#endif
end module fortstd_usage_posix
