module fortstd_family_posix
#ifndef FORTSTD_WINDOWS
#ifndef FORTSTD_WEB
#ifdef FORTSTD_POSIX
    !! The descendants of a program, found as children of children and as
    !! members of its session, which orphans stay in.
    !!
    !! The guard uses this in a copy of the caller, where another thread may
    !! have held a lock of the Fortran library. So nothing here reads or writes
    !! by Fortran. Memory may be allocated, since the C libraries of Linux and
    !! macOS repair their allocator in such a copy.
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_read_all, folder_list, time_sleep
    implicit none
    private

    public :: children_of, family_kill, session_end, is_there

    integer(int64), parameter, public :: BRIEF = 500000000   ! nanoseconds
#ifdef FORTSTD_LINUX
    public :: process_file
#endif

    integer(c_int), parameter :: SIGKILL = 9, WNOHANG = 1
#ifdef FORTSTD_LINUX
    integer(c_int), parameter :: SIGSTOP = 19
#endif
#ifdef FORTSTD_MACOS
    integer(c_int), parameter :: SIGSTOP = 17, ABOUT_PROCESS = 3
    integer(c_int64_t), parameter :: WITH_ENDED = 1, HAS_ENDED = 5
#endif

    interface
        function c_kill(pid, number) bind(C, name='kill') result(rc)
            import :: c_int
            integer(c_int), value :: pid, number
            integer(c_int) :: rc
        end function c_kill

        function c_getsid(pid) bind(C, name='getsid') result(session)
            import :: c_int
            integer(c_int), value :: pid
            integer(c_int) :: session
        end function c_getsid

        function c_wait4(pid, status, options, usage) bind(C, name='wait4') result(rc)
            import :: c_int, c_int64_t
            integer(c_int), value :: pid, options
            integer(c_int), intent(out) :: status
            integer(c_int64_t), intent(inout) :: usage(*)
            integer(c_int) :: rc
        end function c_wait4

#ifdef FORTSTD_MACOS
        function c_children(pid, children, size) bind(C, name='proc_listchildpids') result(n)
            import :: c_int
            integer(c_int), value :: pid, size
            integer(c_int), intent(inout) :: children(*)
            integer(c_int) :: n
        end function c_children

        function c_process_facts(pid, what, detail, facts, size) bind(C, name='proc_pidinfo') result(n)
            import :: c_int, c_int64_t
            integer(c_int), value :: pid, what, size
            integer(c_int64_t), value :: detail
            integer(c_int64_t), intent(out) :: facts(*)
            integer(c_int) :: n
        end function c_process_facts

        function c_all_processes(numbers, size) bind(C, name='proc_listallpids') result(n)
            import :: c_int
            integer(c_int), value :: size
            integer(c_int), intent(out) :: numbers(*)
            integer(c_int) :: n
        end function c_all_processes
#endif
    end interface

contains

    subroutine family_kill(pid, family)
        !! Everything below it is collected first, while nobody can end or start
        !! another. That also finds descendants with a session of their own.
        integer(c_int), intent(in) :: pid
        integer(c_int), allocatable, intent(out) :: family(:)
        integer(c_int) :: rc
        integer :: k
        allocate (family(0))
        rc = c_kill(pid, SIGSTOP)
        call add_children(pid, family)
        do k = 1, size(family)
            rc = c_kill(-family(k), SIGKILL)
            rc = c_kill(family(k), SIGKILL)
        end do
        rc = c_kill(pid, SIGKILL)
        call append(family, pid)
    end subroutine family_kill

    subroutine session_end(leader, is_brief, alone)
        !! Ends all others in the session of a program and waits for that, since
        !! their files and ports are free only then. A process that a dead file
        !! system blocks stays, and `alone` is false.
        integer(c_int), intent(in) :: leader
        logical, intent(in) :: is_brief             ! ran for less than BRIEF
        logical, intent(out) :: alone
        integer(c_int), allocatable :: members(:)
        integer(c_int64_t) :: usage(32)
        integer(c_int) :: rc, status
        integer :: turn, k
        rc = c_kill(-leader, SIGKILL)
        do turn = 1, 1000
            call session_members(leader, is_brief, members)
            alone = .true.
            do k = 1, size(members)
                rc = c_kill(members(k), SIGKILL)
                if (is_there(members(k))) alone = .false.
                ! Linux gives orphans to a caller that asked for them.
                rc = c_wait4(members(k), status, WNOHANG, usage)
            end do
            if (alone) return
            call time_sleep(1000000_int64)
        end do
    end subroutine session_end

    logical function is_there(pid)
        !! An ended process uses nothing, but it keeps its number until its
        !! parent asks for the result, which some parents never do.
        integer(c_int), intent(in) :: pid
#ifdef FORTSTD_LINUX
        type(status_t) :: status
        character(len=:), allocatable :: text
        integer :: k
#endif
#ifdef FORTSTD_MACOS
        integer(c_int64_t) :: facts(17)
#endif
        is_there = c_kill(pid, 0_c_int) == 0
        if (.not. is_there) return
#ifdef FORTSTD_LINUX
        call file_read_all(process_file(pid, 'stat'), text, status)
        ! The name of the program in parentheses comes before the state.
        k = index(text, ') ', back=.true.) + 2
        if (status%ok() .and. len(text) >= k) is_there = scan(text(k:k), 'ZX') == 0
#endif
#ifdef FORTSTD_MACOS
        facts = 0
        ! Without WITH_ENDED a process is missing here before it closes its files.
        is_there = c_process_facts(pid, ABOUT_PROCESS, WITH_ENDED, facts, 136_c_int) > 0
        if (is_there) is_there = ishft(facts(1), -32) /= HAS_ENDED
#endif
    end function is_there

    subroutine session_members(leader, is_brief, members)
        integer(c_int), intent(in) :: leader
        logical, intent(in) :: is_brief
        integer(c_int), allocatable, intent(out) :: members(:)
#ifdef FORTSTD_LINUX
        type(string_list_t) :: names
        type(status_t) :: status
        integer, allocatable :: kinds(:)
        character(len=:), allocatable :: text
        integer(c_int) :: pid, last
        integer :: k
        allocate (members(0))
        if (is_brief) then
            ! Numbers go up, and in that time they cannot all have been used. So
            ! members lie between the leader and the last process of the system.
            call file_read_all('/proc/loadavg', text, status)
            last = 0
            if (status%ok()) last = number_in(text(index(text, ' ', back=.true.) + 1:len(text) - 1))
            if (last >= leader .and. last - leader < 1000) then
                do pid = leader + 1, last
                    if (c_getsid(pid) == leader) call append(members, pid)
                end do
                return
            end if
        end if
        call folder_list('/proc', names, kinds, status)
        do k = 1, names%n
            if (verify(names%items(k)%s, '0123456789') > 0) cycle
            pid = number_in(names%items(k)%s)
            if (pid == leader) cycle
            if (c_getsid(pid) == leader) call append(members, pid)
        end do
#endif
#ifdef FORTSTD_MACOS
        integer(c_int), allocatable :: all(:)
        integer(c_int) :: n
        integer :: k
        allocate (members(0))
        ! more than macOS allows, so that one call suffices
        allocate (all(100000))
        n = c_all_processes(all, int(4 * size(all), c_int))
        do k = 1, n
            if (all(k) == leader .or. all(k) == 0) cycle
            if (c_getsid(all(k)) == leader) call append(members, all(k))
        end do
#endif
    end subroutine session_members

    recursive subroutine add_children(pid, family)
        integer(c_int), intent(in) :: pid
        integer(c_int), allocatable, intent(inout) :: family(:)
        integer(c_int), allocatable :: children(:)
        integer(c_int) :: rc
        integer :: k
        call children_of(pid, children)
        do k = 1, size(children)
            rc = c_kill(children(k), SIGSTOP)
            call append(family, children(k))
            call add_children(children(k), family)
        end do
    end subroutine add_children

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
        integer :: k, first, last
        allocate (children(0))
        call folder_list(process_file(pid, 'task'), threads, kinds, status)
        do k = 1, threads%n
            call file_read_all(process_file(pid, 'task/' // threads%items(k)%s // '/children'), text, status)
            first = 1
            do
                last = index(text(first:), ' ') + first - 2
                if (last < first) exit
                call append(children, number_in(text(first:last)))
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

#ifdef FORTSTD_LINUX
    pure integer function digits_of(number) result(n)
        integer(c_int), intent(in) :: number
        integer(c_int) :: rest
        n = 1
        rest = number / 10
        do while (rest > 0)
            n = n + 1
            rest = rest / 10
        end do
    end function digits_of

    pure function process_file(pid, name) result(path)
        !! The length is not deferred because of GCC bug 113797, see fortstd_program.
        integer(c_int), intent(in) :: pid
        character(*), intent(in) :: name
        character(len=7 + digits_of(pid) + len(name)) :: path
        integer(c_int) :: rest
        integer :: k
        path = '/proc/'
        path(len(path) - len(name):) = '/' // name
        rest = pid
        do k = 6 + digits_of(pid), 7, -1
            path(k:k) = achar(ichar('0') + mod(rest, 10_c_int))
            rest = rest / 10
        end do
    end function process_file

    pure integer(c_int) function number_in(digits) result(number)
        character(*), intent(in) :: digits
        integer :: k
        number = 0
        do k = 1, len(digits)
            number = 10 * number + ichar(digits(k:k)) - ichar('0')
        end do
    end function number_in
#endif
#endif
#endif
#endif
end module fortstd_family_posix
