module fortstd_box_posix
#ifdef FORTSTD_LINUX
    !! Programs that see one folder as `/` and nothing else of the computer.
    !!
    !!     caller -- keeper -- first -- program -- its descendants
    !!               |________ new users, mounts, network, names
    !!                         |_____________ new process numbers
    !!
    !! The keeper prepares the namespaces. `first` has the number 1 in there,
    !! so Linux ends all others with it. It reports how the program ended. The
    !! keeper ends `first` when the caller closes the control pipe or ends, and
    !! is itself done when nothing is left.
    !!
    !! After `fork` nothing here allocates memory or uses the runtime library,
    !! since another thread of the caller may have held a lock of them.
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_host_posix, only: last_error
    use fortstd_pipe_posix, only: make_pipe, close_fd, keep_from_waiting, pollfd_t, c_poll, POLLIN
    implicit none
    private

    public :: box_start, box_report, box_possible

    integer(c_int), parameter :: ENOENT = 2, EINTR = 4, EEXIST = 17, ENOSYS = 38
    integer(c_int), parameter :: SIGKILL = 9, SIG_SETMASK = 2, F_DUPFD = 0, F_SETFD = 2, FD_CLOEXEC = 1
    integer(c_int), parameter :: O_WRONLY = 1, O_RDWR = 2, O_CREAT = 64
    integer(c_int), parameter :: PR_SET_PDEATHSIG = 1, PR_CAPBSET_DROP = 24, PR_SET_SECUREBITS = 28, &
        PR_SET_NO_NEW_PRIVS = 38, RLIMIT_CORE = 4
    integer(c_long), parameter :: SYS_CLOSE_RANGE = 436, SYS_PIDFD_OPEN = 434
    ! users, mounts, control groups, name of the computer, messages, processes and network
    integer(c_int), parameter :: ALL_NEW = int(z'7E020000')
    integer(c_long), parameter :: MS_RDONLY = 1, MS_NOSUID = 2, MS_NOEXEC = 8, MS_REMOUNT = 32, MS_BIND = 4096, &
        MS_REC = 16384, MS_PRIVATE = 262144
    integer(c_int), parameter :: MNT_DETACH = 2
    integer(c_int), parameter :: START_FD = 3, REPORT_FD = 4, CONTROL_FD = 5
    character(kind=c_char), parameter :: NUL = c_null_char
    character(len=8), parameter :: DEVICES(5) = [character(len=8) :: 'null'//NUL, 'zero'//NUL, 'full'//NUL, &
        'random'//NUL, 'urandom'//NUL]
    character(kind=c_char), target, save :: here(2) = ['.', NUL]

    integer, save :: possible = 0       ! 1 yes, -1 no, 0 not tried yet

    interface
        function c_fork() bind(C, name='fork') result(pid)
            import :: c_int
            integer(c_int) :: pid
        end function c_fork

        function c_setsid() bind(C, name='setsid') result(session)
            import :: c_int
            integer(c_int) :: session
        end function c_setsid

        subroutine c_exit(code) bind(C, name='_exit')
            import :: c_int
            integer(c_int), value :: code
        end subroutine c_exit

        function c_unshare(flags) bind(C, name='unshare') result(rc)
            import :: c_int
            integer(c_int), value :: flags
            integer(c_int) :: rc
        end function c_unshare

        function c_mount(source, target, kind, flags, options) bind(C, name='mount') result(rc)
            import :: c_int, c_long, c_char
            character(kind=c_char), intent(in) :: source(*), target(*), kind(*), options(*)
            integer(c_long), value :: flags
            integer(c_int) :: rc
        end function c_mount

        function c_umount(target, flags) bind(C, name='umount2') result(rc)
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: target(*)
            integer(c_int), value :: flags
            integer(c_int) :: rc
        end function c_umount

        function c_chdir(path) bind(C, name='chdir') result(rc)
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int) :: rc
        end function c_chdir

        function c_mkdir(path, mode) bind(C, name='mkdir') result(rc)
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int), value :: mode
            integer(c_int) :: rc
        end function c_mkdir

        function c_open(path, flags, mode) bind(C, name='open') result(fd)
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int), value :: flags, mode
            integer(c_int) :: fd
        end function c_open

        function c_control(fd, command, value) bind(C, name='fcntl') result(rc)
            import :: c_int
            integer(c_int), value :: fd, command, value
            integer(c_int) :: rc
        end function c_control

        function c_dup2(from, to) bind(C, name='dup2') result(fd)
            import :: c_int
            integer(c_int), value :: from, to
            integer(c_int) :: fd
        end function c_dup2

        function c_close(fd) bind(C, name='close') result(rc)
            import :: c_int
            integer(c_int), value :: fd
            integer(c_int) :: rc
        end function c_close

        function c_read(fd, buffer, n) bind(C, name='read') result(got)
            import :: c_int, c_size_t, c_int64_t
            integer(c_int), value :: fd
            integer(c_int64_t), intent(out) :: buffer(*)
            integer(c_size_t), value :: n
            integer(c_size_t) :: got
        end function c_read

        function c_write_numbers(fd, buffer, n) bind(C, name='write') result(done)
            import :: c_int, c_size_t, c_int64_t
            integer(c_int), value :: fd
            integer(c_int64_t), intent(in) :: buffer(*)
            integer(c_size_t), value :: n
            integer(c_size_t) :: done
        end function c_write_numbers

        function c_write_text(fd, buffer, n) bind(C, name='write') result(done)
            import :: c_int, c_size_t, c_char
            integer(c_int), value :: fd
            character(kind=c_char), intent(in) :: buffer(*)
            integer(c_size_t), value :: n
            integer(c_size_t) :: done
        end function c_write_text

        function c_prctl(option, a, b, c, d) bind(C, name='prctl') result(rc)
            import :: c_int, c_long
            integer(c_int), value :: option
            integer(c_long), value :: a, b, c, d
            integer(c_int) :: rc
        end function c_prctl

        function c_signal(number, action) bind(C, name='signal') result(before)
            import :: c_int, c_intptr_t
            integer(c_int), value :: number
            integer(c_intptr_t), value :: action
            integer(c_intptr_t) :: before
        end function c_signal

        function c_sigprocmask(how, signals, old) bind(C, name='sigprocmask') result(rc)
            import :: c_int, c_int64_t, c_ptr
            integer(c_int), value :: how
            integer(c_int64_t), intent(in) :: signals(*)
            type(c_ptr), value :: old
            integer(c_int) :: rc
        end function c_sigprocmask

        function c_setrlimit(what, limits) bind(C, name='setrlimit') result(rc)
            import :: c_int, c_int64_t
            integer(c_int), value :: what
            integer(c_int64_t), intent(in) :: limits(2)
            integer(c_int) :: rc
        end function c_setrlimit

        function c_kill(pid, number) bind(C, name='kill') result(rc)
            import :: c_int
            integer(c_int), value :: pid, number
            integer(c_int) :: rc
        end function c_kill

        function c_wait4(pid, status, options, usage) bind(C, name='wait4') result(rc)
            import :: c_int, c_int64_t
            integer(c_int), value :: pid, options
            integer(c_int), intent(out) :: status
            integer(c_int64_t), intent(inout) :: usage(*)
            integer(c_int) :: rc
        end function c_wait4

        function c_execve(file, arguments, environment) bind(C, name='execve') result(rc)
            import :: c_int, c_ptr, c_char
            character(kind=c_char), intent(in) :: file(*)
            type(c_ptr), value :: arguments, environment
            integer(c_int) :: rc
        end function c_execve

        function c_syscall(number, a, b, c) bind(C, name='syscall') result(rc)
            import :: c_long
            integer(c_long), value :: number, a, b, c
            integer(c_long) :: rc
        end function c_syscall

        function c_uname(facts) bind(C, name='uname') result(rc)
            import :: c_int, c_char
            character(kind=c_char), intent(out) :: facts(*)
            integer(c_int) :: rc
        end function c_uname

        function c_getuid() bind(C, name='geteuid') result(id)
            import :: c_int
            integer(c_int) :: id
        end function c_getuid

        function c_getgid() bind(C, name='getegid') result(id)
            import :: c_int
            integer(c_int) :: id
        end function c_getgid
    end interface

contains

    logical function box_possible()
        !! Tried once, since a system can forbid each of the steps. Everything
        !! has worked if only the program is missing.
        type(c_ptr), target :: nothing(1)
        integer(c_int) :: keeper, report, control, e

        if (possible == 0) then
            nothing = c_null_ptr
            e = box_start('fortstd-has-no-such-program', '', '', c_loc(nothing), c_loc(nothing), &
                [-1_c_int, -1_c_int, -1_c_int], keeper, report, control)
            possible = merge(1, -1, e == ENOENT)
        end if
        box_possible = possible == 1
    end function box_possible

    integer(c_int) function box_start(program, root, folder, arguments, environment, streams, keeper, &
            report, control) result(e)
        !! `program` and `folder` are names inside. `streams` are descriptors,
        !! or -1 for nothing. An empty `root` stands for a new empty folder.
        character(len=*), intent(in) :: program, root, folder
        type(c_ptr), intent(in) :: arguments, environment
        integer(c_int), intent(in) :: streams(3)
        integer(c_int), intent(out) :: keeper, report, control
        integer(c_int) :: starting(2), reporting(2), controlling(2)
        character(len=len(program) + 2) :: file
        character(len=len(root) + 5) :: place
        character(len=len(folder) + 2) :: inside
        character(len=32) :: users, groups
        integer(c_long) :: pivot
        integer(c_int64_t) :: failure(1)
        integer(c_size_t) :: got

        keeper = -1
        report = -1
        control = -1
        pivot = number_of_pivot_root()
        e = merge(ENOSYS, 0_c_int, pivot < 0)
        if (e /= 0) return
        file = '/'//program//NUL
        place = root//NUL
        if (root == '') place = '/tmp'//NUL
        inside = '/'//folder//NUL
        call one_number(c_getuid(), users)
        call one_number(c_getgid(), groups)
        reporting = -1
        controlling = -1
        e = make_pipe(starting)
        if (e == 0) e = make_pipe(reporting)
        if (e == 0) e = make_pipe(controlling)
        if (e == 0) then
            keeper = c_fork()
            if (keeper == 0) call keep()
            if (keeper < 0) e = last_error()
        end if
        call close_fd(starting(2))
        call close_fd(reporting(2))
        call close_fd(controlling(1))
        if (e == 0) then
            ! the program closes the pipe by its start, or somebody writes why not
            do
                got = c_read(starting(1), failure, 8_c_size_t)
                if (got >= 0) exit
                if (last_error() /= EINTR) exit
            end do
            if (got /= 0) then
                e = merge(int(failure(1), c_int), ENOSYS, got == 8)
                call reap(keeper)
                keeper = -1
            end if
        end if
        call close_fd(starting(1))
        if (e == 0) then
            report = reporting(1)
            control = controlling(2)
            call keep_from_waiting(report)
        else
            call close_fd(reporting(1))
            call close_fd(controlling(2))
        end if

    contains

        subroutine keep()
            integer(c_int64_t) :: usage(32), mask(16)
            type(pollfd_t) :: events(2)
            integer(c_int) :: rc, fds(6), first, status
            integer(c_long) :: alert
            integer(c_intptr_t) :: before
            integer :: i

            rc = c_prctl(PR_SET_PDEATHSIG, 0_c_long, 0_c_long, 0_c_long, 0_c_long)
            rc = c_setsid()
            do i = 1, 64
                before = c_signal(int(i, c_int), 0_c_intptr_t)
            end do
            mask = 0
            rc = c_sigprocmask(SIG_SETMASK, mask, c_null_ptr)
            ! above all numbers that are filled below
            fds(1:3) = streams
            fds(4) = starting(2)
            fds(5) = reporting(2)
            fds(6) = controlling(1)
            do i = 1, 6
                if (fds(i) < 0) fds(i) = c_open('/dev/null'//NUL, O_RDWR, 0_c_int)
                fds(i) = c_control(fds(i), F_DUPFD, 16_c_int)
            end do
            do i = 1, 6
                rc = c_dup2(fds(i), int(i - 1, c_int))
            end do
            rc = int(c_syscall(SYS_CLOSE_RANGE, 6_c_long, 4294967295_c_long, 0_c_long), c_int)
            do i = START_FD, CONTROL_FD
                rc = c_control(int(i, c_int), F_SETFD, FD_CLOEXEC)
            end do

            if (c_unshare(ALL_NEW) /= 0) call fail()
            call write_file('/proc/self/setgroups'//NUL, 'deny')
            call write_file('/proc/self/uid_map'//NUL, users)
            call write_file('/proc/self/gid_map'//NUL, groups)
            call enter_root()

            first = c_fork()
            if (first < 0) call fail()
            if (first == 0) call be_first()
            do i = 0, REPORT_FD
                rc = c_close(int(i, c_int))
            end do
            alert = c_syscall(SYS_PIDFD_OPEN, int(first, c_long), 0_c_long, 0_c_long)
            events%events = POLLIN
            events(1)%fd = CONTROL_FD
            events(2)%fd = int(alert, c_int)
            do
                rc = c_poll(events, 2_c_long, -1_c_int)
                if (rc > 0) exit
            end do
            if (events(1)%revents /= 0) rc = c_kill(first, SIGKILL)
            do
                rc = c_wait4(first, status, 0_c_int, usage)
                if (rc == first) exit
            end do
            call c_exit(0_c_int)
        end subroutine keep

        subroutine enter_root()
            !! The folder becomes `/`, with the five devices in /dev, and
            !! everything else disappears.
            integer(c_int) :: rc, fd
            integer :: i

            if (c_mount('none'//NUL, '/'//NUL, NUL, ior(MS_REC, MS_PRIVATE), NUL) /= 0) call fail()
            if (root == '') then
                rc = c_mount('tmpfs'//NUL, place, 'tmpfs'//NUL, 0_c_long, NUL)
            else
                rc = c_mount(place, place, NUL, ior(MS_BIND, MS_REC), NUL)
            end if
            if (rc /= 0) call fail()
            if (c_chdir(place) /= 0) call fail()
            if (c_mkdir('dev'//NUL, int(o'755', c_int)) /= 0) then
                if (last_error() /= EEXIST) call fail()
            end if
            if (c_mount('tmpfs'//NUL, 'dev'//NUL, 'tmpfs'//NUL, ior(MS_NOSUID, MS_NOEXEC), &
                'mode=755,size=64k'//NUL) /= 0) call fail()
            do i = 1, size(DEVICES)
                fd = c_open('dev/'//DEVICES(i), ior(O_WRONLY, O_CREAT), int(o'666', c_int))
                if (fd < 0) call fail()
                rc = c_close(fd)
                if (c_mount('/dev/'//DEVICES(i), 'dev/'//DEVICES(i), NUL, MS_BIND, NUL) /= 0) call fail()
            end do
            if (c_mount('none'//NUL, 'dev'//NUL, NUL, MS_REMOUNT + MS_BIND + MS_RDONLY + MS_NOSUID + MS_NOEXEC, &
                NUL) /= 0) call fail()
            ! puts the old root over the new one, from where it is removed
            if (c_syscall(pivot, transfer(c_loc(here), 0_c_long), transfer(c_loc(here), 0_c_long), &
                0_c_long) /= 0) call fail()
            if (c_umount('.'//NUL, MNT_DETACH) /= 0) call fail()
            if (c_chdir('/'//NUL) /= 0) call fail()
        end subroutine enter_root

        subroutine be_first()
            integer(c_int64_t) :: usage(32), result(3)
            integer(c_int) :: program_id, status, rc
            integer(c_size_t) :: done
            integer(int64), parameter :: LOW = 4294967295_int64
            integer :: i

            rc = c_prctl(PR_SET_PDEATHSIG, int(SIGKILL, c_long), 0_c_long, 0_c_long, 0_c_long)
            rc = c_close(CONTROL_FD)
            rc = c_setsid()
            program_id = c_fork()
            if (program_id < 0) call fail()
            if (program_id == 0) call be_program()
            do i = 0, START_FD
                rc = c_close(int(i, c_int))
            end do
            usage = 0
            do
                rc = c_wait4(-1_c_int, status, 0_c_int, usage)
                if (rc == program_id) exit
            end do
            result(1) = status
            result(2) = (usage(1) + usage(3)) * 1000000000_int64 + &
                (iand(usage(2), LOW) + iand(usage(4), LOW)) * 1000_int64
            result(3) = usage(5) * 1024
            done = c_write_numbers(REPORT_FD, result, 24_c_size_t)
            call c_exit(0_c_int)
        end subroutine be_first

        subroutine be_program()
            !! User 0, but without any right that this could bring.
            integer(c_int64_t) :: none(2)
            integer(c_int) :: rc
            integer :: i

            rc = c_setsid()
            if (c_chdir(inside) /= 0) call fail()
            none = 0
            rc = c_setrlimit(RLIMIT_CORE, none)
            do i = 0, 63
                rc = c_prctl(PR_CAPBSET_DROP, int(i, c_long), 0_c_long, 0_c_long, 0_c_long)
            end do
            if (c_prctl(PR_SET_SECUREBITS, 3_c_long, 0_c_long, 0_c_long, 0_c_long) /= 0) call fail()
            if (c_prctl(PR_SET_NO_NEW_PRIVS, 1_c_long, 0_c_long, 0_c_long, 0_c_long) /= 0) call fail()
            rc = c_execve(file, arguments, environment)
            call fail()
        end subroutine be_program

        subroutine write_file(name, text)
            character(len=*), intent(in) :: name, text
            integer(c_int) :: fd, rc

            fd = c_open(name, O_WRONLY, 0_c_int)
            if (fd < 0) call fail()
            if (c_write_text(fd, text, len_trim(text, c_size_t)) < 0) call fail()
            rc = c_close(fd)
        end subroutine write_file

        subroutine fail()
            integer(c_int64_t) :: number(1)
            integer(c_size_t) :: done

            number(1) = last_error()
            done = c_write_numbers(START_FD, number, 8_c_size_t)
            call c_exit(127_c_int)
        end subroutine fail
    end function box_start

    subroutine box_report(report, status, cpu_time, peak_memory, found)
        !! How the program ended, once the keeper has. Without a report it was
        !! stopped.
        integer(int64), intent(in) :: report
        integer(c_int), intent(out) :: status
        integer(int64), intent(out) :: cpu_time, peak_memory
        logical, intent(out) :: found
        integer(c_int64_t) :: result(3)

        result = 0
        found = c_read(int(report, c_int), result, 24_c_size_t) == 24
        status = SIGKILL
        if (found) status = int(result(1), c_int)
        cpu_time = result(2)
        peak_memory = result(3)
    end subroutine box_report

    subroutine reap(pid)
        integer(c_int), intent(in) :: pid
        integer(c_int64_t) :: usage(32)
        integer(c_int) :: rc, status

        do
            rc = c_wait4(pid, status, 0_c_int, usage)
            if (rc == pid) return
            if (last_error() /= EINTR) return
        end do
    end subroutine reap

    subroutine one_number(id, text)
        !! The line that makes `id` the user 0.
        integer(c_int), intent(in) :: id
        character(len=*), intent(out) :: text

        write (text, '(a, i0, a)') '0 ', iand(int(id, int64), 4294967295_int64), ' 1'
    end subroutine one_number

    integer(c_long) function number_of_pivot_root() result(number)
        !! It differs between processors, and no macro of the compiler names
        !! them.
        character(kind=c_char) :: facts(65*6)
        character(len=6) :: machine
        integer :: i

        facts = NUL
        number = -1
        if (c_uname(facts) /= 0) return
        do i = 1, 6
            machine(i:i) = facts(4*65 + i)
        end do
        if (machine == 'x86_64') number = 155
        if (machine == 'aarch6' .or. machine == 'riscv6') number = 41
    end function number_of_pivot_root
#endif
end module fortstd_box_posix
