module fortstd_ready_posix
#ifndef FORTSTD_WINDOWS
#ifndef FORTSTD_WEB
#ifdef FORTSTD_POSIX
    !! Many connections at one place: epoll on Linux, kqueue on macOS. Each
    !! function returns 0, the error number of the system or one of NET_...
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_host_posix, only: last_error, host_close
    use fortstd_pipe_posix, only: milliseconds
    use fortstd_ready_types
    use fortstd_system, only: time_steady
    use fortstd_system_types, only: NO_HANDLE
    implicit none
    private

    public :: ready_make, ready_put, ready_drop, ready_take, ready_signal, ready_destroy

    integer(c_int), parameter :: EINTR = 4, ENOENT = 2
    integer, parameter :: MOST_AT_ONCE = 256

#ifdef FORTSTD_LINUX
    integer(c_int), parameter :: CLOSE_ON_EXEC = int(o'2000000'), NONBLOCK = 2048
    integer(c_int), parameter :: CTL_ADD = 1, CTL_DROP = 2, CTL_CHANGE = 3
    integer(c_int32_t), parameter :: EPOLLIN = 1, EPOLLOUT = 4, EPOLLERR = 8, EPOLLHUP = 16
    integer(int64), parameter :: BELL_TAG = int(z'5A5A5A5A5A5A5A5A', int64)
#endif
#ifdef FORTSTD_MACOS
    integer(c_int16_t), parameter :: EVFILT_READ = -1, EVFILT_WRITE = -2, EVFILT_USER = -10
    integer(c_int16_t), parameter :: EV_ADD = 1, EV_DELETE = 2, EV_ENABLE = 4, EV_DISABLE = 8, EV_CLEAR = 32
    integer(c_int16_t), parameter :: EV_ERROR = 16384
    integer, parameter :: EV_EOF_BIT = 15
    integer(c_int32_t), parameter :: NOTE_TRIGGER = int(z'1000000', c_int32_t)

    type, bind(C) :: kevent_t
        integer(c_intptr_t) :: ident = 0
        integer(c_int16_t) :: filter = 0, flags = 0
        integer(c_int32_t) :: detail = 0
        integer(c_intptr_t) :: data = 0
        integer(c_int64_t) :: tag = 0
    end type kevent_t

    type, bind(C) :: timespec_t
        integer(c_int64_t) :: seconds = 0, nanoseconds = 0
    end type timespec_t
#endif

    interface
#ifdef FORTSTD_LINUX
        function c_epoll_create(flags) bind(C, name='epoll_create1') result(fd)
            import :: c_int
            integer(c_int), value :: flags
            integer(c_int) :: fd
        end function c_epoll_create

        function c_epoll_ctl(set, action, fd, event) bind(C, name='epoll_ctl') result(rc)
            import :: c_int, c_int32_t
            integer(c_int), value :: set, action, fd
            integer(c_int32_t), intent(in) :: event(*)
            integer(c_int) :: rc
        end function c_epoll_ctl

        function c_epoll_wait(set, events, most, timeout) bind(C, name='epoll_wait') result(n)
            import :: c_int, c_int32_t
            integer(c_int), value :: set, most, timeout
            integer(c_int32_t), intent(inout) :: events(*)
            integer(c_int) :: n
        end function c_epoll_wait

        function c_eventfd(start, flags) bind(C, name='eventfd') result(fd)
            import :: c_int
            integer(c_int), value :: start, flags
            integer(c_int) :: fd
        end function c_eventfd

        function c_eventfd_read(fd, value) bind(C, name='eventfd_read') result(rc)
            import :: c_int, c_int64_t
            integer(c_int), value :: fd
            integer(c_int64_t), intent(out) :: value
            integer(c_int) :: rc
        end function c_eventfd_read

        function c_eventfd_write(fd, value) bind(C, name='eventfd_write') result(rc)
            import :: c_int, c_int64_t
            integer(c_int), value :: fd
            integer(c_int64_t), value :: value
            integer(c_int) :: rc
        end function c_eventfd_write
#endif
#ifdef FORTSTD_MACOS
        function c_kqueue() bind(C, name='kqueue') result(fd)
            import :: c_int
            integer(c_int) :: fd
        end function c_kqueue

        function c_kevent(set, changes, n_changes, events, most, timeout) bind(C, name='kevent') result(n)
            import :: c_int, c_ptr, kevent_t
            integer(c_int), value :: set, n_changes, most
            type(kevent_t), intent(in) :: changes(*)
            type(kevent_t), intent(inout) :: events(*)
            type(c_ptr), value :: timeout
            integer(c_int) :: n
        end function c_kevent
#endif
    end interface

contains

    subroutine ready_destroy(ready)
        type(ready_t), intent(inout) :: ready
        integer(c_int) :: ignored
        if (ready%bell /= NO_HANDLE) ignored = host_close(ready%bell)
        if (ready%handle /= NO_HANDLE) ignored = host_close(ready%handle)
        ready = ready_t()
    end subroutine ready_destroy

#ifdef FORTSTD_LINUX
    integer(c_int) function ready_make(ready) result(e)
        type(ready_t), intent(inout) :: ready
        integer(c_int32_t) :: event(4)
        integer(c_int) :: fd
        e = 0
        fd = c_epoll_create(CLOSE_ON_EXEC)
        if (fd < 0) then
            e = last_error()
            return
        end if
        ready%handle = fd
        fd = c_eventfd(0_c_int, ior(CLOSE_ON_EXEC, NONBLOCK))
        if (fd < 0) then
            e = last_error()
            return
        end if
        ready%bell = fd
        event(1) = EPOLLIN
        event(2:) = int(z'5A5A5A5A', c_int32_t)     ! BELL_TAG, wherever it lies
        if (c_epoll_ctl(int(ready%handle, c_int), CTL_ADD, fd, event) /= 0) e = last_error()
        if (e == 0) e = ready_signal(ready)
        if (e /= 0) return
        ! x86 has the tag directly behind the events, other processors leave
        ! four bytes between. gfortran does not tell which processor it is.
        event = 0
        if (c_epoll_wait(int(ready%handle, c_int), event, 1_c_int, 0_c_int) /= 1) then
            e = ENOENT
        else
            ready%is_packed = event(2) /= 0
            call silence(ready)
        end if
    end function ready_make

    subroutine silence(ready)
        type(ready_t), intent(in) :: ready
        integer(c_int64_t) :: count
        integer(c_int) :: ignored
        ignored = c_eventfd_read(int(ready%bell, c_int), count)
    end subroutine silence

    integer(c_int) function ready_signal(ready) result(e)
        type(ready_t), intent(in) :: ready
        e = 0
        if (c_eventfd_write(int(ready%bell, c_int), 1_c_int64_t) /= 0) e = last_error()
    end function ready_signal

    integer(c_int) function ready_put(ready, handle, tag, reads, writes, is_new) result(e)
        type(ready_t), intent(in) :: ready
        integer(int64), intent(in) :: handle, tag
        logical, intent(in) :: reads, writes, is_new
        integer(c_int32_t) :: event(4)
        event = 0
        if (reads) event(1) = ior(event(1), EPOLLIN)
        if (writes) event(1) = ior(event(1), EPOLLOUT)
        if (ready%is_packed) then
            event(2:3) = transfer(tag, event(2:3))
        else
            event(3:4) = transfer(tag, event(3:4))
        end if
        e = 0
        if (c_epoll_ctl(int(ready%handle, c_int), merge(CTL_ADD, CTL_CHANGE, is_new), int(handle, c_int), &
            event) /= 0) e = last_error()
    end function ready_put

    integer(c_int) function ready_drop(ready, handle) result(e)
        type(ready_t), intent(in) :: ready
        integer(int64), intent(in) :: handle
        integer(c_int32_t) :: event(4)
        event = 0
        e = 0
        if (c_epoll_ctl(int(ready%handle, c_int), CTL_DROP, int(handle, c_int), event) /= 0) e = last_error()
    end function ready_drop

    integer(c_int) function ready_take(ready, events, n, deadline) result(e)
        type(ready_t), intent(in) :: ready
        type(ready_event_t), intent(inout) :: events(:)
        integer, intent(out) :: n
        integer(int64), intent(in) :: deadline
        integer(c_int32_t) :: found(4 * MOST_AT_ONCE)
        integer(int64) :: tag, rest
        integer(c_int) :: count
        integer :: k, at, stride
        n = 0
        e = 0
        rest = -1
        if (deadline >= 0) rest = max(0_int64, deadline - time_steady())
        count = c_epoll_wait(int(ready%handle, c_int), found, int(min(size(events), MOST_AT_ONCE), c_int), &
            milliseconds(rest))
        if (count < 0) then
            ! a signal: whoever waits may want to look whether it shall stop
            e = last_error()
            if (e == EINTR) e = 0
            return
        end if
        stride = merge(3, 4, ready%is_packed)
        do k = 1, count
            at = (k - 1) * stride + 1
            tag = transfer(found(at + stride - 2:at + stride - 1), tag)
            if (tag == BELL_TAG) then
                call silence(ready)
                cycle
            end if
            n = n + 1
            events(n)%tag = tag
            events(n)%has_ended = iand(found(at), ior(EPOLLERR, EPOLLHUP)) /= 0
            events(n)%can_read = iand(found(at), EPOLLIN) /= 0 .or. events(n)%has_ended
            events(n)%can_write = iand(found(at), EPOLLOUT) /= 0 .or. events(n)%has_ended
        end do
    end function ready_take
#endif

#ifdef FORTSTD_MACOS
    integer(c_int) function ready_make(ready) result(e)
        type(ready_t), intent(inout) :: ready
        integer(c_int) :: fd
        e = 0
        fd = c_kqueue()
        if (fd < 0) then
            e = last_error()
            return
        end if
        ready%handle = fd
        e = apply(ready, [kevent_t(filter=EVFILT_USER, flags=ior(EV_ADD, EV_CLEAR))])
    end function ready_make

    integer(c_int) function apply(ready, changes) result(e)
        type(ready_t), intent(in) :: ready
        type(kevent_t), intent(in) :: changes(:)
        type(kevent_t) :: nothing(1)
        e = 0
        if (c_kevent(int(ready%handle, c_int), changes, size(changes, kind=c_int), nothing, 0_c_int, &
            c_null_ptr) < 0) e = last_error()
    end function apply

    integer(c_int) function ready_signal(ready) result(e)
        type(ready_t), intent(in) :: ready
        e = apply(ready, [kevent_t(filter=EVFILT_USER, detail=NOTE_TRIGGER)])
    end function ready_signal

    integer(c_int) function ready_put(ready, handle, tag, reads, writes, is_new) result(e)
        !! Both filters are always there, so that a change needs no history.
        type(ready_t), intent(in) :: ready
        integer(int64), intent(in) :: handle, tag
        logical, intent(in) :: reads, writes, is_new
        type(kevent_t) :: changes(2)
        associate (unused => is_new); end associate
        changes%ident = handle
        changes%tag = tag
        changes(1)%filter = EVFILT_READ
        changes(2)%filter = EVFILT_WRITE
        changes(1)%flags = ior(EV_ADD, merge(EV_ENABLE, EV_DISABLE, reads))
        changes(2)%flags = ior(EV_ADD, merge(EV_ENABLE, EV_DISABLE, writes))
        e = apply(ready, changes)
    end function ready_put

    integer(c_int) function ready_drop(ready, handle) result(e)
        type(ready_t), intent(in) :: ready
        integer(int64), intent(in) :: handle
        type(kevent_t) :: changes(2)
        changes%ident = handle
        changes%flags = EV_DELETE
        changes(1)%filter = EVFILT_READ
        changes(2)%filter = EVFILT_WRITE
        e = apply(ready, changes)
    end function ready_drop

    integer(c_int) function ready_take(ready, events, n, deadline) result(e)
        type(ready_t), intent(in) :: ready
        type(ready_event_t), intent(inout) :: events(:)
        integer, intent(out) :: n
        integer(int64), intent(in) :: deadline
        type(kevent_t) :: found(MOST_AT_ONCE)
        type(timespec_t), target :: rest
        type(c_ptr) :: limit
        integer(int64) :: left
        integer(c_int) :: count
        integer :: k
        n = 0
        e = 0
        limit = c_null_ptr
        if (deadline >= 0) then
            left = max(0_int64, deadline - time_steady())
            rest = timespec_t(left / 1000000000, modulo(left, 1000000000_int64))
            limit = c_loc(rest)
        end if
        count = c_kevent(int(ready%handle, c_int), found, 0_c_int, found, int(min(size(events), MOST_AT_ONCE), &
            c_int), limit)
        if (count < 0) then
            e = last_error()
            if (e == EINTR) e = 0
            return
        end if
        do k = 1, count
            if (found(k)%filter == EVFILT_USER) cycle
            n = n + 1
            events(n)%tag = found(k)%tag
            events(n)%can_read = found(k)%filter == EVFILT_READ
            events(n)%can_write = found(k)%filter == EVFILT_WRITE
            ! at the reading end it only means that the other side sends no more
            events(n)%has_ended = iand(found(k)%flags, EV_ERROR) /= 0 .or. &
                (events(n)%can_write .and. btest(found(k)%flags, EV_EOF_BIT))
        end do
    end function ready_take
#endif
#endif
#endif
#endif
end module fortstd_ready_posix
