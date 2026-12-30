module fortstd_wait_fortos
#ifdef FORTSTD_FORTOS
    !! What this program waits for on FortOS, in one list for all its queues, as
    !! there are no threads: whoever waits for the screen or for one queue can
    !! ask to be woken by the others too.
    use iso_c_binding, only: c_loc
    use iso_fortran_env, only: int64
    implicit none
    private
    public :: system_call, sleep_fortos, ticks_of
    public :: wait_add, wait_drop, wait_drop_all, wait_among, wait_for_any
    public :: ITEM_READ, ITEM_PROGRAM, ITEM_SCREEN

    integer(int64), parameter :: ITEM_READ = 1, ITEM_PROGRAM = 2, ITEM_SCREEN = 3
    integer(int64), parameter :: TICK = 10000000_int64
    integer, parameter :: AT_ONCE = 32          ! of one call of the kernel

    ! Three numbers for each source: its queue, the kind and the number of the object
    integer(int64), allocatable, save :: sources(:, :)

    interface
        subroutine fortrt_system_call(number, a, b, c, d, e, f, result)
            import :: int64
            integer(int64), intent(in) :: number, a, b, c, d, e, f
            integer(int64), intent(out) :: result
        end subroutine fortrt_system_call
    end interface

contains

    integer(int64) function system_call(number, handle, a, b, c, d, e) result(answer)
        !! An operation of the kernel, see design/PROCESSES.md of FortOS.
        integer, intent(in) :: number
        integer(int64), intent(in) :: handle
        integer(int64), intent(in), optional :: a, b, c, d, e
        integer(int64) :: values(5)
        values = 0
        if (present(a)) values(1) = a
        if (present(b)) values(2) = b
        if (present(c)) values(3) = c
        if (present(d)) values(4) = d
        if (present(e)) values(5) = e
        call fortrt_system_call(int(number, int64), handle, values(1), values(2), values(3), values(4), &
            values(5), answer)
    end function system_call

    pure integer(int64) function ticks_of(time) result(ticks)
        !! Of the clock that ends a wait, -1 for a negative time: no end. The
        !! first tick may come before a full one has elapsed.
        integer(int64), intent(in) :: time
        ticks = -1
        if (time == 0) ticks = 0
        if (time > 0) ticks = 2 + (time - 1) / TICK
    end function ticks_of

    subroutine sleep_fortos(time)
        integer(int64), intent(in) :: time
        integer(int64) :: ignored
        integer(int64), target :: unused(2)
        unused = 0
        ignored = system_call(59, 5_int64, transfer(c_loc(unused), 0_int64), 0_int64, ticks_of(max(1_int64, time)))
    end subroutine sleep_fortos

    subroutine wait_add(queue, kind, number)
        integer(int64), intent(in) :: queue, kind, number
        integer(int64), allocatable :: more(:, :)
        integer :: n
        if (.not. allocated(sources)) allocate (sources(3, 0))
        n = size(sources, 2)
        allocate (more(3, n + 1))
        more(:, 1:n) = sources
        more(:, n + 1) = [queue, kind, number]
        call move_alloc(more, sources)
    end subroutine wait_add

    subroutine wait_drop(queue, kind, number)
        integer(int64), intent(in) :: queue, kind, number
        integer :: k
        if (.not. allocated(sources)) return
        do k = 1, size(sources, 2)
            if (any(sources(:, k) /= [queue, kind, number])) cycle
            sources = sources(:, pack([(k, k=1, size(sources, 2))], [(k, k=1, size(sources, 2))] /= k))
            return
        end do
    end subroutine wait_drop

    subroutine wait_drop_all(queue)
        integer(int64), intent(in) :: queue
        integer :: k
        if (.not. allocated(sources)) return
        sources = sources(:, pack([(k, k=1, size(sources, 2))], sources(1, :) /= queue))
    end subroutine wait_drop_all

    integer function wait_among(items, time) result(ready)
        !! The first ready one of `items` (kind and number of each), 0 after
        !! `time` nanoseconds, negative: no limit. Several calls may be needed
        !! for more than 32 of them, which then look again at every tick.
        integer(int64), intent(in), target :: items(:, :)
        integer(int64), intent(in) :: time
        integer(int64), target :: some(2, AT_ONCE)
        integer(int64) :: rest, step
        integer :: first, n
        n = size(items, 2)
        rest = time
        do
            do first = 1, max(1, n), AT_ONCE
                some = 0
                some(:, 1:min(AT_ONCE, n - first + 1)) = items(:, first:min(n, first + AT_ONCE - 1))
                step = 0
                if (n <= AT_ONCE) step = ticks_of(rest)
                ready = int(system_call(59, 5_int64, transfer(c_loc(some), 0_int64), &
                    int(min(AT_ONCE, n - first + 1), int64), step))
                if (ready > 0) ready = ready + first - 1
                if (ready > 0) return
            end do
            ready = 0
            if (n <= AT_ONCE .or. rest == 0) return
            call sleep_fortos(TICK)
            if (rest > 0) rest = max(0_int64, rest - 2 * TICK)
        end do
    end function wait_among

    logical function wait_for_any(time, screen) result(is_ready)
        !! Until a source of any queue of this program is ready, with `screen`
        !! also until a key or the mouse says something.
        integer(int64), intent(in) :: time
        logical, intent(in) :: screen
        integer(int64), allocatable :: items(:, :)
        integer :: n
        n = 0
        if (allocated(sources)) n = size(sources, 2)
        allocate (items(2, n + 1))
        if (n > 0) items(:, 1:n) = sources(2:3, :)
        items(:, n + 1) = [ITEM_SCREEN, 0_int64]
        if (.not. screen) items = items(:, 1:n)
        is_ready = wait_among(items, time) > 0
    end function wait_for_any
#endif
end module fortstd_wait_fortos
