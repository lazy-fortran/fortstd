module fortstd_store_fortos
#ifdef FORTSTD_FORTOS
    !! Questions to the program store of FortOS through a common memory. The
    !! places in it and the order of the steps stand in store/requests.f90
    !! there. One question is open at a time, as a program has no threads.
    use iso_c_binding, only: c_f_pointer, c_int8_t, c_loc, c_null_ptr, c_ptr
    use iso_fortran_env, only: int64
    use fortstd_wait_fortos, only: system_call, wait_among, ITEM_READ
    implicit none
    private
    public :: store_ask, store_memory, view_memory, forget_view, HEAD_LENGTH

    integer, parameter :: HEAD_LENGTH = 16
    ! Places as numbers of 8 bytes from 1 on, and the bytes in front of what goes along
    integer, parameter :: ASKED = 1, ANSWERED = 9, LENGTH = 17, ROOM_THERE = 18, ANSWER_LENGTH = 19, HEAD = 25
    integer(int64), parameter :: FRONT = 4096, PAGE = 2097152
    integer(int64), parameter :: OWN_MEMORY = 4, OBJECTS = 5, NUMBER_DIFFERS = 4

    integer(int64), save :: connection = 0, place = 0, bytes = 0
    ! The other side changes these, and it may look as soon as ASKED has grown
    integer(int64), pointer, contiguous, volatile, save :: numbers(:) => null()
    integer(c_int8_t), pointer, contiguous, volatile, save :: content(:) => null()

contains

    integer(int64) function store_ask(question, from, n, to, room) result(got)
        !! The answer takes the place of the question. `n` bytes at `from` go
        !! along, up to `room` bytes come to `to`. Negative: there is no store,
        !! this program has no right to it, or the answer does not fit.
        integer(int64), intent(inout) :: question(HEAD_LENGTH)
        type(c_ptr), intent(in) :: from, to
        integer(int64), intent(in) :: n, room
        integer(c_int8_t), pointer, contiguous :: outgoing(:), incoming(:)
        integer(int64) :: items(2, 2), turn
        got = -1
        if (connection == 0) call connect()
        if (connection /= 0 .and. max(n, room) > bytes - FRONT) call share(max(n, room))
        if (connection == 0) return
        call c_f_pointer(from, outgoing, [n])
        numbers(HEAD:HEAD + HEAD_LENGTH - 1) = question
        content(FRONT + 1:FRONT + n) = outgoing
        numbers(LENGTH) = n
        numbers(ROOM_THERE) = room
        turn = numbers(ASKED)
        items(:, 1) = [NUMBER_DIFFERS + ishft(turn, 8), place + 8 * (ANSWERED - 1)]
        items(:, 2) = [ITEM_READ, connection]
        numbers(ASKED) = turn + 1
        if (wait_among(items, -1_int64) /= 1) then
            call leave()
            return
        end if
        got = numbers(ANSWER_LENGTH)
        if (got < 0 .or. got > room) then
            got = -1
            return
        end if
        call c_f_pointer(to, incoming, [got])
        question = numbers(HEAD:HEAD + HEAD_LENGTH - 1)
        incoming = content(FRONT + 1:FRONT + got)
    end function store_ask

    integer(int64) function store_memory() result(handle)
        !! Of the memory that the store sends behind its answer, 0: there is none.
        integer(int64), target :: said, memory
        memory = 0
        handle = 0
        if (system_call(52, connection, transfer(c_loc(said), 0_int64), 8_int64, transfer(c_loc(memory), 0_int64)) < 0) return
        handle = max(memory, 0_int64)
    end function store_memory

    type(c_ptr) function view_memory(memory, n) result(view)
        !! The first `n` bytes, to be read only, in place of the handle. Null: no room.
        integer(int64), intent(in) :: memory, n
        integer(int64) :: ignored, at
        view = c_null_ptr
        at = system_call(55, memory, 1_int64, n)
        ignored = system_call(53, memory)
        if (at > 0) view = transfer(at, view)
    end function view_memory

    logical function forget_view(view)
        type(c_ptr), intent(in) :: view
        forget_view = system_call(56, OWN_MEMORY, transfer(view, 0_int64)) == 0
    end function forget_view

    subroutine connect()
        character(len=5), target :: name
        name = 'store'
        connection = max(0_int64, system_call(58, OBJECTS, transfer(c_loc(name), 0_int64), len(name, int64)))
    end subroutine connect

    subroutine share(room)
        !! A new memory takes the place of the present one.
        integer(int64), intent(in) :: room
        integer(int64), target :: said
        integer(int64) :: memory, sent, ignored
        type(c_ptr) :: address
        call let_go()
        said = (room + FRONT + PAGE - 1) / PAGE * PAGE
        sent = -1
        memory = system_call(54, OWN_MEMORY, said)
        if (memory > 0) then
            place = system_call(55, memory, 2_int64, said)
            if (place /= 0) sent = system_call(51, connection, transfer(c_loc(said), 0_int64), 8_int64, memory)
            ignored = system_call(53, memory)
        end if
        if (sent /= 8) then
            call leave()
            return
        end if
        bytes = said
        address = transfer(place, address)
        call c_f_pointer(address, numbers, [FRONT / 8])
        call c_f_pointer(address, content, [bytes])
    end subroutine share

    subroutine let_go()
        integer(int64) :: ignored
        if (place /= 0) ignored = system_call(56, OWN_MEMORY, place)
        place = 0
        bytes = 0
        nullify (numbers, content)
    end subroutine let_go

    subroutine leave()
        integer(int64) :: ignored
        call let_go()
        ignored = system_call(53, connection)
        connection = 0
    end subroutine leave
#endif
end module fortstd_store_fortos
