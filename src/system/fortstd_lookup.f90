module fortstd_lookup
    !! Addresses of names, searched by several threads, since the systems can
    !! only be asked for one name at a time and may take half a minute for an
    !! answer.
    !!
    !! `call lookup_open(lookup, status, threads=16, ready=ready)`
    !! `call lookup_ask(lookup, 'example.org', tag)`
    !! `call lookup_next(lookup, answer, found)`   after `ready_wait` returned
    use iso_c_binding, only: c_ptr, c_loc, c_f_pointer
    use iso_fortran_env, only: int64
    use fortstd_parallel, only: background_t, background_start, background_leave, lock_t, lock_take, lock_give, &
        bell_t, bell_wait, bell_ring
    use fortstd_ready, only: ready_t, ready_wake, network_addresses
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    implicit none
    private

    public :: lookup_open, lookup_ask, lookup_next, lookup_close

    type, public :: lookup_answer_t
        integer(int64) :: tag = 0
        type(status_t) :: status                ! as from `network_addresses`
        type(string_list_t) :: addresses        ! in numbers, the best one first
    end type lookup_answer_t

    type :: question_t
        character(len=:), allocatable :: host
        type(lookup_answer_t) :: answer
        type(question_t), pointer :: next => null()
    end type question_t

    type :: line_t
        type(question_t), pointer :: first => null(), last => null()
    end type line_t

    type :: desk_t
        !! What the threads share. The last user frees it.
        type(lock_t) :: lock
        type(bell_t) :: bell
        type(line_t) :: asked, answered
        type(ready_t) :: ready
        integer :: users = 0
        logical :: is_closed = .false.
    end type desk_t

    type, public :: lookup_t
        private
        type(desk_t), pointer :: desk => null()
    end type lookup_t

contains

    subroutine lookup_open(lookup, status, threads, ready)
        !! Each answer wakes `ready`, which has to stay open until after
        !! `lookup_close`.
        type(lookup_t), intent(out) :: lookup
        type(status_t), intent(out) :: status
        integer, intent(in) :: threads
        type(ready_t), intent(in), optional :: ready
        type(background_t) :: thread
        integer :: k
        allocate (lookup%desk)
        if (present(ready)) lookup%desk%ready = ready
        lookup%desk%users = 1
        do k = 1, max(1, threads)
            call lock_take(lookup%desk%lock)
            lookup%desk%users = lookup%desk%users + 1
            call lock_give(lookup%desk%lock)
            call background_start(thread, answer_all, c_loc(lookup%desk), status)
            call background_leave(thread)
            if (status%ok()) cycle
            call lock_take(lookup%desk%lock)
            lookup%desk%users = lookup%desk%users - 1
            call lock_give(lookup%desk%lock)
            call lookup_close(lookup)
            return
        end do
    end subroutine lookup_open

    subroutine lookup_ask(lookup, host, tag)
        type(lookup_t), intent(in) :: lookup
        character(*), intent(in) :: host
        integer(int64), intent(in) :: tag
        type(question_t), pointer :: question
        allocate (question)
        question%host = host
        question%answer%tag = tag
        call lock_take(lookup%desk%lock)
        call line_add(lookup%desk%asked, question)
        call bell_ring(lookup%desk%bell)
        call lock_give(lookup%desk%lock)
    end subroutine lookup_ask

    subroutine lookup_next(lookup, answer, found)
        !! One that has arrived, in any order. It never waits.
        type(lookup_t), intent(in) :: lookup
        type(lookup_answer_t), intent(out) :: answer
        logical, intent(out) :: found
        type(question_t), pointer :: question
        call lock_take(lookup%desk%lock)
        call line_take(lookup%desk%answered, question)
        call lock_give(lookup%desk%lock)
        found = associated(question)
        if (.not. found) return
        answer = question%answer
        deallocate (question)
    end subroutine lookup_next

    subroutine lookup_close(lookup)
        !! Returns at once. A search that has begun ends by itself.
        type(lookup_t), intent(inout) :: lookup
        if (.not. associated(lookup%desk)) return
        call lock_take(lookup%desk%lock)
        lookup%desk%is_closed = .true.
        call bell_ring(lookup%desk%bell, for_all=.true.)
        call leave(lookup%desk)
        lookup%desk => null()
    end subroutine lookup_close

    recursive subroutine answer_all(context)
        type(c_ptr), intent(in) :: context
        type(desk_t), pointer :: desk
        type(question_t), pointer :: question
        call c_f_pointer(context, desk)
        call lock_take(desk%lock)
        do
            do while (.not. desk%is_closed .and. .not. associated(desk%asked%first))
                call bell_wait(desk%bell, desk%lock)
            end do
            if (desk%is_closed) exit
            call line_take(desk%asked, question)
            call lock_give(desk%lock)
            call network_addresses(question%host, question%answer%addresses, question%answer%status)
            call lock_take(desk%lock)
            call line_add(desk%answered, question)
            if (.not. desk%is_closed) call ready_wake(desk%ready)
        end do
        call leave(desk)
    end subroutine answer_all

    subroutine leave(desk)
        !! With the lock taken, which is gone afterwards.
        type(desk_t), pointer, intent(inout) :: desk
        logical :: is_last
        desk%users = desk%users - 1
        is_last = desk%users == 0
        call lock_give(desk%lock)
        if (.not. is_last) return
        call line_clear(desk%asked)
        call line_clear(desk%answered)
        deallocate (desk)
    end subroutine leave

    subroutine line_add(line, question)
        type(line_t), intent(inout) :: line
        type(question_t), pointer, intent(in) :: question
        question%next => null()
        if (associated(line%first)) then
            line%last%next => question
        else
            line%first => question
        end if
        line%last => question
    end subroutine line_add

    subroutine line_take(line, question)
        type(line_t), intent(inout) :: line
        type(question_t), pointer, intent(out) :: question
        question => line%first
        if (associated(question)) line%first => question%next
    end subroutine line_take

    subroutine line_clear(line)
        type(line_t), intent(inout) :: line
        type(question_t), pointer :: question
        do
            call line_take(line, question)
            if (.not. associated(question)) exit
            deallocate (question)
        end do
    end subroutine line_clear

end module fortstd_lookup
