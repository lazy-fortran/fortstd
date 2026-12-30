#ifdef FORTSTD_WEB
#define FORTSTD_NO_PROGRAMS
#endif
#ifndef FORTSTD_POSIX
#ifndef FORTSTD_WINDOWS
#ifndef FORTSTD_FORTOS
#define FORTSTD_NO_PROGRAMS
#endif
#endif
#endif
module fortstd_program_none
#ifdef FORTSTD_NO_PROGRAMS
    !! Systems that cannot start programs, such as the browser.
    use iso_c_binding, only: c_int, c_char
    use iso_fortran_env, only: int64
    use fortstd_program_types
    use fortstd_string, only: string_list_t
    use fortstd_terminal_types, only: terminal_size_t
    implicit none
    private

    public :: jobs_start, jobs_collect, jobs_stop, jobs_release, jobs_measure, jobs_hold, jobs_let_go, &
        jobs_environment, jobs_replace, jobs_resize
    public :: queue_make, queue_add, queue_take, queue_drop, queue_destroy, queue_signal
    public :: own_input

    integer(c_int), parameter :: MISSING = 1

contains

    subroutine jobs_environment(list)
        type(string_list_t), intent(out) :: list
    end subroutine jobs_environment

    integer(c_int) function jobs_start(job, run) result(e)
        type(job_t), intent(in) :: job
        type(program_t), intent(inout) :: run
        e = MISSING
    end function jobs_start

    integer(c_int) function jobs_collect(run, ended) result(e)
        type(program_t), intent(inout) :: run
        logical, intent(out) :: ended
        ended = .false.
        e = MISSING
    end function jobs_collect

    integer(c_int) function jobs_stop(run, politely) result(e)
        type(program_t), intent(inout) :: run
        logical, intent(in) :: politely
        e = MISSING
    end function jobs_stop

    integer(c_int) function jobs_measure(run) result(e)
        type(program_t), intent(inout) :: run
        e = MISSING
    end function jobs_measure

    integer(c_int) function own_input(buffer, limit, got) result(e)
        character(kind=c_char), intent(inout) :: buffer(:)
        integer(int64), intent(in) :: limit
        integer(int64), intent(out) :: got
        got = -1
        e = MISSING
    end function own_input

    integer(c_int) function jobs_replace(job) result(e)
        type(job_t), intent(in) :: job
        e = MISSING
    end function jobs_replace

    integer(c_int) function jobs_hold(file) result(e)
        integer(int64), intent(in) :: file
        e = MISSING
    end function jobs_hold

    integer(c_int) function jobs_let_go(file) result(e)
        integer(int64), intent(in) :: file
        e = 0
    end function jobs_let_go

    integer(c_int) function jobs_resize(run, size) result(e)
        type(program_t), intent(in) :: run
        type(terminal_size_t), intent(in) :: size
        e = MISSING
    end function jobs_resize

    subroutine jobs_release(run)
        type(program_t), intent(inout) :: run
    end subroutine jobs_release

    integer(c_int) function queue_make(queue) result(e)
        type(queue_t), intent(inout) :: queue
        e = MISSING
    end function queue_make

    integer(c_int) function queue_add(queue, index) result(e)
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: index
        e = MISSING
    end function queue_add

    subroutine queue_drop(queue, index)
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: index
    end subroutine queue_drop

    subroutine queue_destroy(queue)
        type(queue_t), intent(inout) :: queue
    end subroutine queue_destroy

    integer(c_int) function queue_signal(queue) result(e)
        type(queue_t), intent(in) :: queue
        e = MISSING
    end function queue_signal

    integer(c_int) function queue_take(queue, limit, event) result(e)
        type(queue_t), intent(inout) :: queue
        integer(int64), intent(in) :: limit
        type(event_t), intent(inout) :: event
        e = MISSING
    end function queue_take
#endif
end module fortstd_program_none
