module fortstd_keeper
    !! Keeps a program running and replaces it by newer versions of itself.
    !! The keeper is usually the program that the system starts as a service.
    !! A program that ends with 0 has done its work and is started again after
    !! a tenth of the time between two checks.
    !!
    !! From time to time it starts the version in use a second time, with the
    !! arguments `check`. That one looks for a newer version, writes it into
    !! the folder and calls `versions_offer`. It ends with 0 if everything is
    !! well, for example if its server has answered.
    !!
    !! The new version is then on trial. It is accepted if it does not fail
    !! and its own `check` ends with 0 in time. Otherwise the old one returns,
    !! and the new one is refused for good, unless the check of the old one
    !! fails too: then the server is gone, and the new version is not to blame.
    !!
    !! With `until_done` a person opens and closes the program, for example a
    !! window. Then nothing is ended while it is in use: a new version waits
    !! until the program ends with `KEEPER_AGAIN` or is opened the next time,
    !! and any other end is one of the keeper too, unless the version has
    !! fallen soon after its start. The program finds what waits by
    !! `versions_next`.
    use iso_fortran_env, only: int64
    use fortstd_program
    use fortstd_status
    use fortstd_string, only: string_list_t, str
    use fortstd_system
    use fortstd_versions
    implicit none
    private

    public :: keep

    integer(int64), parameter :: SECOND = 1000000000_int64
    integer, parameter, public :: KEEPER_AGAIN = 75     ! the program wants to be started again, in its newest version
    integer, parameter :: MOST_TRIALS = 3       ! that may be cut off
    integer, parameter :: MOST_FALLS = 5        ! soon after the start, one after the other

    type, public :: keeper_t
        character(len=:), allocatable :: folder ! of the versions and nothing else, an absolute path
        character(len=:), allocatable :: own    ! program that starts if there is no other. The caller, if not allocated
        type(string_list_t) :: work             ! arguments for its work
        type(string_list_t) :: check            ! and for the look at newer versions. None, if empty
        integer(int64) :: interval = 3600 * SECOND  ! between two checks
        integer(int64) :: trial = 300 * SECOND      ! at most. It lasts at least a fifth of it
        integer(int64) :: pause = 10 * SECOND       ! before the program is started again
        integer(int64) :: patience = 40 * SECOND    ! for a clean end
        logical :: until_done = .false.             ! a person closes the program. It may use the caller's terminal
    end type keeper_t

    type :: life_t
        type(program_t) :: work, check
        logical :: works = .false., checks = .false., proved = .false.
        logical :: is_over = .false.                ! closed by a person
        character(len=:), allocatable :: name       ! version that works, '' for the own program
        character(len=:), allocatable :: candidate  ! the same during its trial, otherwise ''
        character(len=:), allocatable :: suspect    ! was silent in its trial
        integer(int64) :: start_at = 0, check_at = 0
        integer(int64) :: began = 0, trial_began = 0    ! the last start, and that of the trial
        integer :: falls = 0
    end type life_t

contains

    subroutine keep(keeper, status)
        !! Returns after `system_stop_requested`, or at once if another keeper
        !! has this folder. With `until_done` also after the end of the program.
        type(keeper_t), intent(in) :: keeper
        type(status_t), intent(out) :: status
        type(keeper_t) :: k
        type(life_t) :: life
        type(file_t) :: lock
        type(status_t) :: ignored
        k = keeper
        if (.not. allocated(k%own)) call program_own(k%own, status)
        if (status%ok()) call folder_create(k%folder, status, parents=.true.)
        if (status%ok()) call file_open(lock, k%folder // '/lock', OPEN_READ_WRITE, status, CREATE_IF_MISSING)
        if (.not. status%ok()) return
        call file_lock(lock, status, wait=.false.)
        if (status%ok()) call program_hold(lock, status)
        if (status%ok()) then
            call versions_clean(k%folder)
            call versions_current(k%folder, life%name)
            life%candidate = ''
            life%suspect = ''
            life%check_at = time_steady()
            life%start_at = time_steady()
            call try_next(k, life)
            do while (.not. (system_stop_requested() .or. life%is_over))
                call look_at_work(k, life)
                call look_at_check(k, life)
                call look_at_trial(k, life)
                call time_sleep(SECOND / 10)
            end do
            call end_both(k, life)
            call program_let_go(lock, ignored)
        end if
        call file_close(lock, ignored)
    end subroutine keep

    subroutine look_at_work(k, life)
        type(keeper_t), intent(in) :: k
        type(life_t), intent(inout) :: life
        integer :: code
        if (.not. life%works) then
            if (time_steady() >= life%start_at) call start_work(k, life)
            return
        end if
        if (.not. has_ended(life%work, code)) return
        life%works = .false.
        life%start_at = time_steady() + k%pause
        if (k%until_done .and. (code == 0 .or. code == KEEPER_AGAIN)) then
            call end_by_person(k, life, code)
            return
        end if
        if (code == 0) then
            life%start_at = time_steady() + k%interval / 10     ! nothing is left to do at the moment
            return
        end if
        call versions_tell(k%folder, title(life%name) // ' ended with code ' // str(code))
        if (life%candidate /= '') then
            call reject(k, life, 'it ended during its trial')
            return
        end if
        if (k%until_done) then
            life%is_over = life%name == '' .or. time_steady() - life%began >= k%trial / 5
            if (.not. life%is_over) call use_own(k, life, 'it falls soon after its start')
            return
        end if
        life%falls = merge(life%falls + 1, 0, time_steady() - life%began < k%trial / 5)
        if (life%falls >= MOST_FALLS) call use_own(k, life, 'it falls again and again')
    end subroutine look_at_work

    subroutine end_by_person(k, life, code)
        !! A version on trial that was closed before its time has not failed.
        type(keeper_t), intent(in) :: k
        type(life_t), intent(inout) :: life
        integer, intent(in) :: code
        type(status_t) :: status
        if (life%candidate /= '') then
            if (life%proved) then
                call accept(k, life)
            else if (time_steady() - life%trial_began > k%trial) then
                call versions_tell(k%folder, life%name // ' did not report in time')
                call go_back(k, life)
            else
                call versions_offer(k%folder, life%name, status)    ! counts its trials from the beginning
            end if
        end if
        life%is_over = code == 0
        if (life%is_over) return
        life%start_at = time_steady()
        life%candidate = ''
        call versions_current(k%folder, life%name)
        call try_next(k, life)
    end subroutine end_by_person

    subroutine start_work(k, life)
        type(keeper_t), intent(in) :: k
        type(life_t), intent(inout) :: life
        type(status_t) :: status
        call start(k, life%name, k%work, life%work, status, for_person=k%until_done)
        life%works = status%ok()
        life%began = time_steady()
        life%start_at = life%began + k%pause
        if (life%works) return
        call versions_tell(k%folder, status%message)
        if (life%candidate /= '') then
            call reject(k, life, 'it does not start')
        else
            call use_own(k, life, 'it does not start')
        end if
    end subroutine start_work

    subroutine use_own(k, life, reason)
        type(keeper_t), intent(in) :: k
        type(life_t), intent(inout) :: life
        character(*), intent(in) :: reason
        type(status_t) :: status
        life%falls = 0
        if (life%name == '') return
        call versions_tell(k%folder, 'back from ' // life%name // ' to the installed program: ' // reason)
        call versions_forget_current(k%folder, status)
        life%name = ''
    end subroutine use_own

    subroutine look_at_check(k, life)
        type(keeper_t), intent(in) :: k
        type(life_t), intent(inout) :: life
        type(status_t) :: status
        integer :: code
        if (k%check%n == 0) return
        if (.not. life%checks) then
            if (time_steady() < life%check_at) return
            call start(k, life%name, k%check, life%check, status)
            life%checks = status%ok()
            life%check_at = time_steady() + merge(k%interval, k%trial / 10, life%candidate == '')
            return
        end if
        if (.not. has_ended(life%check, code)) then
            if (time_steady() > life%check_at + k%interval) call end_program(life%check, 0_int64)
            return
        end if
        life%checks = .false.
        if (life%candidate /= '') then
            life%proved = code == 0
            return
        end if
        if (life%suspect /= '') call judge(k, life, code == 0)
        if (.not. k%until_done) call try_next(k, life)
    end subroutine look_at_check

    ! trials

    subroutine try_next(k, life)
        !! Starts the trial of the version that was offered, if there is one.
        type(keeper_t), intent(in) :: k
        type(life_t), intent(inout) :: life
        character(len=:), allocatable :: name
        type(status_t) :: status
        integer :: trials
        call versions_next(k%folder, name, trials)
        if (name == '') return
        if (trials >= MOST_TRIALS) then
            call versions_tell(k%folder, name // ' is refused: its trials were cut off')
            call versions_refuse(k%folder, name, status)
            return
        end if
        call versions_try(k%folder, name, trials + 1, status)
        if (.not. status%ok()) then
            call versions_tell(k%folder, status%message)
            return
        end if
        call versions_tell(k%folder, 'trial of ' // name // ' after ' // title(life%name))
        call end_both(k, life)
        life%candidate = name
        life%name = name
        life%proved = .false.
        life%start_at = time_steady()
        life%trial_began = life%start_at
        life%check_at = life%start_at
    end subroutine try_next

    subroutine look_at_trial(k, life)
        type(keeper_t), intent(in) :: k
        type(life_t), intent(inout) :: life
        integer(int64) :: age
        if (life%candidate == '') return
        age = time_steady() - life%trial_began
        if (life%proved .and. age >= k%trial / 5) then
            call accept(k, life)
        else if (age > k%trial .and. .not. k%until_done) then
            call versions_tell(k%folder, life%name // ' did not report in time')
            life%suspect = life%name
            call go_back(k, life)
            life%check_at = time_steady()
        end if
    end subroutine look_at_trial

    subroutine accept(k, life)
        type(keeper_t), intent(in) :: k
        type(life_t), intent(inout) :: life
        type(status_t) :: status
        call versions_accept(k%folder, life%name, status)
        if (status%ok()) then
            call versions_tell(k%folder, life%name // ' is in use')
            life%candidate = ''
            life%check_at = time_steady() + k%interval
        else
            call versions_tell(k%folder, status%message)
            call go_back(k, life)
        end if
    end subroutine accept

    subroutine go_back(k, life)
        !! To the version before the trial.
        type(keeper_t), intent(in) :: k
        type(life_t), intent(inout) :: life
        call end_both(k, life)
        life%candidate = ''
        call versions_forget_next(k%folder)
        call versions_current(k%folder, life%name)
        call versions_tell(k%folder, 'back to ' // title(life%name))
        life%start_at = time_steady()
        life%check_at = time_steady() + k%interval
    end subroutine go_back

    subroutine reject(k, life, reason)
        type(keeper_t), intent(in) :: k
        type(life_t), intent(inout) :: life
        character(*), intent(in) :: reason
        type(status_t) :: status
        call versions_tell(k%folder, life%name // ' is refused: ' // reason)
        call versions_refuse(k%folder, life%name, status)
        if (.not. status%ok()) call versions_tell(k%folder, status%message)
        call go_back(k, life)
    end subroutine reject

    subroutine judge(k, life, server_answers)
        !! The old version has asked the same as the silent one.
        type(keeper_t), intent(in) :: k
        type(life_t), intent(inout) :: life
        logical, intent(in) :: server_answers
        type(status_t) :: status
        if (server_answers) then
            call versions_tell(k%folder, life%suspect // ' is refused: ' // title(life%name) // ' could report')
            call versions_refuse(k%folder, life%suspect, status)
        else
            call versions_tell(k%folder, life%suspect // ' is not to blame: ' // title(life%name) // ' cannot report either')
            call versions_forget_next(k%folder)
        end if
        life%suspect = ''
    end subroutine judge

    ! programs

    subroutine start(k, name, arguments, run, status, for_person)
        type(keeper_t), intent(in) :: k
        character(*), intent(in) :: name
        type(string_list_t), intent(in) :: arguments
        type(program_t), intent(out) :: run
        type(status_t), intent(out) :: status
        logical, intent(in), optional :: for_person
        type(job_t) :: job
        if (present(for_person)) job%terminal = for_person
        if (job%terminal) job%input = stream_t(STREAM_SAME)
        job%program = k%own
        if (name /= '') job%program = k%folder // '/' // name
        job%arguments = arguments
        call program_start(run, job, status)
    end subroutine start

    logical function has_ended(run, code)
        type(program_t), intent(inout) :: run
        integer, intent(out) :: code
        type(program_result_t) :: result
        type(status_t) :: status
        call program_result(run, result, status)
        has_ended = status%code /= STD_ERR_BUSY
        code = merge(result%exit_code, -1, status%ok())
        if (has_ended) call program_close(run, status)
    end function has_ended

    subroutine end_both(k, life)
        type(keeper_t), intent(in) :: k
        type(life_t), intent(inout) :: life
        if (life%checks) call end_program(life%check, 0_int64)
        if (life%works) call end_program(life%work, k%patience)
        life%checks = .false.
        life%works = .false.
    end subroutine end_both

    subroutine end_program(run, patience)
        type(program_t), intent(inout) :: run
        integer(int64), intent(in) :: patience
        type(program_result_t) :: result
        type(status_t) :: status
        integer(int64) :: deadline
        deadline = time_steady() + patience
        if (patience > 0) call program_stop(run, status, politely=.true.)
        do while (time_steady() < deadline)
            call program_result(run, result, status)
            if (status%code /= STD_ERR_BUSY) exit
            call time_sleep(SECOND / 50)
        end do
        call program_close(run, status)
    end subroutine end_program

    pure function title(name)
        character(*), intent(in) :: name
        character(len=merge(len(name), 21, name /= '')) :: title
        title = name
        if (name == '') title = 'the installed program'
    end function title

end module fortstd_keeper
