module keeper_cases
    !! The test keeps copies of itself running. What a copy does follows from
    !! the first letters of its file name. All times are 100 times shorter
    !! than usual.
    use iso_fortran_env, only: int64
    use fortstd_keeper, only: keep, keeper_t, KEEPER_AGAIN
    use fortstd_program
    use fortstd_status
    use fortstd_string, only: string_list_t, str
    use fortstd_system
    use fortstd_versions
    use fortstd_test, only: test_suite_t, test_suite_init, test_suite_summary, test_suite_exit, test_assert
    implicit none

    integer(int64), parameter :: SECOND = 1000000000_int64
    type(test_suite_t) :: suite
    type(status_t) :: status
    character(len=:), allocatable :: self, base, folder

contains

    ! roles

    subroutine act_keeper(place, until_done)
        character(*), intent(in) :: place
        logical, intent(in) :: until_done
        type(keeper_t) :: keeper
        type(status_t) :: outcome
        keeper%folder = place // '/versions'
        call keeper%work%push('work')
        call keeper%work%push(place)
        call keeper%check%push('check')
        call keeper%check%push(place)
        keeper%interval = SECOND
        keeper%trial = 3 * SECOND
        keeper%pause = SECOND / 10
        keeper%patience = 2 * SECOND
        keeper%until_done = until_done
        call system_catch_stop(outcome)
        call keep(keeper, outcome)
        if (.not. outcome%ok()) stop 1, quiet=.true.
    end subroutine act_keeper

    subroutine act_work(place, name)
        !! Says every 20 ms that it works.
        character(*), intent(in) :: place, name
        type(status_t) :: outcome
        call system_catch_stop(outcome)
        if (index(name, 'dies') == 1) then
            call time_sleep(SECOND / 5)
            stop 3, quiet=.true.
        end if
        do while (.not. system_stop_requested())
            if (index(name, 'done') == 1) call count_run(place)
            call look_for_end(place)
            call file_write_all(place // '/works', name, outcome)
            call time_sleep(SECOND / 50)
        end do
        call file_write_all(place // '/clean', name, outcome)
    end subroutine act_work

    subroutine look_for_end(place)
        !! The file `end` has the code with which a person closes the program.
        character(*), intent(in) :: place
        character(len=:), allocatable :: code
        type(status_t) :: outcome
        call file_read_all(place // '/end', code, outcome)
        if (.not. outcome%ok()) return
        call file_remove(place // '/end', outcome)
        select case (code)
        case ('done')
            stop 0, quiet=.true.
        case ('again')
            stop KEEPER_AGAIN, quiet=.true.
        case ('fall')
            stop 3, quiet=.true.
        end select
    end subroutine look_for_end

    subroutine count_run(place)
        !! A line for each, then the end.
        character(*), intent(in) :: place
        character(len=:), allocatable :: runs
        type(status_t) :: outcome
        call file_read_all(place // '/runs', runs, outcome)
        if (.not. outcome%ok()) runs = ''
        call file_write_all(place // '/runs', runs // 'x', outcome)
        stop
    end subroutine count_run

    subroutine act_check(place, name)
        !! The file `server` names the version that the server offers.
        character(*), intent(in) :: place, name
        character(len=:), allocatable :: offered
        type(status_t) :: outcome
        if (index(name, 'mute') == 1) stop 1, quiet=.true.
        call file_read_all(place // '/server', offered, outcome)
        if (.not. outcome%ok()) stop 1, quiet=.true.    ! no server
        if (offered == '' .or. offered == name) return
        if (versions_refused(place // '/versions', offered)) return
        call file_copy(place // '/' // offered, place // '/versions/' // offered, outcome)
        if (outcome%ok()) call versions_offer(place // '/versions', offered, outcome)
        if (.not. outcome%ok()) stop 1, quiet=.true.
    end subroutine act_check

    ! cases

    subroutine new_place(name)
        character(*), intent(in) :: name
        folder = base // '/' // name
        call folder_create(folder, status)
        call good('new folder')
        call set_server('')
    end subroutine new_place

    subroutine set_server(name)
        !! Offers a program of this name. `none`: it answers no more.
        character(*), intent(in) :: name
        if (name == 'none') then
            call file_remove(folder // '/server', status)
            return
        end if
        if (name /= '') call file_copy(self, folder // '/' // name, status)
        call file_write_all(folder // '/server', name, status)
    end subroutine set_server

    subroutine start_keeper(run, for_person)
        type(program_t), intent(out) :: run
        logical, intent(in), optional :: for_person
        type(job_t) :: job
        job%program = self
        if (present(for_person)) then
            call job%arguments%push('window')
        else
            call job%arguments%push('keep')
        end if
        call job%arguments%push(folder)
        call program_start(run, job, status)
        call good('start the keeper')
    end subroutine start_keeper

    subroutine works(name, limit, what)
        !! Waits until this version works.
        character(*), intent(in) :: name, what
        integer, intent(in) :: limit        ! seconds
        character(len=:), allocatable :: found
        type(status_t) :: outcome
        integer(int64) :: deadline
        deadline = time_steady() + limit * SECOND
        call file_remove(folder // '/works', outcome)
        found = ''
        do while (time_steady() < deadline)
            call file_read_all(folder // '/works', found, outcome)
            if (.not. outcome%ok()) found = ''
            if (found == name) exit
            call time_sleep(SECOND / 100)
        end do
        call check(found == name, what)
    end subroutine works

    subroutine is_current(name, limit, what)
        character(*), intent(in) :: name, what
        integer, intent(in) :: limit
        character(len=:), allocatable :: found
        integer(int64) :: deadline
        deadline = time_steady() + limit * SECOND
        do
            call versions_current(folder // '/versions', found)
            if (found == name .or. time_steady() > deadline) exit
            call time_sleep(SECOND / 100)
        end do
        call check(found == name, what)
    end subroutine is_current

    subroutine wait_for_log(text, limit, what)
        character(*), intent(in) :: text, what
        integer, intent(in) :: limit
        character(len=:), allocatable :: log
        type(status_t) :: outcome
        integer(int64) :: deadline
        logical :: is_there
        deadline = time_steady() + limit * SECOND
        is_there = .false.
        do while (.not. is_there .and. time_steady() < deadline)
            call file_read_all(folder // '/versions/log', log, outcome)
            if (outcome%ok()) is_there = index(log, text) > 0
            call time_sleep(SECOND / 100)
        end do
        call check(is_there, what)
        if (.not. is_there) print '(a)', log
    end subroutine wait_for_log

    subroutine updates()
        type(program_t) :: run
        type(program_result_t) :: result
        character(len=:), allocatable :: runs
        call new_place('updates')
        call start_keeper(run)
        call works(own_name(), 10, 'without versions the installed program works')
        call set_server('good 1')
        call is_current('good 1', 10, 'a new version is accepted')
        call works('good 1', 1, 'and works')
        call set_server('dies 2')
        call wait_for_log('dies 2 is refused', 10, 'one that ends is refused')
        call works('good 1', 5, 'and the one before returns')
        call set_server('mute 3')
        call works('mute 3', 5, 'a silent one works during its trial')
        call wait_for_log('mute 3 is refused', 10, 'and is refused at the end')
        call works('good 1', 5, 'then the one before returns')
        call set_server('good 4')
        call works('good 4', 10, 'the next one is tried')
        call wait_for_log('good 4 is in use', 10, 'and accepted')
        call check(.not. file_exists(folder // '/versions/good 1'), 'the old one is removed')
        call check(.not. versions_refused(folder // '/versions', 'good 1'), 'which was never refused')
        call set_server('done 5')
        call wait_for_log('done 5 is in use', 10, 'one that has done its work is accepted too')
        call time_sleep(SECOND)
        call file_read_all(folder // '/runs', runs, status)
        call check(len(runs) > 2 .and. len(runs) < 25, 'and works again from time to time')
        call set_server('good 6')
        call works('good 6', 10, 'until a newer one comes')
        if (system_name() /= 'windows') then
            call program_stop(run, status, politely=.true.)
            call program_result(run, result, status, wait=.true.)
            call check(result%exit_code == 0 .and. file_exists(folder // '/clean'), 'all end cleanly')
        end if
        call program_close(run, status)
    end subroutine updates

    subroutine server_goes()
        !! While a version is on trial that could never report.
        type(program_t) :: run
        call new_place('server')
        call start_keeper(run)
        call set_server('mute 1')
        call works('mute 1', 10, 'the trial begins')
        call set_server('none')
        call wait_for_log('mute 1 is not to blame', 10, 'without a server nobody can report')
        call works(own_name(), 5, 'the program before returns')
        call check(.not. versions_refused(folder // '/versions', 'mute 1'), 'the version gets another trial')
        call program_close(run, status)
    end subroutine server_goes

    subroutine closed_by_person()
        !! A window: no version ends it, and it is not opened again.
        type(program_t) :: run
        type(program_result_t) :: result
        character(len=:), allocatable :: next
        integer :: trials
        call new_place('window')
        call start_keeper(run, for_person=.true.)
        call works(own_name(), 10, 'the window is open')
        call set_server('good 1')
        call wait_for_next('good 1', 'a new version waits')
        call time_sleep(SECOND)
        call works(own_name(), 1, 'and the open one is left alone')
        call end_with('again')
        call works('good 1', 5, 'until it wants to be started again')
        call is_current('good 1', 10, 'the new one is accepted')
        call set_server('dies 2')
        call wait_for_next('dies 2', 'one that falls waits')
        call end_with('again')
        call wait_for_log('dies 2 is refused', 5, 'and is refused')
        call works('good 1', 5, 'the one before is opened instead')
        call set_server('mute 3')
        call wait_for_next('mute 3', 'a silent one waits')
        call end_with('done')
        call program_result(run, result, status, wait=.true.)
        call check(result%exit_code == 0, 'a closed window is the end')
        call start_keeper(run, for_person=.true.)
        call works('mute 3', 5, 'what waited is opened the next time')
        call end_with('done')
        call program_result(run, result, status, wait=.true.)
        call versions_next(folder // '/versions', next, trials)
        call check(next == 'mute 3' .and. trials == 0, 'a trial that was closed soon does not count')
        call start_keeper(run, for_person=.true.)
        call time_sleep(4 * SECOND)
        call works('mute 3', 1, 'a window without a report is not closed')
        call end_with('done')
        call program_result(run, result, status, wait=.true.)
        call start_keeper(run, for_person=.true.)
        call works('good 1', 5, 'but the next time the one before is opened')
        call end_with('fall')
        call works(own_name(), 5, 'one that falls at its start gives way to the installed one')
        call end_with('fall')
        call program_result(run, result, status, wait=.true.)
        call check(result%exit_code == 0, 'whose fall is the end')
    end subroutine closed_by_person

    subroutine end_with(code)
        character(*), intent(in) :: code
        call file_write_all(folder // '/end', code, status)
    end subroutine end_with

    subroutine wait_for_next(name, what)
        character(*), intent(in) :: name, what
        character(len=:), allocatable :: found
        integer :: trials, k
        do k = 1, 1000
            call versions_next(folder // '/versions', found, trials)
            if (found == name) exit
            call time_sleep(SECOND / 100)
        end do
        call check(found == name, what)
    end subroutine wait_for_next

    subroutine broken_files()
        !! What a damaged disk or a foreign hand could leave.
        type(program_t) :: run
        character(len=:), allocatable :: place
        call new_place('broken')
        place = folder // '/versions'
        call folder_create(place, status)
        call file_write_all(place // '/good 1', 'no program', status, permissions=int(o'755'))
        call versions_accept(place, 'good 1', status)
        call good('a damaged program is in use')
        call file_write_all(place // '/next', 'good', status)
        call start_keeper(run)
        call works(own_name(), 20, 'the installed one replaces it')
        call program_close(run, status)
        call file_write_all(place // '/current', '../../bin/sh' // new_line('a') // '0' // new_line('a'), status)
        call start_keeper(run)
        call works(own_name(), 10, 'a name outside the folder counts as none')
        call program_close(run, status)
        call versions_offer(place, 'current', status)
        call check(status%code == STD_ERR_ARGUMENT, 'a version cannot be called as one of the lists')
        call versions_offer(place, 'missing', status)
        call check(status%code == STD_ERR_NOT_FOUND, 'nor be missing')
        call versions_try(place, 'dies 1', 3, status)
        call start_keeper(run)
        call wait_for_log('its trials were cut off', 5, 'three trials that were cut off are enough')
        call program_close(run, status)
    end subroutine broken_files

    subroutine two_keepers()
        type(program_t) :: run, second
        type(program_result_t) :: result
        call new_place('two')
        call start_keeper(run)
        call works(own_name(), 10, 'the first keeper')
        call start_keeper(second)
        call program_result(second, result, status, wait=.true.)
        call check(result%exit_code /= 0, 'a second one ends at once')
        call works(own_name(), 2, 'and the first goes on')
        call program_close(second, status)
        call program_close(run, status)
    end subroutine two_keepers

    subroutine kills(rounds)
        !! The keeper falls at any moment of an update. What `current` names
        !! must always be a program.
        integer, intent(in) :: rounds
        type(program_t) :: run
        character(len=:), allocatable :: name, last
        character(len=1) :: byte
        integer(int64) :: age
        integer :: k, accepted
        logical :: is_whole
        call new_place('kills')
        is_whole = .true.
        accepted = 0
        last = ''
        do k = 1, rounds
            call set_server('good ' // str(k))
            call start_keeper(run)
            call random_bytes(byte, 1_int64, status)
            age = iachar(byte) * SECOND / 128       ! an update takes about 1 s
            call time_sleep(age)
            call program_close(run, status)
            call versions_current(folder // '/versions', name)
            if (name /= '') is_whole = is_whole .and. is_equal(folder // '/versions/' // name)
            if (name /= last) accepted = accepted + 1
            last = name
        end do
        call check(is_whole, 'the version in use is always whole')
        call check(accepted > rounds / 10, 'updates succeeded in between: ' // str(accepted))
        call set_server('good last')
        call start_keeper(run)
        call is_current('good last', 10, 'after all kills an update still works')
        call program_close(run, status)
    end subroutine kills

    logical function is_equal(name)
        character(*), intent(in) :: name
        type(file_info_t) :: own, other
        type(status_t) :: outcome
        is_equal = .false.
        call file_info(self, own, outcome)
        call file_info(name, other, outcome)
        if (outcome%ok()) is_equal = own%size == other%size
    end function is_equal

    function own_name() result(name)
        character(len=:), allocatable :: name
        name = self(scan(self, '/\', back=.true.) + 1:)
    end function own_name

    subroutine good(what)
        character(*), intent(in) :: what
        if (status%ok()) then
            call test_assert(suite, .true., what)
        else
            call test_assert(suite, .false., what, status%message)
        end if
    end subroutine good

    subroutine check(is_right, what)
        logical, intent(in) :: is_right
        character(*), intent(in) :: what
        call test_assert(suite, is_right, what)
    end subroutine check

end module keeper_cases

program test_keeper
    use keeper_cases
    implicit none
    type(string_list_t) :: arguments
    integer :: rounds
    call program_own(self, status)
    call program_arguments(arguments)
    if (arguments%n == 2) then
        select case (arguments%items(1)%s)
        case ('keep')
            call act_keeper(arguments%items(2)%s, .false.)
        case ('window')
            call act_keeper(arguments%items(2)%s, .true.)
        case ('work')
            call act_work(arguments%items(2)%s, own_name())
        case ('check')
            call act_check(arguments%items(2)%s, own_name())
        end select
        stop
    end if
    call test_suite_init(suite, 'keeper')
    if (system_can(CAN_START_PROGRAMS)) then
        rounds = 20
        if (arguments%n == 1) read (arguments%items(1)%s, *) rounds
        call folder_create_temporary('fortstd keeper-', base, status)
        call updates()
        call server_goes()
        call closed_by_person()
        call broken_files()
        call two_keepers()
        call kills(rounds)
        call folder_remove_tree(base, status)
    end if
    call test_suite_summary(suite)
    call test_suite_exit(suite)
end program test_keeper
