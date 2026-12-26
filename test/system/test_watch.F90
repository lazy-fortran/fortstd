program test_watch
    !! Changes in a folder. The systems tell them in different numbers and
    !! order, so the tests wait for what must come.
    use iso_fortran_env, only: int64
    use fortstd_status
    use fortstd_string, only: string_list_t
    use fortstd_system
    use fortstd_program
    use fortstd_test, only: test_suite_t, test_suite_init, test_suite_summary, test_suite_exit, &
        test_assert, test_assert_equal_int
    implicit none

    integer(int64), parameter :: SECOND = 1000000000_int64
    integer, parameter :: TREE = 5, OTHER = 6
    character(*), parameter :: UMLAUT = char(195) // char(164)
    type(test_suite_t) :: suite
    type(status_t) :: st
    type(folder_t) :: top
    type(queue_t) :: queue
    character(len=:), allocatable :: base

    call test_suite_init(suite, 'fortstd_watch')
    call folder_create_temporary('fortstd watch ', base, st)
    call queue_open(queue, st)
    if (.not. system_can(CAN_START_PROGRAMS)) then
        call test_assert_equal_int(suite, STD_ERR_UNSUPPORTED, st%code, 'refused')
    else
        call folder_create('tree/a/b', st, open_base(), parents=.true.)
        call folder_create('tree/build/x', st, top, parents=.true.)
        call folder_create('outside/full/deep', st, top, parents=.true.)
        call file_write_all('outside/full/deep/file', 'x', st, top)
        call test_files()
        call test_folders()
        call test_without()
        call test_many()
        call test_together()
        call test_silent()
        call test_attributes()
        call test_flat()
        call test_end()
        call queue_close(queue, st)
        call test_assert(suite, st%ok(), 'close', message(st))
        call folder_close(top, st)
    end if
    call folder_remove_tree(base, st)
    call test_assert(suite, st%ok(), 'nobody uses the folder any more', message(st))
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    function open_base() result(folder)
        type(folder_t) :: folder
        call folder_open(top, base, st)
        folder = top
    end function open_base

    function message(status) result(text)
        type(status_t), intent(in) :: status
        character(len=:), allocatable :: text
        text = ''
        if (allocated(status%message)) text = status%message
    end function message

    subroutine watch(name, tag, without, below, attributes)
        character(*), intent(in) :: name
        integer, intent(in) :: tag
        type(string_list_t), intent(in), optional :: without
        logical, intent(in), optional :: below, attributes
        type(folder_t) :: folder
        type(status_t) :: other
        call folder_open(folder, name, st, top)
        call queue_folder(queue, folder, tag, st, without, below, attributes)
        call test_assert(suite, st%ok(), 'watch ' // name, message(st))
        call folder_close(folder, other)
    end subroutine watch

    logical function comes(kind, name, not_this, entry)
        !! Whether this event arrives, and `not_this` does not before it.
        integer, intent(in) :: kind
        character(*), intent(in) :: name
        character(*), intent(in), optional :: not_this
        integer, intent(in), optional :: entry
        type(event_t) :: event
        comes = .false.
        do
            call queue_wait(queue, event, st, 10 * SECOND)
            if (.not. st%ok() .or. event%kind == EVENT_NONE) return
            if (.not. allocated(event%text)) event%text = ''
            if (present(not_this)) then
                if (index(event%text, not_this) == 1) return
            end if
            if (event%kind == kind .and. event%text == name .and. len(event%text) == len(name)) exit
        end do
        comes = .true.
        if (present(entry)) comes = event%entry == entry .or. (event%entry == 0 .and. kind == EVENT_REMOVED)
    end function comes

    subroutine test_files()
        character(*), parameter :: NAME = 'a/b/new ' // UMLAUT // '.txt'
        call watch('tree', TREE)
        call file_write_all('tree/' // NAME, 'x', st, top)
        call test_assert(suite, comes(EVENT_CHANGED, NAME, entry=KIND_FILE), 'new file two folders below')
        call file_write_all('tree/' // NAME, 'more', st, top)
        call test_assert(suite, comes(EVENT_CHANGED, NAME), 'other contents')
        call file_remove('tree/' // NAME, st, top)
        call test_assert(suite, comes(EVENT_REMOVED, NAME, entry=KIND_FILE), 'removed file')
        call file_write_all('tree/old', 'x', st, top)
        call test_assert(suite, comes(EVENT_CHANGED, 'old'), 'file at the top')
        call name_rename('tree/old', 'tree/a/other', st, top, top)
        call test_assert(suite, comes(EVENT_CHANGED, 'a/other'), 'new name of a renamed file')
    end subroutine test_files

    subroutine test_folders()
        call folder_create('tree/c/d/e', st, top, parents=.true.)
        call file_write_all('tree/c/d/e/early', 'x', st, top)
        call test_assert(suite, comes(EVENT_CHANGED, 'c/d/e/early'), 'file in a folder that was just made')
        call time_sleep(SECOND / 5)
        call file_write_all('tree/c/d/e/late', 'x', st, top)
        call test_assert(suite, comes(EVENT_CHANGED, 'c/d/e/late'), 'file in it later')
        call name_rename('outside/full', 'tree/full', st, top, top)
        call test_assert(suite, comes(EVENT_CHANGED, 'full', entry=KIND_FOLDER), 'folder that was moved in')
        call file_write_all('tree/full/deep/more', 'x', st, top)
        call test_assert(suite, comes(EVENT_CHANGED, 'full/deep/more'), 'file in it')
        call name_rename('tree/full', 'tree/moved', st, top, top)
        call test_assert(suite, comes(EVENT_CHANGED, 'moved'), 'folder with a new name')
        call file_write_all('tree/moved/deep/more', 'again', st, top)
        call test_assert(suite, comes(EVENT_CHANGED, 'moved/deep/more', not_this='full/'), &
            'file in it has the new name')
        call folder_remove_tree('tree/moved', st, top)
        call test_assert(suite, comes(EVENT_REMOVED, 'moved', entry=KIND_FOLDER), 'removed folder')
    end subroutine test_folders

    subroutine test_without()
        type(string_list_t) :: without
        type(event_t) :: event
        call queue_remove(queue, TREE)
        call file_write_all('tree/unseen', 'x', st, top)
        call queue_wait(queue, event, st, SECOND / 2)
        call test_assert(suite, st%ok() .and. event%kind == EVENT_NONE, 'no event after the end of watching')
        call time_sleep(SECOND / 5)
        call without%push('build')
        call watch('tree', TREE, without)
        call file_write_all('tree/build/x/result', 'x', st, top)
        call file_write_all('tree/build/result', 'x', st, top)
        call time_sleep(SECOND / 5)
        call file_write_all('tree/building', 'x', st, top)
        call test_assert(suite, comes(EVENT_CHANGED, 'building', not_this='build/'), 'left out folder')
        call queue_remove(queue, TREE)
        call without%push('**/.git')
        call watch('tree', TREE, without)
        call folder_create('tree/a/.git/x', st, top, parents=.true.)
        call file_write_all('tree/a/.git/x/y', 'x', st, top)
        call time_sleep(SECOND / 5)
        call file_write_all('tree/a/.gitignore', 'x', st, top)
        call test_assert(suite, comes(EVENT_CHANGED, 'a/.gitignore', not_this='a/.git/'), 'left out at any depth')
    end subroutine test_without

    subroutine test_many()
        !! More than the systems remember.
        integer, parameter :: MANY = 20000
        type(event_t) :: event
        logical :: seen(MANY), again
        character(len=20) :: name
        integer :: k, ios
        call folder_create('tree/many', st, top)
        do k = 1, MANY
            write (name, '(a,i0)') 'tree/many/', k
            call file_write_all(trim(name), '', st, top)
        end do
        seen = .false.
        again = .false.
        do while (.not. again .and. .not. all(seen))
            call queue_wait(queue, event, st, 10 * SECOND)
            if (.not. st%ok() .or. event%kind == EVENT_NONE) exit
            again = event%kind == EVENT_RESCAN
            if (event%kind /= EVENT_CHANGED .or. index(event%text, 'many/') /= 1) cycle
            read (event%text(6:), *, iostat=ios) k
            if (ios == 0) seen(k) = .true.
        end do
        call test_assert(suite, again .or. all(seen), 'no change is lost in silence', message(st))
        call file_write_all('tree/after', 'x', st, top)
        call test_assert(suite, comes(EVENT_CHANGED, 'after'), 'it goes on')
    end subroutine test_many

    subroutine test_together()
        !! Two folders in one queue.
        type(event_t) :: event
        logical :: here, there
        call watch('outside', OTHER)
        call file_write_all('tree/one', 'x', st, top)
        call file_write_all('outside/two', 'x', st, top)
        here = .false.
        there = .false.
        do while (.not. (here .and. there))
            call queue_wait(queue, event, st, 10 * SECOND)
            if (.not. st%ok() .or. event%kind == EVENT_NONE) exit
            if (event%kind /= EVENT_CHANGED) cycle
            if (event%text == 'one') here = event%tag == TREE
            if (event%text == 'two') there = event%tag == OTHER
        end do
        call test_assert(suite, here .and. there, 'two folders', message(st))
    end subroutine test_together

    subroutine test_silent()
        !! A change that does not count, in one of several folders, does not
        !! hold the caller beyond the limit.
        type(event_t) :: event
        integer, parameter :: SILENT = 8
        integer(int64) :: start
        call folder_create('silent/in', st, top, parents=.true.)
        call time_sleep(SECOND / 5)
        call watch('silent', SILENT, below=.false.)
        call file_write_all('silent/in/x', 'x', st, top)
        start = time_steady()
        do while (time_steady() - start < SECOND)
            call queue_wait(queue, event, st, SECOND / 2)
            if (event%kind /= EVENT_NONE .and. event%tag == SILENT) exit
        end do
        call test_assert(suite, st%ok() .and. event%kind == EVENT_NONE, 'silent change', message(st))
        call queue_remove(queue, SILENT)
    end subroutine test_silent

    subroutine test_attributes()
        !! TREE does not ask for them, ATTRIBUTES does.
        integer, parameter :: ATTRIBUTES = 9
        type(event_t) :: event
        type(file_info_t) :: info
        call file_write_all('silent/in/file', 'x', st, top)
        call time_sleep(SECOND / 2)
        call watch('silent', ATTRIBUTES, attributes=.true.)
        call file_info('silent/in/file', info, st, top)
        call file_set_permissions('silent/in/file', int(o'444'), st, top)
        call test_assert(suite, comes(EVENT_CHANGED, 'in/file', entry=KIND_FILE), 'other permissions')
        call file_set_permissions('silent/in/file', info%permissions, st, top)
        call time_sleep(SECOND / 5)
        call nothing_more()
        call file_set_modified('silent/in/file', info%modified - 100 * SECOND, st, top)
        call test_assert(suite, comes(EVENT_CHANGED, 'in/file'), 'other time')
        if (.not. on_windows()) then
            call nothing_more()
            call file_set_modified('silent', info%modified - 100 * SECOND, st, top)
            call test_assert(suite, comes(EVENT_CHANGED, '', entry=KIND_FOLDER), 'other time of the folder itself')
        end if
        call queue_remove(queue, ATTRIBUTES)
        call watch('silent', ATTRIBUTES)
        call file_set_permissions('silent/in/file', int(o'600'), st, top)
        call queue_wait(queue, event, st, SECOND / 2)
#ifndef FORTSTD_MACOS
        ! macOS repeats that the file is new.
        call test_assert(suite, st%ok() .and. event%kind == EVENT_NONE, 'not without being asked')
#endif
        call queue_remove(queue, ATTRIBUTES)
    end subroutine test_attributes

    subroutine nothing_more()
        type(event_t) :: event
        do
            call queue_wait(queue, event, st, SECOND / 5)
            if (.not. st%ok() .or. event%kind == EVENT_NONE) exit
        end do
    end subroutine nothing_more

    logical function on_windows()
#ifdef FORTSTD_WINDOWS
        on_windows = .true.
#else
        on_windows = .false.
#endif
    end function on_windows

    subroutine test_flat()
        !! The same folder twice, once without what is below.
        type(event_t) :: event
        integer, parameter :: FLAT = 7
        integer :: seen
        call watch('tree', FLAT, below=.false.)
        call file_write_all('tree/a/deep', 'x', st, top)
        call file_write_all('tree/direct', 'x', st, top)
        seen = 0
        do while (seen < 3)
            call queue_wait(queue, event, st, 10 * SECOND)
            if (.not. st%ok() .or. event%kind == EVENT_NONE) exit
            if (event%tag == FLAT .and. event%text == 'a/deep') exit
            if (event%tag == FLAT .and. event%text == 'direct') seen = ior(seen, 1)
            if (event%tag == TREE .and. event%text == 'direct') seen = ior(seen, 2)
        end do
        call test_assert_equal_int(suite, 3, seen, 'only the folder itself')
        call queue_remove(queue, FLAT)
        call file_write_all('tree/a/still', 'x', st, top)
        call test_assert(suite, comes(EVENT_CHANGED, 'a/still'), 'the other one goes on')
    end subroutine test_flat

    subroutine test_end()
        type(event_t) :: event
        type(folder_t) :: closed
        call folder_remove_tree('outside', st, top)
        do
            call queue_wait(queue, event, st, 10 * SECOND)
            if (.not. st%ok() .or. event%kind == EVENT_NONE) exit
            if (event%kind == EVENT_CLOSED) exit
        end do
        call test_assert(suite, event%kind == EVENT_CLOSED .and. event%tag == OTHER, 'the watched folder is gone')
        call test_assert(suite, event%status%ok(), 'that is no error', message(event%status))
        call queue_folder(queue, closed, OTHER, st)
        call test_assert_equal_int(suite, STD_ERR_ARGUMENT, st%code, 'a closed folder')
    end subroutine test_end

end program test_watch
