program test_system
    !! The system interface against the operating system itself: one set of
    !! tests for all systems. Values the interface reports are compared with
    !! what standard Fortran sees or with what was set before.
    use iso_c_binding, only: c_null_char
    use iso_fortran_env, only: int64
    use fortstd_status
    use fortstd_string, only: string_list_t
    use fortstd_system
    use fortstd_test, only: test_suite_t, test_suite_init, test_suite_summary, test_suite_exit, &
        test_assert, test_assert_equal_str, test_assert_equal_int
    implicit none

    integer(int64), parameter :: SECOND = 1000000000_int64
    type(test_suite_t) :: suite
    type(status_t) :: st
    type(folder_t) :: top
    character(len=:), allocatable :: base

    call test_suite_init(suite, 'fortstd_system')
    if (system_can(CAN_USE_FILES)) then
        ! blank and letters outside ASCII, because the system sees them
        call folder_create_temporary('fortstd ' // char(195) // char(164) // ' ', base, st)
        call test_assert(suite, st%ok(), 'temporary folder', message(st))
        call folder_open(top, base, st)
        call test_assert(suite, st%ok(), 'open a folder', message(st))
        call test_handles()
        call test_whole_files()
        call test_folders()
        call test_names()
        call test_links()
        call test_locks()
        call test_errors()
        call test_programs()
        call folder_close(top, st)
        call folder_remove_tree(base, st)
        call test_assert(suite, st%ok() .and. .not. folder_exists(base), 'remove the tree', message(st))
    end if
    call test_clock()
    call test_random()
    call test_assert(suite, .not. system_is_terminal(7), 'an unused stream is no terminal')
    call test_assert(suite, system_cores() >= 1, 'number of cores')
    call test_assert(suite, modulo(system_page_size(), 4096_int64) == 0, 'page size')
    if (system_can(CAN_USE_FILES)) call test_assert(suite, system_memory() > 2_int64**28, 'main memory')
    call test_own()
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    function message(status) result(text)
        type(status_t), intent(in) :: status
        character(len=:), allocatable :: text
        text = ''
        if (allocated(status%message)) text = status%message
    end function message

    subroutine test_own()
        !! What belongs to this program.
        type(status_t) :: st
        character(len=:), allocatable :: path
        character(len=20) :: value
        integer :: n, found
        if (.not. system_can(CAN_USE_FILES)) return
        call test_assert(suite, system_memory_free() > 2_int64**20 .and. &
            system_memory_free() <= system_memory(), 'free memory')
        if (system_can(CAN_START_PROGRAMS)) then
            call program_own(path, st)
            call test_assert(suite, st%ok() .and. file_is_program(path), 'own program', message(st))
            call test_assert(suite, index(path, 'test_system') > 0, 'its name', path)
        end if
        call system_set_variable('FORTSTD_TEST', 'a b=c', st)
        call get_environment_variable('FORTSTD_TEST', value, n, found)
        call test_assert(suite, st%ok() .and. found == 0 .and. value(1:n) == 'a b=c', 'set variable', message(st))
        call system_set_variable('FORTSTD_TEST', 'other', st)
        call get_environment_variable('FORTSTD_TEST', value, n, found)
        call test_assert(suite, st%ok() .and. value(1:n) == 'other', 'replaced variable', message(st))
        call system_set_variable('FORTSTD_TEST', status=st)
        call get_environment_variable('FORTSTD_TEST', value, n, found)
        call test_assert(suite, st%ok() .and. found == 1, 'removed variable', message(st))
        call system_set_variable('A=B', 'c', st)
        call test_assert_equal_int(suite, STD_ERR_ARGUMENT, st%code, 'no variable name')
    end subroutine test_own

    subroutine test_handles()
        type(file_t) :: file
        type(file_info_t) :: info, same
        character(len=10) :: buffer
        character(len=:), allocatable :: plain
        integer(int64) :: got
        integer :: unit, ios
        call file_open(file, 'data', OPEN_READ_WRITE, st, MUST_CREATE, int(o'640'), top)
        call test_assert(suite, st%ok(), 'create a file', message(st))
        call file_write_at(file, 0_int64, '0123456789', 10_int64, st)
        call test_assert(suite, st%ok(), 'write', message(st))
        call file_write_at(file, 4_int64, 'ab', 2_int64, st)
        call file_sync(file, st)
        call test_assert(suite, st%ok(), 'make a file permanent', message(st))
        buffer = '----------'
        call file_read_at(file, 3_int64, buffer, 10_int64, got, st)
        call test_assert(suite, st%ok() .and. got == 7, 'read to the end of the file', message(st))
        call test_assert_equal_str(suite, '3ab6789---', buffer, 'read from the middle')
        call file_resize(file, 5_int64, st)
        call test_assert(suite, st%ok(), 'cut a file', message(st))
        call file_info(file, info, st)
        call test_assert(suite, st%ok() .and. info%size == 5 .and. info%kind == KIND_FILE .and. info%links == 1, &
            'state of an open file', message(st))
        call file_info('data', same, st, top)
        call test_assert(suite, same%id == info%id .and. same%device == info%device .and. info%id /= 0, &
            'a name and an open file are the same file')
        call test_assert(suite, abs(time_now() - info%modified) < 60 * SECOND, 'time of the last change')
        if (system_can(CAN_SET_PERMISSIONS)) call test_assert_equal_int(suite, int(o'640'), &
            info%permissions, 'permissions of a new file')
        call file_close(file, st)
        call test_assert(suite, st%ok() .and. file%handle == no_handle(), 'close a file', message(st))
        ! gfortran opens only names in the code page of the system on Windows
        call folder_create_temporary('fortstd-', plain, st)
        call name_rename('data', plain // '/data', st, top)
        call test_assert(suite, st%ok(), 'rename to a whole name', message(st))
        open (newunit=unit, file=plain // '/data', access='stream', form='unformatted', status='old', iostat=ios)
        if (ios == 0) then
            read (unit, iostat=ios) buffer(1:5)
            close (unit)
        end if
        call test_assert(suite, ios == 0 .and. buffer(1:5) == '0123a', 'Fortran reads the same bytes')
        call name_rename(plain // '/data', 'data', st, to_at=top)
        call folder_remove(plain, st)
        call test_assert(suite, st%ok(), 'remove an empty folder', message(st))
        call file_open(file, 'data', OPEN_READ, st, MUST_CREATE, at=top)
        call test_assert_equal_int(suite, STD_ERR_EXISTS, st%code, 'create a file that is there')
        call file_open(file, 'data', OPEN_WRITE, st, CREATE_OR_EMPTY, at=top)
        call file_close(file, st)
        call file_info('data', info, st, top)
        call test_assert(suite, info%size == 0, 'empty an existing file')
    end subroutine test_handles

    integer(int64) function no_handle()
        type(file_t) :: fresh
        no_handle = fresh%handle
    end function no_handle

    subroutine test_whole_files()
        character(len=:), allocatable :: big, text
        type(file_info_t) :: info
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        integer(int64), parameter :: T = 1234567890_int64 * SECOND + 123456700_int64
        integer :: k
        allocate (character(len=3000001) :: big)
        do k = 1, len(big)
            big(k:k) = achar(modulo(k * 7, 251))
        end do
        call file_write_all('whole ', big, st, top, permanent=.true.)
        call test_assert(suite, st%ok(), 'write a whole file', message(st))
        call file_read_all('whole ', text, st, top)
        call test_assert(suite, st%ok() .and. len(text) == len(big), 'length of a whole file', message(st))
        if (len(text) == len(big)) call test_assert(suite, text == big, 'content of a whole file')
        call file_set_permissions('whole ', int(o'444'), st, top)
        call file_copy('whole ', 'copy', st, top, top)
        call test_assert(suite, st%ok(), 'copy a file', message(st))
        call file_info('copy', info, st, top)
        call test_assert(suite, info%size == len(big) .and. iand(info%permissions, int(o'222')) == 0, &
            'a copy keeps size and permissions')
        call file_write_all('whole ', 'new', st, top)
        call file_info('whole ', info, st, top)
        call test_assert(suite, info%size == 3 .and. iand(info%permissions, int(o'222')) == 0, &
            'a replaced file keeps its permissions')
        call file_write_all('empty', '', st, top)
        call file_read_all('empty', text, st, top)
        call test_assert(suite, st%ok() .and. len(text) == 0, 'an empty file', message(st))
        call file_set_modified('empty', T, st, top)
        call file_info('empty', info, st, top)
        ! a browser keeps milliseconds
        call test_assert(suite, abs(info%modified - T) < merge(1000000_int64, 1_int64, system_name() == 'web'), &
            'set the time of the last change', message(st))
        call folder_list('.', names, kinds, st, top)
        call test_assert_equal_int(suite, 4, names%n, 'no temporary file is left')
    end subroutine test_whole_files

    subroutine test_folders()
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        type(folder_t) :: inner
        integer(int64) :: bytes, total
        integer :: k, files, folders
        character(len=12) :: name
        call folder_create('a/b//c/', st, top, parents=.true.)
        call test_assert(suite, st%ok() .and. folder_exists('a/b/c', top), 'create folders with parents', message(st))
        call folder_create('a/b/c', st, top, parents=.true.)
        call test_assert(suite, st%ok(), 'folders that are there', message(st))
        call folder_create('a/b', st, top)
        call test_assert_equal_int(suite, STD_ERR_EXISTS, st%code, 'create a folder that is there')
        call folder_create('empty/x', st, top, parents=.true.)
        call test_assert(suite, .not. st%ok(), 'a folder below a file')
        call folder_open(inner, 'a/b', st, top)
        do k = 1, 300
            write (name, '(a,i0)') 'entry', k
            call file_write_all(trim(name), 'x', st, inner)
        end do
        call folder_close(inner, st)
        call test_assert(suite, folder_exists(base // '/a/b'), 'folder by its whole name')
        call folder_list('a/b', names, kinds, st, top)
        files = 0
        folders = 0
        do k = 1, names%n
            if (kinds(k) == KIND_FILE .and. index(names%items(k)%s, 'entry') == 1) files = files + 1
            if (kinds(k) == KIND_FOLDER .and. names%items(k)%s == 'c') folders = folders + 1
        end do
        call test_assert(suite, st%ok() .and. names%n == 301 .and. files == 300 .and. folders == 1, &
            'list a folder', message(st))
        call folder_remove('a/b', st, top)
        call test_assert(suite, .not. st%ok(), 'a full folder stays')
        call folder_sync('a', st, top)
        call test_assert(suite, st%ok(), 'make a folder permanent', message(st))
        call folder_free_space('a', bytes, st, top, total)
        call test_assert(suite, st%ok() .and. bytes > 2_int64**20 .and. total > bytes, 'free space', message(st))
        if (system_can(CAN_SET_PERMISSIONS)) call file_set_permissions('a/b', int(o'500'), st, top)
        call folder_remove_tree('a', st, top)
        call test_assert(suite, st%ok() .and. .not. folder_exists('a', top), 'remove a tree', message(st))
        call folder_remove_tree('a', st, top)
        call test_assert(suite, st%ok(), 'remove a tree that is not there', message(st))
    end subroutine test_folders

    subroutine test_names()
        character(len=:), allocatable :: text, whole
        type(folder_t) :: other
        type(status_t) :: inner
        call folder_create('other', st, top)
        call folder_open(other, 'other', st, top)
        call file_write_all('one', '1', st, top)
        call file_write_all('two', '2', st, other)
        call name_rename('one', 'two', st, top, other, replace=.false.)
        call test_assert_equal_int(suite, STD_ERR_EXISTS, st%code, 'rename without replacing')
        call file_read_all('other/two', text, st, top)
        call test_assert_equal_str(suite, '2', text, 'the file that was there stays')
        call name_rename('one', 'two', st, top, other)
        call test_assert(suite, st%ok() .and. .not. file_exists('one', top), 'rename', message(st))
        call file_read_all('two', text, st, other)
        call test_assert_equal_str(suite, '1', text, 'rename replaces')
        call name_rename('two', 'three', st, other, top, replace=.false.)
        call test_assert(suite, st%ok() .and. file_exists('three', top) .and. .not. file_exists('two', other), &
            'rename into another folder', message(st))
        call folder_close(other, st)
        call name_resolve(base // '/other/../three', text, st)
        call name_resolve(base, whole, inner)
        call test_assert(suite, st%ok() .and. inner%ok() .and. len(text) == len(whole) + 6, 'resolve a name', &
            message(st))
        call test_assert(suite, index(text, whole) == 1 .and. index(text, 'three') == len(whole) + 2, &
            'a resolved name', text)
        call name_resolve(base // '/nothing', text, st)
        call test_assert_equal_int(suite, STD_ERR_NOT_FOUND, st%code, 'resolve a missing name')
    end subroutine test_names

    subroutine test_programs()
        character(len=:), allocatable :: path, text
        type(file_info_t) :: info
        integer(int64) :: device
        call test_assert(suite, .not. file_is_program(base), 'a folder is no program')
        if (system_name() == 'linux') then
            call execute_command_line("stat -c %d '" // base // "' > '" // base // "/device'")
            call file_read_all('device', text, st, top)
            read (text, *) device
            call file_info(base, info, st)
            call test_assert(suite, info%device == device, 'device number as in C programs', text)
        end if
        if (system_name() == 'windows') then
            call file_write_all('hidden.txt', '', st)
            call execute_command_line('attrib +h hidden.txt')
            call file_info('hidden.txt', info, st)
            call test_assert(suite, info%hidden, 'a hidden file', message(st))
            call execute_command_line('attrib -h hidden.txt')
            call file_info('hidden.txt', info, st)
            call test_assert(suite, st%ok() .and. .not. info%hidden, 'no longer hidden', message(st))
            call file_remove('hidden.txt', st)
        end if
        call file_write_all('script', '#!/bin/sh', st, top, permissions=int(o'644'))
        call test_assert(suite, .not. file_is_program('script', top), 'a text is no program')
        if (system_can(CAN_SET_PERMISSIONS)) then
            call file_set_permissions('script', int(o'755'), st, top)
            call test_assert(suite, file_is_program('script', top), 'a file that may be started')
            call program_find(base // '/script', path, st)
            call test_assert_equal_str(suite, base // '/script', path, 'a program given with its folder')
        end if
        if (system_name() /= 'web') then
            call program_find(trim(merge('cmd', 'sh ', system_name() == 'windows')), path, st)
            call test_assert(suite, st%ok() .and. file_is_program(path) .and. &
                scan(path, '/\') > 0, 'a program in PATH', path)
        end if
        call program_find('no such program', path, st)
        call test_assert_equal_int(suite, STD_ERR_NOT_FOUND, st%code, 'a missing program')
    end subroutine test_programs

    subroutine test_links()
        type(file_info_t) :: info
        character(len=:), allocatable :: text
        call link_create('three', 'link', st, top)
        if (.not. st%ok() .and. .not. system_can(CAN_LINK)) return
        call test_assert(suite, st%ok(), 'create a link', message(st))
        call link_read('link', text, st, top)
        call test_assert_equal_str(suite, 'three', text, 'read a link')
        call file_info('link', info, st, top, follow=.false.)
        call test_assert(suite, info%kind == KIND_LINK, 'a link itself')
        call file_info('link', info, st, top)
        call test_assert(suite, info%kind == KIND_FILE, 'a link followed')
        call file_write_all('link', 'through', st, top)
        call file_read_all('three', text, st, top)
        call test_assert_equal_str(suite, 'through', text, 'write through a link')
        call folder_create('kept', st, top)
        call file_write_all('kept/file', 'x', st, top)
        call folder_create('tree', st, top)
        call link_create('../kept', 'tree/out', st, top)
        call folder_remove_tree('tree', st, top)
        call test_assert(suite, st%ok() .and. .not. folder_exists('tree', top) .and. file_exists('kept/file', top), &
            'removing a tree does not follow links', message(st))
    end subroutine test_links

    subroutine test_locks()
        type(file_t) :: first, second
        call file_open(first, 'lock', OPEN_READ_WRITE, st, CREATE_IF_MISSING, at=top)
        call file_open(second, 'lock', OPEN_READ_WRITE, st, CREATE_IF_MISSING, at=top)
        call file_lock(first, st, shared=.true.)
        call test_assert(suite, st%ok(), 'shared lock', message(st))
        call file_lock(second, st, shared=.true., wait=.false.)
        call test_assert(suite, st%ok(), 'second shared lock', message(st))
        call file_unlock(second, st)
        call file_lock(second, st, wait=.false.)
        ! a page is alone with its files, so every lock succeeds there
        if (system_name() /= 'web') &
            call test_assert_equal_int(suite, STD_ERR_BUSY, st%code, 'lock against a shared lock')
        call file_unlock(first, st)
        call file_lock(second, st, wait=.false.)
        call test_assert(suite, st%ok(), 'lock after the other ended', message(st))
        call file_close(second, st)
        call file_lock(first, st, wait=.false.)
        call test_assert(suite, st%ok(), 'closing ends a lock', message(st))
        call file_close(first, st)
    end subroutine test_locks

    subroutine test_errors()
        type(file_t) :: file
        type(folder_t) :: folder
        character(len=:), allocatable :: text
        call file_read_all('missing', text, st, top)
        call test_assert(suite, st%code == STD_ERR_NOT_FOUND .and. st%system_error == merge(44, 2, system_name() == 'web') .and. &
            index(message(st), 'missing') > 0, 'a missing file', message(st))
        call folder_open(folder, 'three', st, top)
        call test_assert_equal_int(suite, STD_ERR_NOT_FOUND, st%code, 'a file is no folder')
        call folder_open(folder, '', st, top)
        call test_assert_equal_int(suite, STD_ERR_NOT_FOUND, st%code, 'empty name')
        call file_open(file, 'three' // c_null_char // 'x', OPEN_READ, st, at=top)
        call test_assert_equal_int(suite, STD_ERR_ARGUMENT, st%code, 'NUL in a name')
        call file_read_all('other', text, st, top)
        call test_assert(suite, .not. st%ok(), 'read a folder as a file')
        call file_remove('missing', st, top)
        call test_assert_equal_int(suite, STD_ERR_NOT_FOUND, st%code, 'remove a missing file')
    end subroutine test_errors

    subroutine test_clock()
        integer :: v(8), minutes
        integer(int64) :: now, before, passed
        call date_and_time(values=v)
        now = time_now() / SECOND
        ! minute of the day in UTC on both clocks
        minutes = modulo(v(5) * 60 + v(6) - v(4), 1440)
        call test_assert(suite, modulo(int(now / 60) - minutes, 1440) <= 1, 'clock against date_and_time')
        call test_assert(suite, now / 31556952 + 1970 == v(1) .or. v(2) == 1 .or. v(2) == 12, 'year of the clock')
        before = time_steady()
        call time_sleep(30000000_int64)
        passed = time_steady() - before
        call test_assert(suite, passed >= 29000000_int64 .and. passed < 10 * SECOND, 'sleep')
    end subroutine test_clock

    subroutine test_random()
        character(len=1000) :: a, b
        integer :: k, seen(0:255)
        call random_bytes(a, 1000_int64, st)
        if (st%code == STD_ERR_UNSUPPORTED) return
        call random_bytes(b, 1000_int64, st)
        seen = 0
        do k = 1, 1000
            seen(iachar(a(k:k))) = 1
        end do
        ! 1000 draws hit 250.9 of 256 values on average, with a deviation of 2.2
        call test_assert(suite, st%ok() .and. a /= b .and. sum(seen) > 225, 'random bytes', message(st))
    end subroutine test_random

end program test_system
