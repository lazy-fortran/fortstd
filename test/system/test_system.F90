program test_system
    !! The system interface against the operating system itself: one set of
    !! tests for all systems. Values the interface reports are compared with
    !! what standard Fortran sees or with what was set before.
    use iso_c_binding, only: c_null_char, c_loc, c_int, c_int64_t
    use iso_fortran_env, only: int8, int64, real64
    use fortstd_authorities, only: system_authorities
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
        call test_occupied()
        call test_memory()
        call test_whole_files()
        call test_folders()
        call test_names()
        call test_same_names()
        call test_open_permissions()
        call test_links()
        call test_ownership()
        call test_copies()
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
        call test_process()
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

    subroutine test_process()
        type(status_t) :: st
        type(file_t) :: file
        type(file_info_t) :: info, named
        character(len=:), allocatable :: path, first, second
        if (.not. system_can(CAN_START_PROGRAMS)) return
        call process_identity(system_process_id(), first, st)
        call test_assert(suite, st%ok() .and. len(first) > 0, 'identity of this process', message(st))
        if (system_name() /= 'windows') then
            call process_identity(system_parent_id(), second, st)
            call test_assert(suite, st%ok() .and. len(second) > 0 .and. &
                system_parent_id() /= system_process_id(), 'identity of the parent', message(st))
        end if
        call process_identity(system_process_id(), second, st)
        call test_assert_equal_str(suite, first, second, 'an identity stays')
        call process_identity(huge(1) - 1, second, st)
        call test_assert_equal_int(suite, STD_ERR_NOT_FOUND, st%code, 'identity of a missing process')
        call system_processor(path, st)
        call test_assert(suite, st%code == STD_ERR_UNSUPPORTED .or. (st%ok() .and. len(path) > 10), &
            'processor', path)
        call test_assert(suite, st%ok() .eqv. system_name() /= 'windows', 'where the processor is known')
        call system_authorities(path, st)
        call test_assert(suite, st%ok() .eqv. system_name() == 'windows', 'where the system lists authorities', message(st))
        if (st%ok()) call test_assert(suite, len(path) > 256 .and. index(path, char(48) // char(130)) == 1, &
            'certificates of authorities')
        call program_open_own(file, st)
        call test_assert(suite, st%ok(), 'open the own program', message(st))
        call file_info(file, info, st)
        call program_own(path, st)
        call file_info(path, named, st)
        call test_assert(suite, info%id == named%id .and. info%size == named%size, 'it is the own program')
        call file_close(file, st)
        call test_assert(suite, .not. system_stop_requested(), 'nobody asked to stop')
    end subroutine test_process

    subroutine test_ownership()
        type(file_t) :: file
        type(file_info_t) :: info
        call file_open(file, 'private', OPEN_WRITE, st, MUST_CREATE, int(o'600'), top)
        call test_assert(suite, file_is_own(file) .and. file_is_own(file, alone=.true.), 'an open private file')
        call file_close(file, st)
        call folder_create('secret', st, top, int(o'700'))
        call test_assert(suite, st%ok() .and. file_is_own('secret', top, alone=.true.), 'a private folder', &
            message(st))
        call file_info('private', info, st, top)
        call test_assert(suite, info%owner == system_user_id(), 'number of the owner')
        if (system_can(CAN_SET_PERMISSIONS)) then
            call file_set_permissions('private', int(o'640'), st, top)
            call test_assert(suite, file_is_own('private', top) .and. &
                .not. file_is_own('private', top, alone=.true.), 'an own file that others may read')
            call test_assert(suite, system_user_id() == 0 .or. .not. file_is_own('/'), 'the folder of another')
        else
            call execute_command_line('icacls "' // plain_name() // '" /grant *S-1-1-0:R > NUL')
            call test_assert(suite, file_is_own('private.txt') .and. &
                .not. file_is_own('private.txt', alone=.true.), 'an own file that everybody may read')
            call file_remove('private.txt', st)
            call test_assert(suite, .not. file_is_own('C:\Windows'), 'the folder of another')
        end if
        call test_assert(suite, .not. file_is_own('no such file', top), 'a missing file')
    end subroutine test_ownership

    function plain_name() result(name)
        !! A private file whose name the shell of Windows takes.
        character(len=:), allocatable :: name
        type(file_t) :: file
        name = 'private.txt'
        call file_open(file, name, OPEN_WRITE, st, CREATE_OR_EMPTY, int(o'600'))
        call test_assert(suite, file_is_own(name, alone=.true.), 'a private file before')
        call file_close(file, st)
    end function plain_name

    subroutine test_occupied()
        !! Random bytes, since some disks compress, and then nothing but a size.
        integer(int64), parameter :: MIB = 1048576
        character(len=MIB) :: bytes
        type(file_t) :: file
        type(file_info_t) :: info
        call random_bytes(bytes, MIB, st)
        call file_open(file, 'random', OPEN_READ_WRITE, st, MUST_CREATE, at=top)
        call file_write_at(file, 0_int64, bytes, MIB, st)
        call file_sync(file, st)
        call file_info(file, info, st)
        if (system_name() == 'web') then
            call test_assert(suite, st%ok() .and. info%occupied >= 0, 'bytes on the disk')
        else
            call test_assert(suite, st%ok() .and. info%occupied >= MIB .and. info%occupied < MIB + MIB / 4, &
                'bytes on the disk')
        end if
        if (system_name() == 'linux') call test_forgotten(file, bytes)
        if (system_name() /= 'web') call test_freed_part(file, bytes)
        call file_resize(file, 0_int64, st)
        call file_resize(file, MIB, st)
        call file_sync(file, st)
        call file_info(file, info, st)
        if (system_name() == 'linux') call test_assert(suite, info%size == MIB .and. info%occupied < MIB / 4, &
            'a file without contents occupies little')
        call file_close(file, st)
        call file_remove('random', st, top)
    end subroutine test_occupied

    subroutine test_forgotten(file, bytes)
        !! Linux drops the file from memory. Then it is not at hand until it was
        !! read, unless the folder itself is one in memory.
        type(file_t), intent(in) :: file
        character(*), intent(in) :: bytes
        character(len=len(bytes)) :: now
        integer(int64) :: got
        logical :: was_at_hand, is_at_hand
#ifdef FORTSTD_LINUX
        interface
            integer(c_int) function forget(handle, offset, n, advice) bind(C, name='posix_fadvise')
                import :: c_int, c_int64_t
                integer(c_int), value :: handle, advice
                integer(c_int64_t), value :: offset, n
            end function forget
        end interface
        if (forget(int(file%handle, c_int), 0_c_int64_t, 0_c_int64_t, 4_c_int) /= 0) return
#endif
        call file_read_at_hand(file, 0_int64, now, len(now, int64), got, was_at_hand, st)
        call test_assert(suite, st%ok() .and. (.not. was_at_hand .or. now == bytes), 'a file that is not in memory', message(st))
        print '(a, l1)', 'a forgotten file was in memory: ', was_at_hand
        call file_read_at(file, 0_int64, now, len(now, int64), got, st)
        now = ' '
        call file_read_at_hand(file, 0_int64, now, len(now, int64), got, is_at_hand, st)
        call test_assert(suite, st%ok() .and. is_at_hand .and. now == bytes, 'at hand after it was read', message(st))
    end subroutine test_forgotten

    subroutine test_freed_part(file, bytes)
        !! The second quarter goes, and its neighbours and the size stay.
        type(file_t), intent(in) :: file
        character(*), intent(in) :: bytes
        character(len=len(bytes)) :: now
        type(file_info_t) :: info
        integer(int64) :: got
        integer :: q
        q = len(bytes) / 4
        call file_free_part(file, int(q, int64), int(q, int64), st)
        call test_assert(suite, st%ok(), 'free a part of a file')
        call file_read_at(file, 0_int64, now, len(now, int64), got, st)
        call test_assert(suite, st%ok() .and. got == len(bytes) .and. &
            now == bytes(:q) // repeat(achar(0), q) // bytes(2 * q + 1:), 'only the freed part is empty')
        call file_sync(file, st)
        call file_info(file, info, st)
        call test_assert(suite, info%size == len(bytes) .and. info%occupied < 7_int64 * q / 2, &
            'the freed part occupies nothing')
    end subroutine test_freed_part

    subroutine test_handles()
        type(file_t) :: file
        type(file_info_t) :: info, same
        character(len=10) :: buffer
        character(len=:), allocatable :: plain
        integer(int64) :: got
        logical :: is_at_hand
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
        buffer = '----------'
        call file_read_at_hand(file, 3_int64, buffer, 10_int64, got, is_at_hand, st)
        call test_assert(suite, st%ok() .and. is_at_hand .and. got == 7, 'what was just written is at hand', message(st))
        call test_assert_equal_str(suite, '3ab6789---', buffer, 'read at hand')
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

    subroutine test_memory()
        !! Files read and written without a copy, and mapped into memory.
        type(file_t) :: file
        type(file_map_t) :: map, empty
        type(folder_t) :: folder
        real(real64), target :: field(3000), back(3000)
        integer(int64) :: got
        integer(int8), allocatable :: bytes(:)
        integer :: k
        field = [(1.0_real64 / k, k = 1, size(field))]
        call file_open(file, 'field', OPEN_READ_WRITE, st, MUST_CREATE, at=top)
        call file_write_from(file, 3_int64, c_loc(field), 8 * size(field, kind=int64), st)
        call test_assert(suite, st%ok(), 'write a field', message(st))
        back = 0
        call file_read_into(file, 3_int64 + 80, c_loc(back(11)), 8 * size(field, kind=int64), got, st)
        call test_assert(suite, st%ok() .and. got == 8 * (size(field) - 10), 'read to the end', message(st))
        call test_assert(suite, all(back(11:) == field(11:)) .and. all(back(:10) == 0), 'part of a field')
        call file_map(file, map, st)
        call test_assert(suite, st%ok(), 'map a file', message(st))
        call file_close(file, st)
        bytes = [spread(0_int8, 1, 3), transfer(field, [0_int8])]
        call test_assert_equal_int(suite, size(bytes), size(map%bytes), 'size of a mapped file')
        call test_assert(suite, all(map%bytes == bytes), 'content of a mapped file, also after closing')
        call file_unmap(map, st)
        call test_assert(suite, st%ok() .and. .not. associated(map%bytes), 'unmap', message(st))
        call file_unmap(map, st)
        call test_assert(suite, st%ok(), 'unmap again', message(st))
        call file_open(file, 'nothing', OPEN_READ_WRITE, st, MUST_CREATE, at=top)
        call file_map(file, empty, st)
        call test_assert(suite, st%ok() .and. associated(empty%bytes) .and. size(empty%bytes) == 0, &
            'map an empty file', message(st))
        call file_unmap(empty, st)
        call test_assert(suite, st%ok(), 'unmap an empty file', message(st))
        call file_close(file, st)
        call file_remove('nothing', st, top)
        call file_remove('field', st, top)
        call test_assert(suite, st%ok(), 'remove a file that was mapped', message(st))
        call file_map(file, map, st)
        call test_assert(suite, .not. st%ok() .and. .not. associated(map%bytes), 'a closed file is not mapped')
        call folder_open(folder, base, st)
        file%handle = folder%handle
        call file_map(file, map, st)
        call test_assert(suite, .not. st%ok() .and. .not. associated(map%bytes), 'a folder is not mapped')
        call folder_close(folder, st)
    end subroutine test_memory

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
        logical :: shared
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
        call disk_sync('a', st, top)
        if (system_can(CAN_SYNC_DISK)) then
            call test_assert(suite, st%ok(), 'make a disk permanent', message(st))
        else
            call test_assert_equal_int(suite, STD_ERR_UNSUPPORTED, st%code, 'this system cannot do that')
        end if
        call disk_sync('no such folder', st, top)
        call test_assert_equal_int(suite, STD_ERR_NOT_FOUND, st%code, 'the disk of a missing folder')
        call folder_locks_shared('a', shared, st, top)
        call test_assert(suite, st%ok() .and. shared, 'locks of a local disk hold for all', message(st))
        call folder_locks_shared('no such folder', shared, st, top)
        call test_assert(suite, st%code == STD_ERR_NOT_FOUND .and. .not. shared, 'locks of a missing folder')
        call folder_create('from', st, top)
        call file_write_all('from/x', 'x', st, top)
        call folder_create('hollow', st, top)
        call name_rename('from', 'hollow', st, top, top, replace=.false.)
        call test_assert_equal_int(suite, STD_ERR_EXISTS, st%code, 'a folder replaces no empty one')
        call name_rename('from', 'a', st, top, top, replace=.false.)
        call test_assert_equal_int(suite, STD_ERR_EXISTS, st%code, 'a folder replaces no other')
        call folder_remove('hollow', st, top)
        call name_rename('from', 'hollow', st, top, top, replace=.false.)
        call test_assert(suite, st%ok() .and. file_exists('hollow/x', top), 'rename a folder', message(st))
        call folder_remove_tree('hollow', st, top)
        call folder_free_space('a', bytes, st, top, total)
        call test_assert(suite, st%ok() .and. bytes > 2_int64**20 .and. total > bytes, 'free space', message(st))
        if (system_can(CAN_SET_PERMISSIONS)) call file_set_permissions('a/b', int(o'500'), st, top)
        call folder_remove_tree('a', st, top)
        call test_assert(suite, st%ok() .and. .not. folder_exists('a', top), 'remove a tree', message(st))
        call folder_remove_tree('a', st, top)
        call test_assert(suite, st%ok(), 'remove a tree that is not there', message(st))
    end subroutine test_folders

    subroutine test_same_names()
        !! The disk itself is asked: a second name is the first file, if it
        !! cannot be created beside it.
        character(*), parameter :: COMPOSED = 'caf' // achar(195) // achar(169), &
            APART = 'cafe' // achar(204) // achar(129)
        character(len=:), allocatable :: key, other
        call folder_create('keys', st, top)
        call compare('File', 'file')
        call compare(COMPOSED, APART)
        call compare('CAF' // achar(195) // achar(137), APART)
        call compare('one', 'two')
        if (system_name() == 'windows') then
            call refused('nul.txt')
            call refused('LPT1')
            call refused('ends.')
            call refused('a|b')
            call name_key('lpt', key, st)
            call test_assert(suite, st%ok(), 'no device', message(st))
        end if
        if (system_name() == 'macos') call refused('no' // achar(255) // 'text')
        call refused('')
        call name_key('stays', key, st)
        call name_key('stays', other, st)
        call test_assert_equal_str(suite, key, other, 'a key stays')
    end subroutine test_same_names

    subroutine compare(a, b)
        character(*), intent(in) :: a, b
        character(len=:), allocatable :: first, second
        type(status_t) :: one, two, made
        type(file_t) :: file
        logical :: same
        call file_write_all('keys/' // a, 'x', st, top)
        call test_assert(suite, st%ok(), 'the first name', message(st))
        call file_open(file, 'keys/' // b, OPEN_WRITE, made, MUST_CREATE, at=top)
        same = made%code == STD_ERR_EXISTS
        call test_assert(suite, same .or. made%ok(), 'the second name', message(made))
        call file_close(file, st)
        call folder_remove_tree('keys/' // a, st, top)
        call folder_remove_tree('keys/' // b, st, top)
        call name_key(a, first, one)
        call name_key(b, second, two)
        call test_assert(suite, one%ok() .and. two%ok(), 'keys of names', message(one))
        call test_assert(suite, (first == second .and. len(first) == len(second)) .eqv. same, &
            'equal keys mean one file: ' // a // ' and ' // b)
    end subroutine compare

    subroutine refused(name)
        character(*), intent(in) :: name
        character(len=:), allocatable :: key
        call name_key(name, key, st)
        call test_assert(suite, .not. st%ok(), 'no file can have the name ' // name)
    end subroutine refused

    subroutine test_open_permissions()
        !! The open file is changed, also when its name leads elsewhere now.
        type(file_t) :: file
        type(file_info_t) :: info
        call file_write_all('bait', 'b', st, top)
        call file_open(file, 'held', OPEN_WRITE, st, MUST_CREATE, int(o'600'), top)
        if (system_name() /= 'windows') then
            call name_rename('held', 'moved', st, top, top)
            call name_rename('bait', 'held', st, top, top)
        end if
        call file_set_permissions(file, int(o'444'), st)
        call test_assert(suite, st%ok(), 'permissions of an open file', message(st))
        call file_info(file, info, st)
        call test_assert_equal_int(suite, 0, iand(info%permissions, int(o'222')), 'nobody may write it now')
        if (system_name() /= 'windows') then
            call file_info('held', info, st, top)
            call test_assert(suite, iand(info%permissions, int(o'200')) /= 0, 'another file with its name is unchanged')
        end if
        call file_set_permissions(file, int(o'600'), st)
        call file_info(file, info, st)
        call test_assert(suite, iand(info%permissions, int(o'200')) /= 0, 'the owner may write it again')
        call file_close(file, st)
        call file_remove('held', st, top)
        if (system_name() /= 'windows') call file_remove('moved', st, top)
        if (system_name() == 'windows') call file_remove('bait', st, top)
    end subroutine test_open_permissions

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
        call test_itself()
        call folder_create('kept', st, top)
        call file_write_all('kept/file', 'x', st, top)
        call folder_create('tree', st, top)
        call link_create('../kept', 'tree/out', st, top)
        call folder_remove_tree('tree', st, top)
        call test_assert(suite, st%ok() .and. .not. folder_exists('tree', top) .and. file_exists('kept/file', top), &
            'removing a tree does not follow links', message(st))
    end subroutine test_links

    subroutine test_itself()
        !! Opening a name itself and not what a link leads to.
        type(file_t) :: file
        type(folder_t) :: folder
        type(file_info_t) :: info
        call file_open(file, 'link', OPEN_READ, st, at=top, follow=.false.)
        call test_assert_equal_int(suite, STD_ERR_ARGUMENT, st%code, 'a link is not opened')
        call file_open(file, 'link', OPEN_WRITE, st, CREATE_OR_EMPTY, at=top, follow=.false.)
        call file_info('three', info, st, top)
        call test_assert(suite, info%size > 0, 'a link does not empty its target')
        call file_open(file, 'three', OPEN_READ, st, at=top, follow=.false.)
        call test_assert(suite, st%ok(), 'open a file itself', message(st))
        call file_close(file, st)
        call file_open(file, 'itself', OPEN_WRITE, st, CREATE_IF_MISSING, int(o'600'), top, follow=.false.)
        call test_assert(suite, st%ok() .and. file_exists('itself', top), 'create a file itself', message(st))
        call file_write_at(file, 0_int64, 'x', 1_int64, st)
        call file_close(file, st)
        call file_open(file, 'itself', OPEN_WRITE, st, CREATE_OR_EMPTY, at=top, follow=.false.)
        call file_info(file, info, st)
        call test_assert(suite, info%size == 0, 'empty a file itself', message(st))
        call file_close(file, st)
        call link_create('nowhere', 'dangling', st, top)
        call file_open(file, 'dangling', OPEN_WRITE, st, CREATE_IF_MISSING, at=top, follow=.false.)
        call test_assert(suite, .not. st%ok() .and. .not. file_exists('nowhere', top), &
            'nothing is created behind a link')
        call link_create('other', 'folder link', st, top)
        call folder_open(folder, 'folder link', st, top, follow=.false.)
        call test_assert_equal_int(suite, STD_ERR_ARGUMENT, st%code, 'a link to a folder is not opened')
        call folder_open(folder, 'folder link', st, top)
        call test_assert(suite, st%ok(), 'but followed otherwise', message(st))
        call folder_close(folder, st)
        call folder_open(folder, 'other', st, top, follow=.false.)
        call test_assert(suite, st%ok(), 'open a folder itself', message(st))
        call folder_close(folder, st)
    end subroutine test_itself

    subroutine test_copies()
        !! Changing one of two files that share their blocks must not change the
        !! other, whether the file system shares them or not.
        type(file_info_t) :: info
        type(file_t) :: file
        character(len=:), allocatable :: text
        logical :: shared
        call file_write_all('blocks', repeat('0123456789', 100000), st, top)
        call file_copy('blocks', 'twin', st, top, top, permissions=int(o'600'), permanent=.true., &
            share=.true., shared=shared)
        call test_assert(suite, st%ok(), 'copy with common blocks', message(st))
        call file_open(file, 'blocks', OPEN_WRITE, st, at=top)
        call file_write_at(file, 0_int64, 'changed', 7_int64, st)
        call file_close(file, st)
        call file_read_all('twin', text, st, top)
        call test_assert(suite, text == repeat('0123456789', 100000), 'the copy stays as it was')
        call file_info('twin', info, st, top)
        if (system_can(CAN_SET_PERMISSIONS)) &
            call test_assert_equal_int(suite, int(o'600'), info%permissions, 'permissions asked for')
        call file_copy('blocks', 'twin', st, top, top, shared=shared)
        call test_assert(suite, st%ok() .and. .not. shared, 'an ordinary copy', message(st))
    end subroutine test_copies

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
#ifdef FORTSTD_FORTOS
        call test_assert(suite, passed >= 40000000_int64 .and. modulo(passed, 10000000_int64) == 0, &
            'sleep expires on a FortOS clock tick after the requested interval')
#endif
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
