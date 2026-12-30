module fortstd_host_windows
#ifdef FORTSTD_WINDOWS
    !! Files, folders, clock and random bytes on Windows through kernel32. Each
    !! function returns 0 or the error number of the system. Windows cannot open
    !! a name relative to a folder, so the path of the folder is put in front.
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_status
    use fortstd_string, only: string_list_t
    use fortstd_system_types
    implicit none
    private

    public :: host_open, host_close, host_read, host_read_at_hand, host_write, host_map, host_unmap, host_sync, host_resize, &
        host_free_part, host_lock, &
        host_unlock, host_info, host_handle_info, host_set_permissions, host_set_modified, &
        host_open_folder, host_create_folder, host_list, host_remove, host_rename, &
        host_link, host_read_link, host_free_space, host_time, host_sleep, host_random, &
        host_process_id, host_cores, host_page_size, host_memory, host_can, &
        host_memory_free, host_own_program, host_variable, host_error_code, &
        host_error_text, host_temporary_folder, host_resolve, host_user_id, host_is_terminal, &
        host_is_program, host_parent_id, host_process_identity, host_processor, host_catch_stop, &
        host_ask_stop, host_stop_requested, host_share, host_is_own, host_handle_is_own, host_open_own, wide, narrow, &
        host_set_handle_permissions, host_sync_disk, host_locks_shared, host_name_key

    integer, parameter :: DW = c_int32_t, WC = c_int16_t, HND = c_intptr_t
    integer(HND), parameter :: INVALID = -1
    integer(DW), parameter :: GENERIC_READ = -2147483647_DW - 1_DW, GENERIC_WRITE = int(z'40000000', DW)
    integer(DW), parameter :: WRITE_ATTRIBUTES = 256, READ_ATTRIBUTES = 128, &
        READ_SECURITY = int(z'20000', DW)
    integer(DW), parameter :: SHARE_ALL = 7
    integer(DW), parameter :: BACKUP_SEMANTICS = int(z'2000000', DW), &
        OPEN_REPARSE_POINT = int(z'200000', DW)
    integer(DW), parameter :: ATTR_READONLY = 1, ATTR_HIDDEN = 2, ATTR_SYSTEM = 4, &
        ATTR_FOLDER = 16, ATTR_NORMAL = 128, ATTR_REPARSE = 1024
    integer(DW), parameter :: LOCAL_CONNECTION = -2147483613_DW     ! IO_REPARSE_TAG_AF_UNIX
    integer(DW), parameter :: TAG_SYMLINK = -1610612724_DW, TAG_MOUNT = -1610612733_DW
    integer(DW), parameter :: MOVE_REPLACE = 1, MOVE_WRITE_THROUGH = 8
    integer(DW), parameter :: ERR_FILE_NOT_FOUND = 2, ERR_PATH_NOT_FOUND = 3, ERR_ACCESS_DENIED = 5, &
        ERR_INVALID_HANDLE = 6, ERR_NO_MORE_FILES = 18, ERR_SHARING = 32, ERR_LOCK = 33, ERR_EOF = 38, &
        ERR_NOT_SUPPORTED = 50, ERR_EXISTS = 80, ERR_INVALID_PARAMETER = 87, ERR_INVALID_NAME = 123, &
        ERR_ALREADY_EXISTS = 183, ERR_DIRECTORY = 267, ERR_NO_PRIVILEGE = 1314
    integer(int64), parameter :: LARGEST_TRANSFER = 1073741824_int64
    integer(int64), parameter :: EPOCH_1601 = 116444736000000000_int64  ! 100 ns to 1970

    type, bind(C) :: overlapped_t
        integer(c_intptr_t) :: internal = 0, internal_high = 0
        integer(DW) :: offset = 0, offset_high = 0
        integer(HND) :: event = 0
    end type overlapped_t

    type, bind(C) :: handle_info_t
        ! BY_HANDLE_FILE_INFORMATION
        integer(DW) :: attributes, created(2), accessed(2), written(2), volume, size_high, size_low, &
            links, index_high, index_low
    end type handle_info_t

    type, bind(C) :: basic_info_t
        integer(c_int64_t) :: created, accessed, written, changed
        integer(DW) :: attributes, pad
    end type basic_info_t

    logical, volatile, save :: stop_asked = .false.

    interface
        function w_console_handler(handler, add) bind(C, name='SetConsoleCtrlHandler') result(ok)
            import :: c_funptr, c_int
            type(c_funptr), value :: handler
            integer(c_int), value :: add
            integer(c_int) :: ok
        end function w_console_handler

        function w_last_error() bind(C, name='GetLastError') result(e)
            import :: DW
            integer(DW) :: e
        end function w_last_error

        function w_binary_type(path, kind) bind(C, name='GetBinaryTypeW') result(ok)
            import :: c_int, DW, WC
            integer(WC), intent(in) :: path(*)
            integer(DW), intent(out) :: kind
            integer(c_int) :: ok
        end function w_binary_type

        function w_to_wide(page, flags, text, n, wide, size) bind(C, name='MultiByteToWideChar') result(m)
            import :: DW, WC, c_int, c_char
            integer(DW), value :: page, flags
            character(kind=c_char), intent(in) :: text(*)
            integer(c_int), value :: n, size
            integer(WC), intent(inout) :: wide(*)
            integer(c_int) :: m
        end function w_to_wide

        function w_from_wide(page, flags, wide, n, text, size, default, used) &
                bind(C, name='WideCharToMultiByte') result(m)
            import :: DW, WC, c_int, c_char, c_ptr
            integer(DW), value :: page, flags
            integer(WC), intent(in) :: wide(*)
            integer(c_int), value :: n, size
            character(kind=c_char), intent(inout) :: text(*)
            type(c_ptr), value :: default, used
            integer(c_int) :: m
        end function w_from_wide

        function w_create_file(name, access, share, security, creation, flags, template) &
                bind(C, name='CreateFileW') result(h)
            import :: DW, WC, HND, c_ptr
            integer(WC), intent(in) :: name(*)
            integer(DW), value :: access, share, creation, flags
            type(c_ptr), value :: security
            integer(HND), value :: template
            integer(HND) :: h
        end function w_create_file

        function w_close(h) bind(C, name='CloseHandle') result(ok)
            import :: HND, c_int
            integer(HND), value :: h
            integer(c_int) :: ok
        end function w_close

        function w_read(h, buffer, n, got, position) bind(C, name='ReadFile') result(ok)
            import :: HND, DW, c_int, c_char, overlapped_t
            integer(HND), value :: h
            character(kind=c_char), intent(inout) :: buffer(*)
            integer(DW), value :: n
            integer(DW), intent(out) :: got
            type(overlapped_t), intent(inout) :: position
            integer(c_int) :: ok
        end function w_read

        function w_write(h, buffer, n, got, position) bind(C, name='WriteFile') result(ok)
            import :: HND, DW, c_int, c_char, overlapped_t
            integer(HND), value :: h
            character(kind=c_char), intent(in) :: buffer(*)
            integer(DW), value :: n
            integer(DW), intent(out) :: got
            type(overlapped_t), intent(inout) :: position
            integer(c_int) :: ok
        end function w_write

        function w_create_mapping(h, security, protection, high, low, name) &
                bind(C, name='CreateFileMappingW') result(mapping)
            import :: HND, DW, c_ptr
            integer(HND), value :: h
            type(c_ptr), value :: security, name
            integer(DW), value :: protection, high, low
            integer(HND) :: mapping
        end function w_create_mapping

        function w_map_view(mapping, access, high, low, n) bind(C, name='MapViewOfFile') result(address)
            import :: HND, DW, c_ptr, c_size_t
            integer(HND), value :: mapping
            integer(DW), value :: access, high, low
            integer(c_size_t), value :: n
            type(c_ptr) :: address
        end function w_map_view

        function w_unmap_view(address) bind(C, name='UnmapViewOfFile') result(ok)
            import :: c_ptr, c_int
            type(c_ptr), value :: address
            integer(c_int) :: ok
        end function w_unmap_view

        function w_flush(h) bind(C, name='FlushFileBuffers') result(ok)
            import :: HND, c_int
            integer(HND), value :: h
            integer(c_int) :: ok
        end function w_flush

        function w_set_info(h, class, info, size) bind(C, name='SetFileInformationByHandle') result(ok)
            import :: HND, DW, c_int, c_int64_t
            integer(HND), value :: h
            integer(c_int), value :: class
            integer(c_int64_t), intent(in) :: info(*)
            integer(DW), value :: size
            integer(c_int) :: ok
        end function w_set_info

        function w_lock(h, flags, reserved, low, high, position) bind(C, name='LockFileEx') result(ok)
            import :: HND, DW, c_int, overlapped_t
            integer(HND), value :: h
            integer(DW), value :: flags, reserved, low, high
            type(overlapped_t), intent(inout) :: position
            integer(c_int) :: ok
        end function w_lock

        function w_unlock(h, reserved, low, high, position) bind(C, name='UnlockFileEx') result(ok)
            import :: HND, DW, c_int, overlapped_t
            integer(HND), value :: h
            integer(DW), value :: reserved, low, high
            type(overlapped_t), intent(inout) :: position
            integer(c_int) :: ok
        end function w_unlock

        function w_handle_info(h, info) bind(C, name='GetFileInformationByHandle') result(ok)
            import :: HND, c_int, handle_info_t
            integer(HND), value :: h
            type(handle_info_t), intent(out) :: info
            integer(c_int) :: ok
        end function w_handle_info

        function w_basic_info(h, class, info, size) bind(C, name='GetFileInformationByHandleEx') result(ok)
            import :: HND, DW, c_int, basic_info_t
            integer(HND), value :: h
            integer(c_int), value :: class
            type(basic_info_t), intent(out) :: info
            integer(DW), value :: size
            integer(c_int) :: ok
        end function w_basic_info

        function w_set_time(h, created, accessed, written) bind(C, name='SetFileTime') result(ok)
            import :: HND, c_int, c_ptr, c_int64_t
            integer(HND), value :: h
            type(c_ptr), value :: created
            integer(c_int64_t), intent(in) :: accessed, written
            integer(c_int) :: ok
        end function w_set_time

        function w_get_attributes(name) bind(C, name='GetFileAttributesW') result(attributes)
            import :: DW, WC
            integer(WC), intent(in) :: name(*)
            integer(DW) :: attributes
        end function w_get_attributes

        function w_map(locale, flags, text, n, mapped, size) bind(C, name='LCMapStringW') result(m)
            import :: DW, WC, c_int
            integer(DW), value :: locale, flags
            integer(WC), intent(in) :: text(*)
            integer(c_int), value :: n, size
            integer(WC), intent(inout) :: mapped(*)
            integer(c_int) :: m
        end function w_map

        function w_set_attributes(name, attributes) bind(C, name='SetFileAttributesW') result(ok)
            import :: DW, WC, c_int
            integer(WC), intent(in) :: name(*)
            integer(DW), value :: attributes
            integer(c_int) :: ok
        end function w_set_attributes

        function w_create_folder(name, security) bind(C, name='CreateDirectoryW') result(ok)
            import :: WC, c_int, c_ptr
            integer(WC), intent(in) :: name(*)
            type(c_ptr), value :: security
            integer(c_int) :: ok
        end function w_create_folder

        function w_remove_folder(name) bind(C, name='RemoveDirectoryW') result(ok)
            import :: WC, c_int
            integer(WC), intent(in) :: name(*)
            integer(c_int) :: ok
        end function w_remove_folder

        function w_delete_file(name) bind(C, name='DeleteFileW') result(ok)
            import :: WC, c_int
            integer(WC), intent(in) :: name(*)
            integer(c_int) :: ok
        end function w_delete_file

        function w_move(from, to, flags) bind(C, name='MoveFileExW') result(ok)
            import :: DW, WC, c_int
            integer(WC), intent(in) :: from(*), to(*)
            integer(DW), value :: flags
            integer(c_int) :: ok
        end function w_move

        function w_find_first(pattern, found) bind(C, name='FindFirstFileW') result(h)
            import :: WC, HND
            integer(WC), intent(in) :: pattern(*)
            integer(WC), intent(inout) :: found(*)
            integer(HND) :: h
        end function w_find_first

        function w_find_next(h, found) bind(C, name='FindNextFileW') result(ok)
            import :: WC, HND, c_int
            integer(HND), value :: h
            integer(WC), intent(inout) :: found(*)
            integer(c_int) :: ok
        end function w_find_next

        function w_find_close(h) bind(C, name='FindClose') result(ok)
            import :: HND, c_int
            integer(HND), value :: h
            integer(c_int) :: ok
        end function w_find_close

        function w_symbolic_link(name, target, flags) bind(C, name='CreateSymbolicLinkW') result(ok)
            import :: WC, DW, c_signed_char
            integer(WC), intent(in) :: name(*), target(*)
            integer(DW), value :: flags
            integer(c_signed_char) :: ok        ! BOOLEAN, one byte
        end function w_symbolic_link

        function w_control(h, code, in, in_size, out, out_size, got, position) &
                bind(C, name='DeviceIoControl') result(ok)
            import :: HND, DW, WC, c_int, c_ptr
            integer(HND), value :: h
            integer(DW), value :: code, in_size, out_size
            type(c_ptr), value :: in, position
            integer(WC), intent(inout) :: out(*)
            integer(DW), intent(out) :: got
            integer(c_int) :: ok
        end function w_control

        function w_free_space(name, available, total, free) bind(C, name='GetDiskFreeSpaceExW') result(ok)
            import :: WC, c_int, c_int64_t
            integer(WC), intent(in) :: name(*)
            integer(c_int64_t), intent(out) :: available, total, free
            integer(c_int) :: ok
        end function w_free_space

        function w_full_path(name, size, full, last) bind(C, name='GetFullPathNameW') result(n)
            import :: WC, DW, c_ptr
            integer(WC), intent(in) :: name(*)
            integer(DW), value :: size
            integer(WC), intent(inout) :: full(*)
            type(c_ptr), value :: last
            integer(DW) :: n
        end function w_full_path

        function w_final_path(h, path, size, flags) bind(C, name='GetFinalPathNameByHandleW') result(n)
            import :: WC, DW, HND
            integer(HND), value :: h
            integer(WC), intent(inout) :: path(*)
            integer(DW), value :: size, flags
            integer(DW) :: n
        end function w_final_path

        function w_standard_handle(which) bind(C, name='GetStdHandle') result(h)
            import :: DW, HND
            integer(DW), value :: which
            integer(HND) :: h
        end function w_standard_handle

        function w_console_mode(h, mode) bind(C, name='GetConsoleMode') result(ok)
            import :: DW, HND, c_int
            integer(HND), value :: h
            integer(DW), intent(out) :: mode
            integer(c_int) :: ok
        end function w_console_mode

        function w_temp_path(size, path) bind(C, name='GetTempPathW') result(n)
            import :: WC, DW
            integer(DW), value :: size
            integer(WC), intent(inout) :: path(*)
            integer(DW) :: n
        end function w_temp_path

        subroutine w_system_time(time) bind(C, name='GetSystemTimePreciseAsFileTime')
            import :: c_int64_t
            integer(c_int64_t), intent(out) :: time
        end subroutine w_system_time

        function w_counter(count) bind(C, name='QueryPerformanceCounter') result(ok)
            import :: c_int64_t, c_int
            integer(c_int64_t), intent(out) :: count
            integer(c_int) :: ok
        end function w_counter

        function w_frequency(rate) bind(C, name='QueryPerformanceFrequency') result(ok)
            import :: c_int64_t, c_int
            integer(c_int64_t), intent(out) :: rate
            integer(c_int) :: ok
        end function w_frequency

        subroutine w_sleep(ms) bind(C, name='Sleep')
            import :: DW
            integer(DW), value :: ms
        end subroutine w_sleep

        function w_random(buffer, n) bind(C, name='SystemFunction036') result(ok)
            ! RtlGenRandom
            import :: DW, c_char, c_signed_char
            character(kind=c_char), intent(inout) :: buffer(*)
            integer(DW), value :: n
            integer(c_signed_char) :: ok
        end function w_random

        function w_process_id() bind(C, name='GetCurrentProcessId') result(id)
            import :: DW
            integer(DW) :: id
        end function w_process_id

        subroutine w_system_info(words) bind(C, name='GetNativeSystemInfo')
            import :: DW
            integer(DW), intent(out) :: words(*)
        end subroutine w_system_info

        function w_memory(words) bind(C, name='GlobalMemoryStatusEx') result(ok)
            import :: c_int64_t, c_int
            integer(c_int64_t), intent(inout) :: words(*)
            integer(c_int) :: ok
        end function w_memory

        function w_own_name(module, path, n) bind(C, name='GetModuleFileNameW') result(got)
            import :: DW, WC, c_ptr
            type(c_ptr), value :: module
            integer(WC), intent(inout) :: path(*)
            integer(DW), value :: n
            integer(DW) :: got
        end function w_own_name

        function c_putenv(name, value) bind(C, name='_wputenv_s') result(e)
            ! Also changes what the C library, and so the compiler, reads.
            import :: WC, c_int
            integer(WC), intent(in) :: name(*), value(*)
            integer(c_int) :: e
        end function c_putenv

        function w_open_process(rights, inherit, number) bind(C, name='OpenProcess') result(h)
            import :: DW, HND, c_int
            integer(DW), value :: rights, number
            integer(c_int), value :: inherit
            integer(HND) :: h
        end function w_open_process

        function w_wait(h, time) bind(C, name='WaitForSingleObject') result(outcome)
            import :: DW, HND
            integer(HND), value :: h
            integer(DW), value :: time
            integer(DW) :: outcome
        end function w_wait

        function w_times(process, created, ended, system, user) bind(C, name='GetProcessTimes') result(ok)
            import :: HND, c_int, c_int64_t
            integer(HND), value :: process
            integer(c_int64_t), intent(out) :: created, ended, system, user
            integer(c_int) :: ok
        end function w_times

        function w_open_token(process, rights, token) bind(C, name='OpenProcessToken') result(ok)
            import :: DW, HND, c_int
            integer(HND), value :: process
            integer(DW), value :: rights
            integer(HND), intent(out) :: token
            integer(c_int) :: ok
        end function w_open_token

        function w_token_facts(token, class, facts, size, got) bind(C, name='GetTokenInformation') result(ok)
            import :: DW, HND, c_int, c_intptr_t
            integer(HND), value :: token
            integer(c_int), value :: class
            integer(c_intptr_t), intent(inout), target :: facts(*)
            integer(DW), value :: size
            integer(DW), intent(out) :: got
            integer(c_int) :: ok
        end function w_token_facts

        function w_security(h, kind, parts, owner, group, access, audit, all) &
                bind(C, name='GetSecurityInfo') result(e)
            import :: DW, HND, c_int, c_ptr, c_intptr_t
            integer(HND), value :: h
            integer(c_int), value :: kind
            integer(DW), value :: parts
            integer(c_intptr_t), intent(inout) :: owner, access, all
            type(c_ptr), value :: group, audit
            integer(DW) :: e
        end function w_security

        function w_same_user(a, b) bind(C, name='EqualSid') result(yes)
            import :: c_int, c_intptr_t
            integer(c_intptr_t), value :: a, b
            integer(c_int) :: yes
        end function w_same_user

        function w_is_known_user(a, which) bind(C, name='IsWellKnownSid') result(yes)
            import :: c_int, c_intptr_t
            integer(c_intptr_t), value :: a
            integer(c_int), value :: which
            integer(c_int) :: yes
        end function w_is_known_user

        function w_access_entry(list, number, entry) bind(C, name='GetAce') result(ok)
            import :: DW, c_int, c_ptr, c_intptr_t
            integer(c_intptr_t), value :: list
            integer(DW), value :: number
            type(c_ptr), intent(out) :: entry
            integer(c_int) :: ok
        end function w_access_entry

        function w_user_text(user, text) bind(C, name='ConvertSidToStringSidW') result(ok)
            import :: c_int, c_ptr, c_intptr_t
            integer(c_intptr_t), value :: user
            type(c_ptr), intent(out) :: text
            integer(c_int) :: ok
        end function w_user_text

        function w_security_of(text, revision, security, size) &
                bind(C, name='ConvertStringSecurityDescriptorToSecurityDescriptorW') result(ok)
            import :: DW, WC, c_int, c_ptr, c_intptr_t
            integer(WC), intent(in) :: text(*)
            integer(DW), value :: revision
            integer(c_intptr_t), intent(out) :: security
            type(c_ptr), value :: size
            integer(c_int) :: ok
        end function w_security_of

        function w_free(memory) bind(C, name='LocalFree') result(left)
            import :: c_intptr_t
            integer(c_intptr_t), value :: memory
            integer(c_intptr_t) :: left
        end function w_free

        function w_message(flags, source, number, language, text, size, arguments) &
                bind(C, name='FormatMessageW') result(n)
            import :: DW, WC, c_ptr
            integer(DW), value :: flags, number, language, size
            type(c_ptr), value :: source, arguments
            integer(WC), intent(inout) :: text(*)
            integer(DW) :: n
        end function w_message
    end interface

contains

    integer(c_int) function outcome(ok)
        integer(c_int), intent(in) :: ok
        outcome = 0
        if (ok == 0) outcome = w_last_error()
    end function outcome

    function wide(text) result(w)
        !! UTF-16 with a final NUL.
        character(*), intent(in) :: text
        integer(WC), allocatable :: w(:)
        integer(WC) :: none(1)
        integer(c_int) :: n
        if (len(text) == 0) then
            w = [0_WC]
            return
        end if
        n = w_to_wide(65001_DW, 0_DW, text, int(len(text), c_int), none, 0_c_int)
        allocate (w(n + 1))
        n = w_to_wide(65001_DW, 0_DW, text, int(len(text), c_int), w, n)
        w(n + 1) = 0
    end function wide

    subroutine narrow(w, text)
        integer(WC), intent(in) :: w(:)
        character(len=:), allocatable, intent(out) :: text
        character(kind=c_char) :: none(1)
        integer(c_int) :: n
        if (size(w) == 0) then
            text = ''
            return
        end if
        n = w_from_wide(65001_DW, 0_DW, w, int(size(w), c_int), none, 0_c_int, c_null_ptr, c_null_ptr)
        allocate (character(len=n) :: text)
        n = w_from_wide(65001_DW, 0_DW, w, int(size(w), c_int), text, n, c_null_ptr, c_null_ptr)
    end subroutine narrow

    logical function is_absolute(name)
        character(*), intent(in) :: name
        is_absolute = .false.
        if (len(name) > 0) is_absolute = scan(name(1:1), '/\') > 0
        if (len(name) > 1) is_absolute = is_absolute .or. name(2:2) == ':'
    end function is_absolute

    function full_name(name, at) result(w)
        !! The absolute UTF-16 path. From 240 characters on it carries the
        !! prefix that lifts the limit of 260.
        character(*), intent(in) :: name
        type(folder_t), intent(in), optional :: at
        integer(WC), allocatable :: w(:), full(:)
        integer(DW) :: n
        if (len(name) == 0) then
            w = [0_WC]
            return
        end if
        w = wide(name)
        if (present(at)) then
            if (.not. is_absolute(name)) w = wide(at%path // '\' // name)
        end if
        allocate (full(32768))
        n = w_full_path(w, 32768_DW, full, c_null_ptr)
        if (n <= 0 .or. n >= 32768) return
        if (n >= 240 .and. full(1) == 92 .and. full(2) == 92 .and. full(3) /= 63) then
            w = [wide_text('\\?\UNC'), full(2:n + 1)]
        else if (n >= 240 .and. full(2) == 58) then
            w = [wide_text('\\?\'), full(1:n + 1)]
        else
            w = full(1:n + 1)
        end if
    end function full_name

    pure function wide_text(text) result(w)
        character(*), intent(in) :: text
        integer(WC) :: w(len(text))
        integer :: k
        do k = 1, len(text)
            w(k) = int(iachar(text(k:k)), WC)
        end do
    end function wide_text

    integer(c_int) function host_open(name, access, creation, permissions, handle, at) result(e)
        character(*), intent(in) :: name
        integer, intent(in) :: access, creation, permissions
        integer(int64), intent(out) :: handle
        type(folder_t), intent(in), optional :: at
        integer(WC), allocatable :: path(:)
        integer(DW) :: rights, how, flags
        integer(c_intptr_t), target :: security(3)
        type(c_ptr) :: who
        path = full_name(name, at)
        rights = 0
        if (iand(access, OPEN_READ) /= 0) rights = ior(rights, GENERIC_READ)
        if (iand(access, OPEN_WRITE) /= 0) rights = ior(rights, GENERIC_WRITE)
        select case (creation)
        case (CREATE_IF_MISSING); how = 4
        case (CREATE_OR_EMPTY); how = 2
        case (MUST_CREATE); how = 1
        case default; how = 3
        end select
        flags = ATTR_NORMAL
        if (creation /= MUST_EXIST .and. iand(permissions, int(o'222')) == 0) flags = ATTR_READONLY
        who = c_null_ptr
        e = 0
        if (creation /= MUST_EXIST .and. iand(permissions, int(o'077')) == 0) then
            e = only_user('', security)
            if (e /= 0) return
            who = c_loc(security)
        end if
        handle = w_create_file(path, rights, SHARE_ALL, who, how, flags, 0_HND)
        if (handle == INVALID) e = w_last_error()
        if (c_associated(who)) security(2) = w_free(security(2))
    end function host_open

    integer(c_int) function host_close(handle) result(e)
        integer(int64), intent(in) :: handle
        e = outcome(w_close(int(handle, HND)))
    end function host_close

    type(overlapped_t) function position_at(offset)
        integer(int64), intent(in) :: offset
        integer(DW) :: halves(2)
        halves = transfer(offset, halves)
        position_at%offset = halves(1)
        position_at%offset_high = halves(2)
    end function position_at

    integer(c_int) function host_read(handle, offset, buffer, n, got) result(e)
        integer(int64), intent(in) :: handle, offset, n
        character(kind=c_char), intent(inout) :: buffer(*)
        integer(int64), intent(out) :: got
        type(overlapped_t) :: position
        integer(DW) :: count
        position = position_at(offset)
        count = 0
        e = outcome(w_read(int(handle, HND), buffer, int(min(n, LARGEST_TRANSFER), DW), count, position))
        if (e == ERR_EOF) e = 0
        got = count
    end function host_read

    integer(c_int) function host_read_at_hand(handle, offset, buffer, n, got, is_at_hand) result(e)
        !! host_read, since nothing here tells whether it has to wait
        integer(int64), intent(in) :: handle, offset, n
        character(kind=c_char), intent(inout) :: buffer(*)
        integer(int64), intent(out) :: got
        logical, intent(out) :: is_at_hand
        is_at_hand = .true.
        e = host_read(handle, offset, buffer, n, got)
    end function host_read_at_hand

    integer(c_int) function host_write(handle, offset, buffer, n, got) result(e)
        integer(int64), intent(in) :: handle, offset, n
        character(kind=c_char), intent(in) :: buffer(*)
        integer(int64), intent(out) :: got
        type(overlapped_t) :: position
        integer(DW) :: count
        position = position_at(offset)
        count = 0
        e = outcome(w_write(int(handle, HND), buffer, int(min(n, LARGEST_TRANSFER), DW), count, position))
        got = count
    end function host_write

    integer(c_int) function host_map(handle, n, address) result(e)
        integer(int64), intent(in) :: handle, n
        type(c_ptr), intent(out) :: address
        integer(DW), parameter :: PAGE_READONLY = 2, FILE_MAP_READ = 4
        integer(HND) :: mapping
        address = c_null_ptr
        mapping = w_create_mapping(int(handle, HND), c_null_ptr, PAGE_READONLY, 0_DW, 0_DW, c_null_ptr)
        e = 0
        if (mapping == 0) e = w_last_error()
        if (e /= 0) return
        address = w_map_view(mapping, FILE_MAP_READ, 0_DW, 0_DW, int(n, c_size_t))
        if (.not. c_associated(address)) e = w_last_error()
        if (w_close(mapping) == 0 .and. e == 0) e = w_last_error()      ! the view keeps it
    end function host_map

    integer(c_int) function host_unmap(address, n) result(e)
        type(c_ptr), intent(in) :: address
        integer(int64), intent(in) :: n
        e = 0
        if (n > 0) e = outcome(w_unmap_view(address))
    end function host_unmap

    integer(c_int) function host_sync(handle) result(e)
        integer(int64), intent(in) :: handle
        e = outcome(w_flush(int(handle, HND)))
    end function host_sync

    integer(c_int) function host_sync_disk(folder) result(e)
        type(folder_t), intent(in) :: folder
        e = ERR_NOT_SUPPORTED
    end function host_sync_disk

    integer(c_int) function host_locks_shared(folder, shared) result(e)
        type(folder_t), intent(in) :: folder
        logical, intent(out) :: shared
        shared = folder%handle /= 0
        e = 0
    end function host_locks_shared

    integer(c_int) function host_name_key(name, key) result(e)
        !! Upper case, and an error for names that Windows gives to devices or
        !! would change.
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: key
        integer(DW), parameter :: INVARIANT = 127, UPPERCASE = 512
        character(*), parameter :: DEVICES = ' CON PRN AUX NUL '
        integer(WC), allocatable :: w(:), upper(:)
        character(len=:), allocatable :: stem
        integer :: k
        key = ''
        e = ERR_INVALID_NAME
        if (len(name) == 0) return
        if (scan(name(len(name):), '. ') > 0 .or. scan(name, '<>:"/\|?*') > 0) return
        do k = 1, len(name)
            if (iachar(name(k:k)) < 32) return
        end do
        w = wide(name)
        if (size(w) < 2) return
        allocate (upper(size(w)))
        if (w_map(INVARIANT, UPPERCASE, w, int(size(w), c_int), upper, int(size(w), c_int)) == 0) return
        call narrow(upper(:size(upper) - 1), key)
        stem = key(1:scan(key // '.', '.') - 1)
        if (len(stem) == 3) then
            if (index(DEVICES, ' ' // stem // ' ') > 0) return
        else if (len(stem) == 4) then
            if ((stem(1:3) == 'COM' .or. stem(1:3) == 'LPT') .and. scan(stem(4:4), '123456789') > 0) return
        end if
        e = 0
    end function host_name_key

    integer(c_int) function host_resize(handle, size) result(e)
        integer(int64), intent(in) :: handle, size
        integer(c_int), parameter :: END_OF_FILE = 6
        e = outcome(w_set_info(int(handle, HND), END_OF_FILE, [int(size, c_int64_t)], 8_DW))
    end function host_resize

    integer(c_int) function host_free_part(handle, offset, length) result(e)
        integer(int64), intent(in) :: handle, offset, length
        integer(DW), parameter :: SET_SPARSE = int(z'900C4', DW), SET_ZERO_DATA = int(z'980C8', DW)
        integer(c_int64_t), target :: part(2)
        integer(WC) :: nothing(1)
        integer(DW) :: got
        e = outcome(w_control(int(handle, HND), SET_SPARSE, c_null_ptr, 0_DW, nothing, 0_DW, got, c_null_ptr))
        if (e /= 0) return
        part = [offset, offset + length]
        e = outcome(w_control(int(handle, HND), SET_ZERO_DATA, c_loc(part), 16_DW, nothing, 0_DW, got, &
            c_null_ptr))
    end function host_free_part

    integer(c_int) function host_lock(handle, exclusive, wait) result(e)
        !! Windows locks bytes against reading and writing by others too. The
        !! range lies behind every real content, so that only locks meet.
        integer(int64), intent(in) :: handle
        logical, intent(in) :: exclusive, wait
        type(overlapped_t) :: position
        integer(DW) :: flags
        flags = 0
        if (exclusive) flags = 2
        if (.not. wait) flags = ior(flags, 1_DW)
        position = position_at(huge(0_int64) - 1)
        e = outcome(w_lock(int(handle, HND), flags, 0_DW, 1_DW, 0_DW, position))
    end function host_lock

    integer(c_int) function host_unlock(handle) result(e)
        integer(int64), intent(in) :: handle
        type(overlapped_t) :: position
        position = position_at(huge(0_int64) - 1)
        e = outcome(w_unlock(int(handle, HND), 0_DW, 1_DW, 0_DW, position))
    end function host_unlock

    integer(c_int) function open_attributes(name, follow, rights, h, at) result(e)
        character(*), intent(in) :: name
        logical, intent(in) :: follow
        integer(DW), intent(in) :: rights
        integer(HND), intent(out) :: h
        type(folder_t), intent(in), optional :: at
        integer(WC), allocatable :: path(:)
        integer(DW) :: flags
        path = full_name(name, at)
        flags = BACKUP_SEMANTICS
        if (.not. follow) flags = ior(flags, OPEN_REPARSE_POINT)
        h = w_create_file(path, rights, SHARE_ALL, c_null_ptr, 3_DW, flags, 0_HND)
        e = 0
        if (h == INVALID) e = w_last_error()
    end function open_attributes

    integer(c_int) function host_info(name, follow, info, at) result(e)
        character(*), intent(in) :: name
        logical, intent(in) :: follow
        type(file_info_t), intent(out) :: info
        type(folder_t), intent(in), optional :: at
        integer(HND) :: h
        integer(c_int) :: ok
        e = open_attributes(name, follow, READ_ATTRIBUTES, h, at)
        if (e /= 0) return
        e = host_handle_info(int(h, int64), info)
        ok = w_close(h)
    end function host_info

    integer(c_int) function host_handle_info(handle, info) result(e)
        integer(int64), intent(in) :: handle
        type(file_info_t), intent(out) :: info
        type(handle_info_t) :: st
        type(basic_info_t) :: basic
        e = outcome(w_handle_info(int(handle, HND), st))
        if (e /= 0) return
        ! FILE_STANDARD_INFO starts with the bytes on the disk
        e = outcome(w_basic_info(int(handle, HND), 1_c_int, basic, 40_DW))
        if (e /= 0) return
        info%occupied = basic%created
        e = outcome(w_basic_info(int(handle, HND), 0_c_int, basic, 40_DW))
        if (e /= 0) return
        info%kind = KIND_FILE
        info%permissions = int(o'666')
        if (iand(st%attributes, ATTR_READONLY) /= 0) info%permissions = int(o'444')
        if (iand(st%attributes, ATTR_FOLDER) /= 0) then
            info%kind = KIND_FOLDER
            info%permissions = int(o'777')
        end if
        ! a handle shows this attribute only if the link was not followed
        if (iand(st%attributes, ATTR_REPARSE) /= 0) then
            if (is_link_tag(reparse_tag(int(handle, HND)))) info%kind = KIND_LINK
            if (reparse_tag(int(handle, HND)) == LOCAL_CONNECTION) info%kind = KIND_OTHER
        end if
        info%size = joined(st%size_high, st%size_low)
        info%modified = (basic%written - EPOCH_1601) * 100
        info%changed = (basic%changed - EPOCH_1601) * 100
        info%links = st%links
        info%device = joined(0_DW, st%volume)
        info%id = joined(st%index_high, st%index_low)
        info%hidden = iand(st%attributes, ior(ATTR_HIDDEN, ATTR_SYSTEM)) /= 0
    end function host_handle_info

    integer(DW) function reparse_tag(h)
        integer(HND), intent(in) :: h
        integer(WC) :: buffer(8192)
        integer(DW) :: got
        reparse_tag = 0
        ! FSCTL_GET_REPARSE_POINT
        if (w_control(h, int(z'900A8', DW), c_null_ptr, 0_DW, buffer, 16384_DW, got, c_null_ptr) == 0) return
        reparse_tag = transfer(buffer(1:2), reparse_tag)
    end function reparse_tag

    pure logical function is_link_tag(tag)
        integer(DW), intent(in) :: tag
        is_link_tag = tag == TAG_SYMLINK .or. tag == TAG_MOUNT
    end function is_link_tag

    pure integer(int64) function joined(high, low)
        integer(DW), intent(in) :: high, low
        joined = ior(ishft(int(high, int64), 32), iand(int(low, int64), int(z'FFFFFFFF', int64)))
    end function joined

    integer(c_int) function host_set_permissions(name, permissions, at) result(e)
        !! Windows knows only the read-only mark.
        character(*), intent(in) :: name
        integer, intent(in) :: permissions
        type(folder_t), intent(in), optional :: at
        integer(WC), allocatable :: path(:)
        integer(DW) :: attributes
        path = full_name(name, at)
        attributes = w_get_attributes(path)
        if (attributes == -1) then
            e = w_last_error()
            return
        end if
        attributes = iand(attributes, not(ATTR_READONLY))
        if (iand(permissions, int(o'222')) == 0 .and. iand(attributes, ATTR_FOLDER) == 0) &
            attributes = ior(attributes, ATTR_READONLY)
        e = outcome(w_set_attributes(path, attributes))
    end function host_set_permissions

    integer(c_int) function host_set_handle_permissions(handle, permissions) result(e)
        integer(int64), intent(in) :: handle
        integer, intent(in) :: permissions
        integer(c_int), parameter :: BASIC = 0
        integer(DW), parameter :: ATTR_NORMAL = 128
        integer(c_int64_t) :: info(5)
        info = 0                        ! times that are 0 stay
        info(5) = merge(ATTR_READONLY, ATTR_NORMAL, iand(permissions, int(o'222')) == 0)
        e = outcome(w_set_info(int(handle, HND), BASIC, info, 40_DW))
    end function host_set_handle_permissions

    integer(c_int) function host_set_modified(name, time, at) result(e)
        character(*), intent(in) :: name
        integer(int64), intent(in) :: time
        type(folder_t), intent(in), optional :: at
        integer(c_int64_t) :: t
        integer(HND) :: h
        integer(c_int) :: ok
        e = open_attributes(name, .true., WRITE_ATTRIBUTES, h, at)
        if (e /= 0) return
        t = (time - modulo(time, 100_int64)) / 100 + EPOCH_1601
        e = outcome(w_set_time(h, c_null_ptr, t, t))
        ok = w_close(h)
    end function host_set_modified

    integer(c_int) function host_open_folder(name, folder, at) result(e)
        character(*), intent(in) :: name
        type(folder_t), intent(out) :: folder
        type(folder_t), intent(in), optional :: at
        integer(WC), allocatable :: path(:)
        type(file_info_t) :: info
        integer(HND) :: h
        integer(c_int) :: ok
        ! writing is needed to make the folder permanent, but not always allowed
        e = open_attributes(name, .true., ior(GENERIC_READ, GENERIC_WRITE), h, at)
        if (e == ERR_ACCESS_DENIED .or. e == ERR_SHARING) &
            e = open_attributes(name, .true., GENERIC_READ, h, at)
        if (e /= 0) return
        e = host_handle_info(int(h, int64), info)
        if (e == 0 .and. info%kind /= KIND_FOLDER) e = ERR_DIRECTORY
        if (e /= 0) then
            ok = w_close(h)
            return
        end if
        path = full_name(name, at)
        folder%handle = h
        call narrow(path(1:size(path) - 1), folder%path)
    end function host_open_folder

    integer(c_int) function host_create_folder(name, permissions, at) result(e)
        character(*), intent(in) :: name
        integer, intent(in) :: permissions
        type(folder_t), intent(in), optional :: at
        integer(WC), allocatable :: path(:)
        integer(c_intptr_t), target :: security(3)
        path = full_name(name, at)
        if (iand(permissions, int(o'077')) /= 0) then
            e = outcome(w_create_folder(path, c_null_ptr))
            return
        end if
        e = only_user('OICI', security)     ! files and folders below inherit it
        if (e /= 0) return
        e = outcome(w_create_folder(path, c_loc(security)))
        security(2) = w_free(security(2))
    end function host_create_folder

    integer(c_int) function only_user(inherit, security) result(e)
        !! SECURITY_ATTRIBUTES for something that belongs to this user and that
        !! nobody else but the system and administrators may use.
        character(*), intent(in) :: inherit
        integer(c_intptr_t), intent(out) :: security(3)
        integer(c_intptr_t) :: facts(64), left
        type(c_ptr) :: text
        integer(WC), pointer :: letters(:)
        character(len=:), allocatable :: user, allow
        integer :: n
        security = 0
        e = this_user(facts)
        if (e == 0) e = outcome(w_user_text(facts(1), text))
        if (e /= 0) return
        call c_f_pointer(text, letters, [200])
        n = 0
        do while (letters(n + 1) /= 0)
            n = n + 1
        end do
        call narrow(letters(1:n), user)
        left = w_free(transfer(text, left))
        allow = '(A;' // inherit // ';FA;;;'
        e = outcome(w_security_of(wide('O:' // user // 'D:P' // allow // user // ')' // allow // 'SY)' // &
            allow // 'BA)'), 1_DW, security(2), c_null_ptr))
        security(1) = 24
    end function only_user

    integer(c_int) function this_user(facts) result(e)
        !! The first word is then the address of the user's identifier, which
        !! stands in the others.
        integer(c_intptr_t), intent(inout) :: facts(64)
        integer(DW), parameter :: QUERY = 8
        integer(HND) :: token
        integer(DW) :: got
        integer(c_int) :: ok
        facts = 0
        e = outcome(w_open_token(-1_HND, QUERY, token))
        if (e /= 0) return
        e = outcome(w_token_facts(token, 1_c_int, facts, 512_DW, got))
        ok = w_close(token)
    end function this_user

    integer(c_int) function host_list(folder, names, kinds) result(e)
        type(folder_t), intent(in) :: folder
        type(string_list_t), intent(out) :: names
        integer, allocatable, intent(out) :: kinds(:)
        integer(WC), allocatable :: pattern(:)
        integer(WC) :: found(296)       ! WIN32_FIND_DATAW: name at byte 44
        character(len=:), allocatable :: name
        integer, allocatable :: grown(:)
        integer(HND) :: h
        integer(DW) :: attributes, tag
        integer(c_int) :: ok
        integer :: n, kind

        allocate (kinds(8))
        pattern = full_name('*', folder)
        h = w_find_first(pattern, found)
        if (h == INVALID) then
            e = w_last_error()
            if (e == ERR_FILE_NOT_FOUND) e = 0
            return
        end if
        do
            n = 0
            do while (found(23 + n) /= 0)
                n = n + 1
            end do
            call narrow(found(23:22 + n), name)
            if (name /= '.' .and. name /= '..') then
                attributes = transfer(found(1:2), attributes)
                tag = transfer(found(19:20), tag)
                kind = KIND_FILE
                if (iand(attributes, ATTR_FOLDER) /= 0) kind = KIND_FOLDER
                if (iand(attributes, ATTR_REPARSE) /= 0 .and. is_link_tag(tag)) kind = KIND_LINK
                call names%push(name)
                if (names%n > size(kinds)) then
                    allocate (grown(2 * size(kinds)))
                    grown(1:size(kinds)) = kinds
                    call move_alloc(grown, kinds)
                end if
                kinds(names%n) = kind
            end if
            e = outcome(w_find_next(h, found))
            if (e /= 0) exit
        end do
        if (e == ERR_NO_MORE_FILES) e = 0
        ok = w_find_close(h)
    end function host_list

    integer(c_int) function host_remove(name, folder, at) result(e)
        character(*), intent(in) :: name
        logical, intent(in) :: folder
        type(folder_t), intent(in), optional :: at
        integer(WC), allocatable :: path(:)
        integer(DW) :: attributes
        path = full_name(name, at)
        if (folder) then
            e = outcome(w_remove_folder(path))
            return
        end if
        e = outcome(w_delete_file(path))
        if (e /= ERR_ACCESS_DENIED) return
        attributes = w_get_attributes(path)
        if (attributes == -1) return
        if (iand(attributes, ior(ATTR_FOLDER, ATTR_REPARSE)) == ior(ATTR_FOLDER, ATTR_REPARSE)) then
            e = outcome(w_remove_folder(path))      ! a link to a folder
        else if (iand(attributes, ATTR_READONLY) /= 0 .and. iand(attributes, ATTR_FOLDER) == 0) then
            ! other systems remove a read-only file
            e = outcome(w_set_attributes(path, iand(attributes, not(ATTR_READONLY))))
            if (e == 0) e = outcome(w_delete_file(path))
        end if
    end function host_remove

    integer(c_int) function host_rename(from, to, replace, at, to_at) result(e)
        character(*), intent(in) :: from, to
        logical, intent(in) :: replace
        type(folder_t), intent(in), optional :: at, to_at
        integer(WC), allocatable :: old(:), new(:)
        integer(DW) :: flags, attributes
        old = full_name(from, at)
        new = full_name(to, to_at)
        flags = MOVE_WRITE_THROUGH
        if (replace) flags = ior(flags, MOVE_REPLACE)
        e = outcome(w_move(old, new, flags))
        if (e /= ERR_ACCESS_DENIED .or. .not. replace) return
        ! other systems replace a read-only file
        attributes = w_get_attributes(new)
        if (attributes == -1 .or. iand(attributes, ATTR_READONLY) == 0) return
        if (iand(attributes, ATTR_FOLDER) /= 0) return
        e = outcome(w_set_attributes(new, iand(attributes, not(ATTR_READONLY))))
        if (e == 0) e = outcome(w_move(old, new, flags))
    end function host_rename

    integer(c_int) function host_link(target, name, at) result(e)
        character(*), intent(in) :: target, name
        type(folder_t), intent(in), optional :: at
        integer(WC), allocatable :: path(:), to(:), whole(:)
        integer(DW) :: flags, attributes
        integer :: k
        path = full_name(name, at)
        to = wide(target)
        where (to == 47) to = 92
        ! Windows marks links to folders, so the target is looked up from the
        ! folder of the link
        whole = to
        if (.not. is_absolute(target)) then
            do k = size(path) - 1, 1, -1
                if (path(k) == 92) exit
            end do
            whole = [path(1:k), to]
        end if
        attributes = w_get_attributes(whole)
        flags = 2           ! allowed without administrator in developer mode
        if (attributes /= -1 .and. iand(attributes, ATTR_FOLDER) /= 0) flags = 3
        e = 0
        if (w_symbolic_link(path, to, flags) == 0) e = w_last_error()
    end function host_link

    integer(c_int) function host_read_link(name, target, at) result(e)
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: target
        type(folder_t), intent(in), optional :: at
        integer(WC) :: buffer(8192)
        integer(HND) :: h
        integer(DW) :: got, tag
        integer(c_int) :: ok
        integer :: first, n
        target = ''
        e = open_attributes(name, .false., READ_ATTRIBUTES, h, at)
        if (e /= 0) return
        e = outcome(w_control(h, int(z'900A8', DW), c_null_ptr, 0_DW, buffer, 16384_DW, got, c_null_ptr))
        ok = w_close(h)
        if (e /= 0) return
        tag = transfer(buffer(1:2), tag)
        if (.not. is_link_tag(tag)) then
            e = ERR_INVALID_PARAMETER
            return
        end if
        ! REPARSE_DATA_BUFFER: offset and length in bytes of the name to show,
        ! then the names, which a symbolic link starts 4 bytes later
        first = buffer(7) / 2 + 9
        if (tag == TAG_SYMLINK) first = first + 2
        n = buffer(8) / 2
        call narrow(buffer(first:first + n - 1), target)
    end function host_read_link

    integer(c_int) function host_free_space(folder, bytes, total) result(e)
        type(folder_t), intent(in) :: folder
        integer(int64), intent(out) :: bytes, total
        integer(WC), allocatable :: path(:)
        integer(c_int64_t) :: free
        path = wide(folder%path)
        e = outcome(w_free_space(path, bytes, total, free))
    end function host_free_space

    integer(int64) function host_time(steady) result(time)
        logical, intent(in) :: steady
        integer(c_int64_t) :: count, rate
        integer(c_int) :: ok
        if (steady) then
            ok = w_counter(count)
            ok = w_frequency(rate)
            time = (count / rate) * 1000000000_int64 + modulo(count, rate) * 1000000000_int64 / rate
        else
            call w_system_time(count)
            time = (count - EPOCH_1601) * 100
        end if
    end function host_time

    subroutine host_sleep(time)
        integer(int64), intent(in) :: time
        call w_sleep(int(min((time + 999999) / 1000000, 2147483646_int64), DW))
    end subroutine host_sleep

    integer(c_int) function host_random(buffer, n) result(e)
        character(kind=c_char), intent(inout) :: buffer(*)
        integer(int64), intent(in) :: n
        integer(int64) :: done, part
        done = 0
        e = 0
        do while (done < n .and. e == 0)
            part = min(n - done, LARGEST_TRANSFER)
            if (w_random(buffer(done + 1:n), int(part, DW)) == 0) e = ERR_NOT_SUPPORTED
            done = done + part
        end do
    end function host_random

    integer function host_process_id()
        host_process_id = w_process_id()
    end function host_process_id

    integer function host_parent_id()
        host_parent_id = 0
    end function host_parent_id

    integer(c_int) function host_process_identity(number, identity) result(e)
        integer, intent(in) :: number
        character(len=:), allocatable, intent(out) :: identity
        integer(DW), parameter :: QUERY_AND_WAIT = int(z'101000', DW), STILL_RUNS = 258
        integer(c_int64_t) :: created, ended, system, user
        integer(HND) :: h
        integer(c_int) :: ok
        character(len=20) :: digits
        identity = ''
        h = w_open_process(QUERY_AND_WAIT, 0_c_int, int(number, DW))
        if (h == 0) then
            e = w_last_error()
            if (e == ERR_INVALID_PARAMETER) e = ERR_FILE_NOT_FOUND
            return
        end if
        ! the number stays as long as anyone holds the ended process
        e = ERR_FILE_NOT_FOUND
        if (w_wait(h, 0_DW) == STILL_RUNS) then
            e = outcome(w_times(h, created, ended, system, user))
            write (digits, '(i0)') created
            if (e == 0) identity = trim(digits)
        end if
        ok = w_close(h)
    end function host_process_identity

    integer(c_int) function host_processor(text) result(e)
        character(len=:), allocatable, intent(out) :: text
        text = ''
        e = ERR_NOT_SUPPORTED
    end function host_processor

    integer(c_int) function host_catch_stop() result(e)
        !! Keys and the closed window of a console. The manager of services
        !! asks through `host_ask_stop`.
        e = 0
        if (w_console_handler(c_funloc(note_stop), 1_c_int) == 0) e = w_last_error()
    end function host_catch_stop

    recursive integer(c_int) function note_stop(kind) bind(C) result(is_done)
        !! Runs in a thread of its own. The second request ends the program.
        integer(DW), value :: kind
        associate (unused => kind); end associate
        is_done = merge(0, 1, stop_asked)
        stop_asked = .true.
    end function note_stop

    subroutine host_ask_stop()
        stop_asked = .true.
    end subroutine host_ask_stop

    logical function host_stop_requested()
        host_stop_requested = stop_asked
    end function host_stop_requested

    integer(c_int) function host_share(from, to, at) result(e)
        integer(int64), intent(in) :: from
        character(*), intent(in) :: to
        type(folder_t), intent(in), optional :: at
        e = ERR_NOT_SUPPORTED
    end function host_share

    logical function host_is_own(name, info, alone, at) result(own)
        character(*), intent(in) :: name
        type(file_info_t), intent(in) :: info
        logical, intent(in) :: alone
        type(folder_t), intent(in), optional :: at
        integer(HND) :: h
        integer(c_int) :: ok
        own = .false.
        if (open_attributes(name, .false., ior(READ_ATTRIBUTES, READ_SECURITY), h, at) /= 0) return
        own = host_handle_is_own(int(h, int64), info, alone)
        ok = w_close(h)
    end function host_is_own

    logical function host_handle_is_own(handle, info, alone) result(own)
        integer(int64), intent(in) :: handle
        type(file_info_t), intent(in) :: info
        logical, intent(in) :: alone
        integer(c_int), parameter :: FILE = 1
        integer(DW), parameter :: OWNER_AND_ACCESS = 5
        integer(c_intptr_t) :: facts(64), owner, access, all
        owner = 0
        access = 0
        all = 0
        own = .false.
        if (this_user(facts) /= 0) return
        if (w_security(int(handle, HND), FILE, OWNER_AND_ACCESS, owner, c_null_ptr, access, c_null_ptr, all) &
            /= 0) return
        if (owner /= 0) own = w_same_user(owner, facts(1)) /= 0
        if (own .and. alone) own = nobody_else(access, facts(1))
        all = w_free(all)
    end function host_handle_is_own

    logical function nobody_else(access, user) result(alone)
        !! Whether a list of rights allows only this user, the system and
        !! administrators anything. Without a list everybody may do everything.
        integer(c_intptr_t), intent(in) :: access, user
        integer(c_int), parameter :: SYSTEM = 22, ADMINISTRATORS = 26
        integer(c_int8_t), pointer :: bytes(:)
        type(c_ptr) :: entry
        integer(c_intptr_t) :: who
        integer(DW) :: k
        alone = .false.
        if (access == 0) return
        k = 0
        do while (w_access_entry(access, k, entry) /= 0)
            k = k + 1
            call c_f_pointer(entry, bytes, [8])
            if (bytes(1) == 1) cycle            ! denies
            if (bytes(1) /= 0) return           ! neither denies nor allows
            who = transfer(entry, who) + 8
            if (w_same_user(who, user) == 0 .and. w_is_known_user(who, SYSTEM) == 0 .and. &
                w_is_known_user(who, ADMINISTRATORS) == 0) return
        end do
        alone = .true.
    end function nobody_else

    integer(c_int) function host_open_own(handle) result(e)
        !! Windows does not let anyone replace the file of a running program.
        integer(int64), intent(out) :: handle
        character(len=:), allocatable :: path
        handle = NO_HANDLE
        e = host_own_program(path)
        if (e == 0) e = host_open(path, OPEN_READ, MUST_EXIST, 0, handle)
    end function host_open_own

    integer(int64) function host_user_id()
        !! Windows names users by longer identifiers.
        host_user_id = 0
    end function host_user_id

    logical function host_is_program(name, at)
        character(*), intent(in) :: name
        type(folder_t), intent(in), optional :: at
        integer(WC), allocatable :: path(:)
        integer(DW) :: kind
        path = full_name(name, at)
        host_is_program = w_binary_type(path, kind) /= 0
    end function host_is_program

    logical function host_is_terminal(stream)
        integer, intent(in) :: stream
        integer(DW) :: mode
        host_is_terminal = w_console_mode(w_standard_handle(int(-10 - stream, DW)), mode) /= 0
    end function host_is_terminal

    integer(c_int) function host_resolve(name, whole) result(e)
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: whole
        integer(WC), allocatable :: w(:)
        integer(HND) :: h
        integer(DW) :: n
        integer(c_int) :: ok
        whole = ''
        e = open_attributes(name, .true., READ_ATTRIBUTES, h)
        if (e /= 0) return
        allocate (w(32768))
        n = w_final_path(h, w, 32768_DW, 0_DW)
        if (n == 0) e = w_last_error()
        ok = w_close(h)
        if (e /= 0) return
        call narrow(w(1:n), whole)
        if (index(whole, '\\?\UNC\') == 1) then
            whole = '\\' // whole(9:)
        else if (index(whole, '\\?\') == 1) then
            whole = whole(5:)
        end if
    end function host_resolve

    integer function host_cores()
        integer(DW) :: words(12)        ! SYSTEM_INFO, number of processors at byte 32
        call w_system_info(words)
        host_cores = max(1, int(words(9)))
    end function host_cores

    integer(int64) function host_page_size()
        integer(DW) :: words(12)
        call w_system_info(words)
        host_page_size = words(2)
    end function host_page_size

    integer(int64) function host_memory()
        integer(c_int64_t) :: words(8)  ! MEMORYSTATUSEX, starts with its size in bytes
        integer(c_int) :: ok
        words = 0
        words(1) = 64
        ok = w_memory(words)
        host_memory = words(2)
    end function host_memory

    integer(int64) function host_memory_free()
        integer(c_int64_t) :: words(8)
        integer(c_int) :: ok
        words = 0
        words(1) = 64
        ok = w_memory(words)
        host_memory_free = words(3)
    end function host_memory_free

    integer(c_int) function host_own_program(path) result(e)
        character(len=:), allocatable, intent(out) :: path
        integer(WC), allocatable :: w(:)
        integer(DW) :: n
        allocate (w(32768))
        n = w_own_name(c_null_ptr, w, int(size(w), DW))
        e = 0
        if (n == 0 .or. n >= size(w)) e = w_last_error()
        call narrow(w(1:n), path)
    end function host_own_program

    integer(c_int) function host_variable(name, value) result(e)
        character(*), intent(in) :: name
        character(*), intent(in), optional :: value
        e = 0
        if (present(value)) then
            if (c_putenv(wide(name), wide(value)) /= 0) e = ERR_INVALID_PARAMETER
        else
            if (c_putenv(wide(name), wide('')) /= 0) e = ERR_INVALID_PARAMETER
        end if
    end function host_variable

    logical function host_can(ability)
        !! Links need a right that ordinary users may lack, and only the
        !! read-only mark exists of the permissions.
        integer, intent(in) :: ability
        host_can = any(ability == [CAN_USE_FILES, CAN_START_PROGRAMS, CAN_MAP_FILES, CAN_USE_NETWORK, &
            CAN_USE_TERMINAL])
#ifndef FORTSTD_SERIAL
        host_can = host_can .or. ability == CAN_USE_THREADS
#endif
    end function host_can

    integer function host_error_code(number) result(code)
        integer(c_int), intent(in) :: number
        select case (number)
        case (ERR_FILE_NOT_FOUND, ERR_PATH_NOT_FOUND, ERR_DIRECTORY); code = STD_ERR_NOT_FOUND
        case (ERR_ACCESS_DENIED, ERR_NO_PRIVILEGE); code = STD_ERR_DENIED
        case (ERR_EXISTS, ERR_ALREADY_EXISTS); code = STD_ERR_EXISTS
        case (ERR_SHARING, ERR_LOCK); code = STD_ERR_BUSY
        case (ERR_NOT_SUPPORTED); code = STD_ERR_UNSUPPORTED
        case (ERR_INVALID_PARAMETER, ERR_INVALID_NAME, ERR_INVALID_HANDLE); code = STD_ERR_ARGUMENT
        case default; code = STD_ERR_IO
        end select
    end function host_error_code

    subroutine host_error_text(number, text)
        integer(c_int), intent(in) :: number
        character(len=:), allocatable, intent(out) :: text
        integer(WC) :: w(512)
        integer(DW) :: n
        ! from the system, without inserting arguments, in English if installed
        n = w_message(int(z'1200', DW), c_null_ptr, number, 1033_DW, w, 512_DW, c_null_ptr)
        if (n == 0) n = w_message(int(z'1200', DW), c_null_ptr, number, 0_DW, w, 512_DW, c_null_ptr)
        do while (n > 0)
            if (all(w(n) /= [10_WC, 13_WC, 32_WC, 46_WC])) exit
            n = n - 1
        end do
        call narrow(w(1:n), text)
    end subroutine host_error_text

    subroutine host_temporary_folder(path)
        character(len=:), allocatable, intent(out) :: path
        integer(WC) :: w(1024)
        integer(DW) :: n
        n = w_temp_path(1024_DW, w)
        do while (n > 3)
            if (w(n) /= 92) exit
            n = n - 1
        end do
        call narrow(w(1:n), path)
    end subroutine host_temporary_folder

#endif
end module fortstd_host_windows
