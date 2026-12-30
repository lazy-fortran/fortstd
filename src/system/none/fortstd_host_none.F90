module fortstd_host_none
#ifndef FORTSTD_POSIX
#ifndef FORTSTD_WINDOWS
    !! A system without a version of its own: every operation reports that it
    !! is unsupported. The clock comes from standard Fortran.
    use iso_c_binding, only: c_int, c_char, c_ptr, c_null_ptr
    use iso_fortran_env, only: int64
    use fortstd_status
    use fortstd_string, only: string_list_t
    use fortstd_system_types
#ifdef FORTSTD_FORTOS
    use fortstd_wait_fortos, only: sleep_fortos, system_call
    use fortstd_files_fortos
#endif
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
        host_stop_requested, host_share, host_is_own, host_handle_is_own, host_open_own, &
        host_set_handle_permissions, host_sync_disk, host_locks_shared, host_name_key

    integer(c_int), parameter :: MISSING = 1
#ifdef FORTSTD_FORTOS
    integer(c_int), parameter :: NOT_FOUND = 2, TOO_LONG = 7, NO_SUCH_HANDLE = 9, INVALID = 22, &
        IS_BUSY = 16, IS_THERE = 17, NO_FOLDER = 20, IS_A_FOLDER = 21, NO_ROOM = 23, DISK_FULL = 28, CLOSED = 32, NOT_EMPTY = 39, IN_USE = 98
#endif

contains

    integer(c_int) function host_close(handle) result(e)
        integer(int64), intent(in) :: handle
#ifdef FORTSTD_FORTOS
        e = 0
        if (is_stored(handle)) then
            e = close_stored(handle)
        else if (system_call(53, handle) /= 0) then
            e = NO_SUCH_HANDLE
        end if
#else
        e = MISSING
#endif
    end function host_close

    integer(int64) function host_time(steady) result(time)
        logical, intent(in) :: steady
        integer(int64) :: count, rate, y, m, d
        integer :: v(8)
        if (steady) then
            call system_clock(count, rate)
            time = 0
            if (rate > 0) time = (count / rate) * 1000000000_int64 + &
                modulo(count, rate) * 1000000000_int64 / rate
            return
        end if
        call date_and_time(values=v)
        ! days since 1970 in the Gregorian calendar, with years from March on
        y = v(1)
        m = modulo(v(2) + 9, 12)
        if (v(2) < 3) y = y - 1
        d = 365 * y + y / 4 - y / 100 + y / 400 + (153 * m + 2) / 5 + v(3) - 719469
        time = ((((d * 24 + v(5)) * 60 + v(6) - v(4)) * 60 + v(7)) * 1000 + v(8)) * 1000000_int64
    end function host_time

    subroutine host_sleep(time)
        integer(int64), intent(in) :: time
#ifdef FORTSTD_FORTOS
        call sleep_fortos(time)
#else
        integer(int64) :: until
        until = host_time(.true.) + time
        do while (host_time(.true.) < until)
        end do
#endif
    end subroutine host_sleep

    integer(c_int) function host_random(buffer, n) result(e)
        character(kind=c_char), intent(inout) :: buffer(*)
        integer(int64), intent(in) :: n
#ifdef FORTSTD_FORTOS
        integer(int64) :: k, bits
        e = 0
        bits = 0
        do k = 1, n
            if (modulo(k, 8_int64) == 1) then
                bits = system_call(49, 6_int64)
                if (bits == 0) e = MISSING          ! no processor or no right for it
                if (e /= 0) exit
            end if
            buffer(k) = achar(iand(bits, 255_int64))
            bits = ishft(bits, -8)
        end do
        if (e /= 0) buffer(1:n) = ' '
#else
        buffer(1:n) = ' '
        e = MISSING
#endif
    end function host_random

    integer function host_process_id()
        host_process_id = 1
    end function host_process_id

    integer function host_parent_id()
        host_parent_id = 0
    end function host_parent_id

    integer(c_int) function host_process_identity(number, identity) result(e)
        integer, intent(in) :: number
        character(len=:), allocatable, intent(out) :: identity
        identity = ''
        e = MISSING
    end function host_process_identity

    integer(c_int) function host_processor(text) result(e)
        character(len=:), allocatable, intent(out) :: text
        text = ''
        e = MISSING
    end function host_processor

    integer(c_int) function host_catch_stop() result(e)
        e = MISSING
    end function host_catch_stop

    logical function host_stop_requested()
        host_stop_requested = .false.
    end function host_stop_requested

    integer(c_int) function host_share(from, to, at) result(e)
        integer(int64), intent(in) :: from
        character(*), intent(in) :: to
        type(folder_t), intent(in), optional :: at
        e = MISSING
    end function host_share

    logical function host_is_own(name, info, alone, at) result(own)
        character(*), intent(in) :: name
        type(file_info_t), intent(in) :: info
        logical, intent(in) :: alone
        type(folder_t), intent(in), optional :: at
        own = .false.
    end function host_is_own

    logical function host_handle_is_own(handle, info, alone) result(own)
        integer(int64), intent(in) :: handle
        type(file_info_t), intent(in) :: info
        logical, intent(in) :: alone
        own = .false.
    end function host_handle_is_own

    integer(c_int) function host_open_own(handle) result(e)
        integer(int64), intent(out) :: handle
        handle = NO_HANDLE
        e = MISSING
    end function host_open_own

    integer(int64) function host_user_id()
        host_user_id = 0
    end function host_user_id

    logical function host_is_terminal(stream)
        integer, intent(in) :: stream
        host_is_terminal = .false.
    end function host_is_terminal

    integer function host_cores()
        host_cores = 1
    end function host_cores

    integer(int64) function host_page_size()
        host_page_size = 65536
    end function host_page_size

    integer(int64) function host_memory()
        host_memory = 0
    end function host_memory

    integer(int64) function host_memory_free()
        host_memory_free = 0
    end function host_memory_free

    integer(c_int) function host_own_program(path) result(e)
        character(len=:), allocatable, intent(out) :: path
        path = ''
        e = MISSING
    end function host_own_program

    integer(c_int) function host_variable(name, value) result(e)
        character(*), intent(in) :: name
        character(*), intent(in), optional :: value
        e = MISSING
    end function host_variable

    logical function host_can(ability)
        integer, intent(in) :: ability
        host_can = .false.
#ifdef FORTSTD_FORTOS
        host_can = any(ability == [CAN_USE_FILES, CAN_LINK, CAN_SET_PERMISSIONS, CAN_START_PROGRAMS, &
            CAN_USE_NETWORK, CAN_USE_TERMINAL])
#endif
    end function host_can

    integer function host_error_code(number) result(code)
        integer(c_int), intent(in) :: number
        code = STD_ERR_UNSUPPORTED
#ifdef FORTSTD_FORTOS
        if (any(number == [NOT_FOUND, NO_FOLDER])) code = STD_ERR_NOT_FOUND
        if (any(number == [TOO_LONG, NO_SUCH_HANDLE, INVALID, IS_A_FOLDER])) code = STD_ERR_ARGUMENT
        if (any(number == [NO_ROOM, DISK_FULL, CLOSED, NOT_EMPTY])) code = STD_ERR_IO
        if (number == IS_THERE) code = STD_ERR_EXISTS
        if (any(number == [IN_USE, IS_BUSY])) code = STD_ERR_BUSY
#endif
    end function host_error_code

    subroutine host_error_text(number, text)
        integer(c_int), intent(in) :: number
        character(len=:), allocatable, intent(out) :: text
        text = 'fortstd was built without a version for this system'
#ifdef FORTSTD_FORTOS
        text = 'FortOS does not offer this'
        if (number == NOT_FOUND) text = 'not there'
        if (number == TOO_LONG) text = 'longer than FortOS takes'
        if (any(number == [NO_SUCH_HANDLE, INVALID])) text = 'nothing that FortOS takes'
        if (number == CLOSED) text = 'the other side has gone'
        if (number == IN_USE) text = 'the name is taken'
        if (any(number == [NO_ROOM, DISK_FULL])) text = 'FortOS has no room for more'
        if (number == IS_BUSY) text = 'another program changes files'
        if (number == IS_THERE) text = 'it exists already'
        if (number == NO_FOLDER) text = 'no folder'
        if (number == IS_A_FOLDER) text = 'a folder'
        if (number == NOT_EMPTY) text = 'the folder is not empty'
#endif
    end subroutine host_error_text

    subroutine host_temporary_folder(path)
        character(len=:), allocatable, intent(out) :: path
        path = '/tmp'
    end subroutine host_temporary_folder

#ifndef FORTSTD_FORTOS
    ! ------ Files

    integer(c_int) function host_open(name, access, creation, permissions, handle, at) result(e)
        character(*), intent(in) :: name
        integer, intent(in) :: access, creation, permissions
        integer(int64), intent(out) :: handle
        type(folder_t), intent(in), optional :: at
        handle = NO_HANDLE
        e = MISSING
    end function host_open

    integer(c_int) function host_read(handle, offset, buffer, n, got) result(e)
        integer(int64), intent(in) :: handle, offset, n
        character(kind=c_char), intent(inout) :: buffer(*)
        integer(int64), intent(out) :: got
        got = 0
        buffer(1:n) = ' '
        e = MISSING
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
        got = 0
        e = MISSING
    end function host_write

    integer(c_int) function host_map(handle, n, address) result(e)
        integer(int64), intent(in) :: handle, n
        type(c_ptr), intent(out) :: address
        address = c_null_ptr
        e = MISSING
    end function host_map

    integer(c_int) function host_unmap(address, n) result(e)
        type(c_ptr), intent(in) :: address
        integer(int64), intent(in) :: n
        e = MISSING
    end function host_unmap

    integer(c_int) function host_sync(handle) result(e)
        integer(int64), intent(in) :: handle
        e = MISSING
    end function host_sync

    integer(c_int) function host_resize(handle, size) result(e)
        integer(int64), intent(in) :: handle, size
        e = MISSING
    end function host_resize

    integer(c_int) function host_free_part(handle, offset, length) result(e)
        integer(int64), intent(in) :: handle, offset, length
        e = MISSING
    end function host_free_part

    integer(c_int) function host_lock(handle, exclusive, wait) result(e)
        integer(int64), intent(in) :: handle
        logical, intent(in) :: exclusive, wait
        e = MISSING
    end function host_lock

    integer(c_int) function host_unlock(handle) result(e)
        integer(int64), intent(in) :: handle
        e = MISSING
    end function host_unlock

    integer(c_int) function host_info(name, follow, info, at) result(e)
        character(*), intent(in) :: name
        logical, intent(in) :: follow
        type(file_info_t), intent(out) :: info
        type(folder_t), intent(in), optional :: at
        e = MISSING
    end function host_info

    integer(c_int) function host_handle_info(handle, info) result(e)
        integer(int64), intent(in) :: handle
        type(file_info_t), intent(out) :: info
        e = MISSING
    end function host_handle_info

    integer(c_int) function host_set_permissions(name, permissions, at) result(e)
        character(*), intent(in) :: name
        integer, intent(in) :: permissions
        type(folder_t), intent(in), optional :: at
        e = MISSING
    end function host_set_permissions

    integer(c_int) function host_set_modified(name, time, at) result(e)
        character(*), intent(in) :: name
        integer(int64), intent(in) :: time
        type(folder_t), intent(in), optional :: at
        e = MISSING
    end function host_set_modified

    integer(c_int) function host_open_folder(name, folder, at) result(e)
        character(*), intent(in) :: name
        type(folder_t), intent(out) :: folder
        type(folder_t), intent(in), optional :: at
        e = MISSING
    end function host_open_folder

    integer(c_int) function host_create_folder(name, permissions, at) result(e)
        character(*), intent(in) :: name
        integer, intent(in) :: permissions
        type(folder_t), intent(in), optional :: at
        e = MISSING
    end function host_create_folder

    integer(c_int) function host_list(folder, names, kinds) result(e)
        type(folder_t), intent(in) :: folder
        type(string_list_t), intent(out) :: names
        integer, allocatable, intent(out) :: kinds(:)
        allocate (kinds(0))
        e = MISSING
    end function host_list

    integer(c_int) function host_remove(name, folder, at) result(e)
        character(*), intent(in) :: name
        logical, intent(in) :: folder
        type(folder_t), intent(in), optional :: at
        e = MISSING
    end function host_remove

    integer(c_int) function host_set_handle_permissions(handle, permissions) result(e)
        integer(int64), intent(in) :: handle
        integer, intent(in) :: permissions
        e = MISSING
    end function host_set_handle_permissions

    integer(c_int) function host_sync_disk(folder) result(e)
        type(folder_t), intent(in) :: folder
        e = MISSING
    end function host_sync_disk

    integer(c_int) function host_locks_shared(folder, shared) result(e)
        type(folder_t), intent(in) :: folder
        logical, intent(out) :: shared
        shared = .false.
        e = MISSING
    end function host_locks_shared

    integer(c_int) function host_name_key(name, key) result(e)
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: key
        key = name
        e = MISSING
    end function host_name_key

    integer(c_int) function host_rename(from, to, replace, at, to_at) result(e)
        character(*), intent(in) :: from, to
        logical, intent(in) :: replace
        type(folder_t), intent(in), optional :: at, to_at
        e = MISSING
    end function host_rename

    integer(c_int) function host_link(target, name, at) result(e)
        character(*), intent(in) :: target, name
        type(folder_t), intent(in), optional :: at
        e = MISSING
    end function host_link

    integer(c_int) function host_read_link(name, target, at) result(e)
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: target
        type(folder_t), intent(in), optional :: at
        target = ''
        e = MISSING
    end function host_read_link

    integer(c_int) function host_free_space(folder, bytes, total) result(e)
        type(folder_t), intent(in) :: folder
        integer(int64), intent(out) :: bytes, total
        bytes = 0
        total = 0
        e = MISSING
    end function host_free_space

    logical function host_is_program(name, at)
        character(*), intent(in) :: name
        type(folder_t), intent(in), optional :: at
        host_is_program = .false.
    end function host_is_program

    integer(c_int) function host_resolve(name, whole) result(e)
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: whole
        whole = ''
        e = MISSING
    end function host_resolve
#endif

#endif
#endif
end module fortstd_host_none
