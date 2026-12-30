module fortstd_system
    !! The way to the operating system: files, folders, clock and random bytes.
    !! A name given with a folder `at` starts there, any other name is read as
    !! in an `open` statement. Blanks at the end belong to a name. Folders and
    !! files stay open until they are closed.
    use iso_c_binding, only: c_int, c_char, c_null_char, c_ptr, c_loc, c_f_pointer
    use iso_fortran_env, only: int8, int64
    use fortstd_status
    use fortstd_string, only: string_list_t
    use fortstd_system_types
    use fortstd_host
#ifdef FORTSTD_LINUX
    use fortstd_box_posix, only: box_possible
#endif
    implicit none
    private

    public :: KIND_FILE, KIND_FOLDER, KIND_LINK, KIND_OTHER
    public :: OPEN_READ, OPEN_WRITE, OPEN_READ_WRITE
    public :: MUST_EXIST, CREATE_IF_MISSING, CREATE_OR_EMPTY, MUST_CREATE
    public :: CAN_USE_FILES, CAN_LINK, CAN_SET_PERMISSIONS, CAN_START_PROGRAMS, &
        CAN_MAP_FILES, CAN_USE_THREADS, CAN_SYNC_DISK, CAN_USE_NETWORK, CAN_CONFINE, &
        CAN_USE_TERMINAL
    public :: file_t, file_map_t, folder_t, file_info_t

    public :: system_can, system_cores, system_memory, system_memory_free, system_page_size, system_process_id, &
        system_parent_id, system_user_id, system_is_terminal, system_name, system_set_variable, &
        system_processor, system_catch_stop, system_stop_requested, process_identity
    public :: file_open, file_close, file_read_at, file_read_at_hand, file_write_at, file_read_into, file_write_from, &
        file_map, file_unmap, file_sync, file_resize, file_free_part, file_lock, &
        file_unlock, file_info, file_exists, file_read_all, file_write_all, file_copy, &
        file_set_permissions, file_set_modified, file_remove, file_is_program, file_is_own
    public :: folder_open, folder_close, folder_exists, folder_list, folder_create, folder_remove, &
        folder_remove_tree, folder_sync, folder_free_space, folder_temporary, folder_create_temporary, disk_sync, &
        folder_locks_shared
    public :: name_rename, name_resolve, name_key, link_create, link_read, program_find, program_own, program_open_own
    public :: time_now, time_steady, time_sleep
    public :: random_bytes, random_name

    interface file_info
        module procedure info_of_name, info_of_file
    end interface file_info

    interface file_is_own
        module procedure name_is_own, open_file_is_own
    end interface file_is_own

    interface file_set_permissions
        module procedure set_permissions_of_name, set_permissions_of_file
    end interface file_set_permissions

    integer, parameter :: ORDINARY_FILE = int(o'666'), ORDINARY_FOLDER = int(o'777')
    integer(int64), parameter :: BLOCK = 65536
    integer, parameter :: EXCHANGES = 100    ! of a name while it is opened
    integer(int8), target, save :: nothing(0)

contains

    logical function system_can(ability)
        !! Whether this system offers one of the abilities CAN_...
        integer, intent(in) :: ability
        system_can = host_can(ability)
#ifdef FORTSTD_LINUX
        if (ability == CAN_CONFINE) system_can = box_possible()
#endif
    end function system_can

    pure function system_name() result(name)
        !! linux, macos, windows, web or fortos, blank on every other system.
        character(len=7) :: name
        name = ''
#ifdef FORTSTD_LINUX
        name = 'linux'
#endif
#ifdef FORTSTD_MACOS
        name = 'macos'
#endif
#ifdef FORTSTD_WINDOWS
        name = 'windows'
#endif
#ifdef FORTSTD_WEB
        name = 'web'
#endif
#ifdef FORTSTD_FORTOS
        name = 'fortos'
#endif
    end function system_name

    integer function system_cores()
        !! Those this program may use.
        system_cores = host_cores()
    end function system_cores

    integer(int64) function system_memory()
        !! Bytes of main memory, 0 if unknown.
        system_memory = host_memory()
    end function system_memory

    integer(int64) function system_memory_free()
        !! Bytes that new work can get without others losing theirs, 0 if
        !! unknown. On macOS all main memory.
        system_memory_free = host_memory_free()
    end function system_memory_free

    subroutine system_set_variable(name, value, status)
        !! Sets a variable in the environment of this program, and removes it
        !! without a value. No thread may read or write the environment
        !! meanwhile. Programs get their own with `job%environment`.
        character(*), intent(in) :: name
        character(*), intent(in), optional :: value
        type(status_t), intent(out) :: status
        if (.not. usable(name, 'set variable', status)) return
        if (index(name, '=') > 0) then
            status = status_fail(STD_ERR_ARGUMENT, 'set variable: "=" in the name')
            return
        end if
        if (present(value)) then
            if (index(value, c_null_char) > 0) then
                status = status_fail(STD_ERR_ARGUMENT, 'set variable ' // name // ': NUL in the value')
                return
            end if
        end if
        call report(status, host_variable(name, value), 'set variable', name)
    end subroutine system_set_variable

    integer(int64) function system_page_size()
        system_page_size = host_page_size()
    end function system_page_size

    integer function system_process_id()
        system_process_id = host_process_id()
    end function system_process_id

    integer function system_parent_id()
        !! The program that started this one, 0 on Windows, where it may have
        !! ended and its number may belong to another.
        system_parent_id = host_parent_id()
    end function system_parent_id

    subroutine process_identity(number, identity, status)
        !! A text that differs between two processes with the same number, one
        !! after the other. STD_ERR_NOT_FOUND if none runs. An ended one whose
        !! parent has not asked for the result does not run.
        integer, intent(in) :: number
        character(len=:), allocatable, intent(out) :: identity
        type(status_t), intent(out) :: status
        identity = ''
        if (number <= 0) then
            status = status_fail(STD_ERR_NOT_FOUND, 'identify process: no such number')
            return
        end if
        call report(status, host_process_identity(number, identity), 'identify process')
    end subroutine process_identity

    subroutine system_processor(text, status)
        !! Maker, model and abilities of the processor. Code compiled for the
        !! processor of this computer runs on another with the same text.
        character(len=:), allocatable, intent(out) :: text
        type(status_t), intent(out) :: status
        call report(status, host_processor(text), 'identify processor')
    end subroutine system_processor

    subroutine system_catch_stop(status)
        !! From now on the first polite request to stop, as `program_stop` sends
        !! it, no longer ends this program but is told by
        !! `system_stop_requested`. The second one ends it. On Windows these are the keys and the end of a
        !! console and the manager of services.
        type(status_t), intent(out) :: status
        call report(status, host_catch_stop(), 'catch requests to stop')
    end subroutine system_catch_stop

    logical function system_stop_requested()
        system_stop_requested = host_stop_requested()
    end function system_stop_requested

    integer(int64) function system_user_id()
        !! A number that differs between the users, 0 on systems without one.
        system_user_id = host_user_id()
    end function system_user_id

    logical function system_is_terminal(stream)
        !! Whether standard input (0), output (1) or error (2) is a terminal.
        integer, intent(in) :: stream
        system_is_terminal = host_is_terminal(stream)
    end function system_is_terminal

    ! files

    subroutine file_open(file, name, access, status, creation, permissions, at, follow)
        !! `access` is OPEN_READ, OPEN_WRITE or OPEN_READ_WRITE. `creation` is
        !! MUST_EXIST, if not given. With `follow=.false.` a symbolic link in the
        !! last part of the name is an error, STD_ERR_ARGUMENT.
        type(file_t), intent(out) :: file
        character(*), intent(in) :: name
        integer, intent(in) :: access
        type(status_t), intent(out) :: status
        integer, intent(in), optional :: creation, permissions
        type(folder_t), intent(in), optional :: at
        logical, intent(in), optional :: follow
        integer :: create, mode
        if (.not. usable(name, 'open', status)) return
        create = MUST_EXIST
        if (present(creation)) create = creation
        mode = ORDINARY_FILE
        if (present(permissions)) mode = permissions
        if (present(follow)) then
            ! a file that must be new is never reached through a link
            if (.not. follow .and. create /= MUST_CREATE) then
                call open_itself(file, name, access, create, mode, status, at)
                return
            end if
        end if
        call open_any(file, name, access, create, mode, status, at)
    end subroutine file_open

    subroutine open_any(file, name, access, creation, mode, status, at)
        type(file_t), intent(inout) :: file
        character(*), intent(in) :: name
        integer, intent(in) :: access, creation, mode
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        integer(c_int) :: e
        e = host_open(name, access, creation, mode, file%handle, at)
        if (e /= 0) file%handle = NO_HANDLE
        call report(status, e, 'open', name)
    end subroutine open_any

    subroutine open_itself(file, name, access, creation, mode, status, at)
        !! Whatever is opened must be what the name itself was a moment before.
        type(file_t), intent(inout) :: file
        character(*), intent(in) :: name
        integer, intent(in) :: access, creation, mode
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        type(file_info_t) :: info, opened
        type(status_t) :: closing
        integer :: attempt
        do attempt = 1, EXCHANGES
            call info_of_name(name, info, status, at, follow=.false.)
            if (status%code == STD_ERR_NOT_FOUND .and. creation /= MUST_EXIST) then
                call open_any(file, name, access, MUST_CREATE, mode, status, at)
                if (status%code == STD_ERR_EXISTS) cycle
                return
            end if
            if (.not. status%ok()) return
            if (info%kind == KIND_LINK) then
                status = status_fail(STD_ERR_ARGUMENT, 'open ' // name // ': is a symbolic link')
                return
            end if
            call open_any(file, name, access, MUST_EXIST, mode, status, at)
            if (status%code == STD_ERR_NOT_FOUND) cycle
            if (.not. status%ok()) return
            call info_of_file(file, opened, status)
            if (status%ok() .and. same_file(info, opened)) then
                if (creation == CREATE_OR_EMPTY) call file_resize(file, 0_int64, status)
                if (status%ok()) return
            end if
            call file_close(file, closing)
            if (.not. status%ok()) return
        end do
        status = status_fail(STD_ERR_BUSY, 'open ' // name // ': is exchanged all the time')
    end subroutine open_itself

    pure logical function same_file(a, b)
        type(file_info_t), intent(in) :: a, b
        same_file = a%id == b%id .and. a%device == b%device
    end function same_file

    subroutine file_close(file, status)
        type(file_t), intent(inout) :: file
        type(status_t), intent(out) :: status
        if (file%handle == NO_HANDLE) return
        call report(status, host_close(file%handle), 'close')
        file%handle = NO_HANDLE
    end subroutine file_close

    subroutine file_read_at(file, offset, buffer, n, got, status)
        !! Up to `n` bytes from the byte `offset` on, counted from 0. `got` is
        !! less than `n` only at the end of the file.
        type(file_t), intent(in) :: file
        integer(int64), intent(in) :: offset, n
        character(kind=c_char), intent(inout) :: buffer(*)
        integer(int64), intent(out) :: got
        type(status_t), intent(out) :: status
        integer(int64) :: part
        integer(c_int) :: e
        got = 0
        e = 0
        do while (got < n)
            e = host_read(file%handle, offset + got, buffer(got + 1:n), n - got, part)
            if (e /= 0 .or. part == 0) exit
            got = got + part
        end do
        call report(status, e, 'read')
    end subroutine file_read_at

    subroutine file_read_at_hand(file, offset, buffer, n, got, is_at_hand, status)
        !! `file_read_at` that does not wait for the disk. Without `is_at_hand`
        !! some of it is not in memory, and `file_read_at` brings it there. For
        !! a thread that has a lock for which others wait. Where the system
        !! does not tell, it may wait nevertheless.
        type(file_t), intent(in) :: file
        integer(int64), intent(in) :: offset, n
        character(kind=c_char), intent(inout) :: buffer(*)
        integer(int64), intent(out) :: got
        logical, intent(out) :: is_at_hand
        type(status_t), intent(out) :: status
        integer(int64) :: part
        integer(c_int) :: e
        got = 0
        e = 0
        is_at_hand = .true.
        do while (got < n)
            e = host_read_at_hand(file%handle, offset + got, buffer(got + 1:n), n - got, part, is_at_hand)
            if (e /= 0 .or. .not. is_at_hand .or. part == 0) exit
            got = got + part
        end do
        call report(status, e, 'read')
    end subroutine file_read_at_hand

    subroutine file_read_into(file, offset, buffer, n, got, status)
        !! `file_read_at` into the memory of any variable, for example c_loc(field).
        type(file_t), intent(in) :: file
        integer(int64), intent(in) :: offset, n
        type(c_ptr), intent(in) :: buffer
        integer(int64), intent(out) :: got
        type(status_t), intent(out) :: status
        character(kind=c_char), pointer :: bytes(:)
        got = 0
        if (n <= 0) return
        call c_f_pointer(buffer, bytes, [n])
        call file_read_at(file, offset, bytes, n, got, status)
    end subroutine file_read_into

    subroutine file_write_at(file, offset, buffer, n, status)
        type(file_t), intent(in) :: file
        integer(int64), intent(in) :: offset, n
        character(kind=c_char), intent(in) :: buffer(*)
        type(status_t), intent(out) :: status
        integer(int64) :: done, part
        integer(c_int) :: e
        done = 0
        e = 0
        do while (done < n)
            e = host_write(file%handle, offset + done, buffer(done + 1:n), n - done, part)
            if (e /= 0) exit
            done = done + part
        end do
        call report(status, e, 'write')
    end subroutine file_write_at

    subroutine file_write_from(file, offset, buffer, n, status)
        !! `file_write_at` from the memory of any variable.
        type(file_t), intent(in) :: file
        integer(int64), intent(in) :: offset, n
        type(c_ptr), intent(in) :: buffer
        type(status_t), intent(out) :: status
        character(kind=c_char), pointer :: bytes(:)
        if (n <= 0) return
        call c_f_pointer(buffer, bytes, [n])
        call file_write_at(file, offset, bytes, n, status)
    end subroutine file_write_from

    subroutine file_map(file, map, status)
        !! The whole content as memory, which the system reads when it is used.
        !! It stays after the file is closed, until `file_unmap`. The program
        !! ends if it touches bytes that another one has cut off meanwhile.
        type(file_t), intent(in) :: file
        type(file_map_t), intent(out) :: map
        type(status_t), intent(out) :: status
        type(file_info_t) :: info
        type(c_ptr) :: address
        call file_info(file, info, status)
        if (.not. status%ok()) return
        if (info%kind /= KIND_FILE) then
            status = status_fail(STD_ERR_ARGUMENT, 'map: not a file')
            return
        end if
        map%bytes => nothing                 ! no system maps zero bytes
        if (info%size == 0) return
        call report(status, host_map(file%handle, info%size, address), 'map')
        nullify (map%bytes)
        if (status%ok()) call c_f_pointer(address, map%bytes, [info%size])
    end subroutine file_map

    subroutine file_unmap(map, status)
        !! Nothing may point to the bytes any more.
        type(file_map_t), intent(inout) :: map
        type(status_t), intent(out) :: status
        if (.not. associated(map%bytes)) return
        if (size(map%bytes) > 0) &
            call report(status, host_unmap(c_loc(map%bytes), size(map%bytes, kind=int64)), 'unmap')
        nullify (map%bytes)
    end subroutine file_unmap

    subroutine file_sync(file, status)
        !! Returns when the content has been handed to the disk.
        type(file_t), intent(in) :: file
        type(status_t), intent(out) :: status
        call report(status, host_sync(file%handle), 'make permanent')
    end subroutine file_sync

    subroutine file_resize(file, size, status)
        type(file_t), intent(in) :: file
        integer(int64), intent(in) :: size
        type(status_t), intent(out) :: status
        call report(status, host_resize(file%handle, size), 'change size')
    end subroutine file_resize

    subroutine file_free_part(file, offset, length, status)
        !! The bytes read as zeros and occupy no room on the disk, and the size
        !! stays. Both numbers are multiples of 4096. Without support by the
        !! system or its file system it fails and the content stays.
        type(file_t), intent(in) :: file
        integer(int64), intent(in) :: offset, length
        type(status_t), intent(out) :: status
        call report(status, host_free_part(file%handle, offset, length), 'free a part')
    end subroutine file_free_part

    subroutine file_lock(file, status, shared, wait)
        !! An advisory lock that every program must ask for. Without `wait` the
        !! status is STD_ERR_BUSY if another holds it. Closing the file ends it.
        type(file_t), intent(in) :: file
        type(status_t), intent(out) :: status
        logical, intent(in), optional :: shared, wait
        logical :: exclusive, waits
        exclusive = .true.
        if (present(shared)) exclusive = .not. shared
        waits = .true.
        if (present(wait)) waits = wait
        call report(status, host_lock(file%handle, exclusive, waits), 'lock')
    end subroutine file_lock

    subroutine file_unlock(file, status)
        type(file_t), intent(in) :: file
        type(status_t), intent(out) :: status
        call report(status, host_unlock(file%handle), 'unlock')
    end subroutine file_unlock

    subroutine info_of_name(name, info, status, at, follow)
        !! With `follow=.false.` a symbolic link itself is described.
        character(*), intent(in) :: name
        type(file_info_t), intent(out) :: info
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        logical, intent(in), optional :: follow
        logical :: follows
        if (.not. usable(name, 'look at', status)) return
        follows = .true.
        if (present(follow)) follows = follow
        call report(status, host_info(name, follows, info, at), 'look at', name)
    end subroutine info_of_name

    subroutine info_of_file(file, info, status)
        type(file_t), intent(in) :: file
        type(file_info_t), intent(out) :: info
        type(status_t), intent(out) :: status
        call report(status, host_handle_info(file%handle, info), 'look at open file')
    end subroutine info_of_file

    logical function file_exists(name, at)
        !! Whether `name` is there and is not a folder.
        character(*), intent(in) :: name
        type(folder_t), intent(in), optional :: at
        type(file_info_t) :: info
        type(status_t) :: status
        call info_of_name(name, info, status, at)
        file_exists = status%ok() .and. info%kind /= KIND_FOLDER
    end function file_exists

    subroutine file_read_all(name, text, status, at)
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: text
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        type(file_t) :: file
        type(file_info_t) :: info
        type(status_t) :: closing
        character(len=:), allocatable :: grown
        integer(int64) :: n, got, room
        text = ''
        call file_open(file, name, OPEN_READ, status, at=at)
        if (.not. status%ok()) return
        call info_of_file(file, info, status)
        if (status%ok() .and. info%kind == KIND_FOLDER) &
            status = status_fail(STD_ERR_ARGUMENT, 'read ' // name // ': is a folder')
        if (status%ok()) then
            ! one byte more shows the end at once, and files of the kernel say 0
            room = info%size + 1
            if (info%size == 0) room = BLOCK
            allocate (character(len=room) :: grown)
            n = 0
            do
                call file_read_at(file, n, grown(n + 1:), room - n, got, status)
                n = n + got
                if (.not. status%ok() .or. n < room) exit
                text = grown
                deallocate (grown)
                room = 2 * room
                allocate (character(len=room) :: grown)
                grown(1:n) = text
            end do
            if (status%ok()) then
                text = grown(1:n)
            else
                text = ''
            end if
        end if
        call file_close(file, closing)
    end subroutine file_read_all

    subroutine file_write_all(name, text, status, at, permissions, permanent)
        !! Replaces the file in one step: a reader and a crash of the program
        !! find the old or the new content. A symbolic link leads to the file
        !! that is replaced. Permissions of an existing file are kept, if none
        !! are given. With `permanent` this also holds for a power failure, and
        !! the new content is on the disk at the end.
        character(*), intent(in) :: name, text
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        integer, intent(in), optional :: permissions
        logical, intent(in), optional :: permanent
        character(len=:), allocatable :: whole, temporary
        type(file_t) :: file
        type(file_info_t) :: info
        type(status_t) :: other
        logical :: syncs, keeps
        integer :: mode
        syncs = .false.
        if (present(permanent)) syncs = permanent
        call follow_links(name, whole, status, at)
        if (.not. status%ok()) return
        mode = ORDINARY_FILE
        if (present(permissions)) mode = permissions
        keeps = .false.
        call info_of_name(whole, info, other, at)
        if (other%ok()) then
            if (info%kind == KIND_FOLDER) then
                status = status_fail(STD_ERR_ARGUMENT, 'write ' // name // ': is a folder')
                return
            end if
            if (info%kind == KIND_OTHER) then
                ! a device or pipe is written to, not replaced
                call file_open(file, whole, OPEN_WRITE, status, at=at)
                if (.not. status%ok()) return
                call file_write_at(file, 0_int64, text, len(text, int64), status)
                call file_close(file, other)
                if (status%ok()) status = other
                return
            end if
            keeps = .not. present(permissions)
        end if
        call random_name(temporary, status)
        if (.not. status%ok()) return
        temporary = whole // '.tmp-' // temporary
        call file_open(file, temporary, OPEN_WRITE, status, MUST_CREATE, mode, at)
        if (.not. status%ok()) return
        call file_write_at(file, 0_int64, text, len(text, int64), status)
        if (status%ok() .and. keeps) call file_set_permissions(file, info%permissions, status)
        if (status%ok() .and. syncs) call file_sync(file, status)
        call file_close(file, other)
        if (status%ok()) status = other
        if (status%ok()) call name_rename(temporary, whole, status, at, at)
        if (.not. status%ok()) then
            call file_remove(temporary, other, at)
            return
        end if
        if (syncs) call sync_parent(whole, status, at)
    end subroutine file_write_all

    subroutine follow_links(name, whole, status, at)
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: whole
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        character(len=:), allocatable :: target
        type(file_info_t) :: info
        type(status_t) :: found
        integer :: step
        whole = name
        if (.not. usable(name, 'write', status)) return
        do step = 1, 40
            call info_of_name(whole, info, found, at, follow=.false.)
            if (.not. found%ok()) return
            if (info%kind /= KIND_LINK) return
            call link_read(whole, target, status, at)
            if (.not. status%ok()) return
            if (scan(target(1:min(1, len(target))), '/\') == 0 .and. index(target, ':') /= 2) &
                target = whole(1:parent_end(whole)) // target
            whole = target
        end do
        status = status_fail(STD_ERR_IO, 'write ' // name // ': too many symbolic links')
    end subroutine follow_links

    ! gfortran keeps the length of a function result of deferred length in static
    ! memory (GCC bug 113797), so threads must not call such a function.

    pure integer function parent_end(name) result(k)
        !! Where the last separator stands, 0 without one.
        character(*), intent(in) :: name
#ifdef FORTSTD_WINDOWS
        k = scan(name, '/\', back=.true.)
#else
        k = index(name, '/', back=.true.)
#endif
    end function parent_end

    subroutine sync_parent(name, status, at)
        character(*), intent(in) :: name
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        character(len=:), allocatable :: above
        above = name(1:parent_end(name))
        if (len(above) == 0) above = '.'
        call folder_sync(above, status, at)
    end subroutine sync_parent

    subroutine file_copy(from, to, status, at, to_at, permissions, permanent, share, shared)
        !! Content and, if none are given, permissions. The new file appears only
        !! when complete. With `share` both files use the same blocks of the disk
        !! until one of them is written, if the file system can do that, and
        !! `shared` tells whether it did. macOS reports this as a change of `from`
        !! to those who watch it.
        character(*), intent(in) :: from, to
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at, to_at
        integer, intent(in), optional :: permissions
        logical, intent(in), optional :: permanent, share
        logical, intent(out), optional :: shared
        character(len=:), allocatable :: buffer, temporary
        type(file_t) :: source, target
        logical :: done, syncs
        integer :: mode
        type(file_info_t) :: info
        type(status_t) :: other
        integer(int64) :: n, got
        done = .false.
        syncs = .false.
        if (present(permanent)) syncs = permanent
        if (present(shared)) shared = .false.
        call file_open(source, from, OPEN_READ, status, at=at)
        if (.not. status%ok()) return
        call info_of_file(source, info, status)
        if (status%ok() .and. info%kind == KIND_FOLDER) &
            status = status_fail(STD_ERR_ARGUMENT, 'copy ' // from // ': is a folder')
        if (status%ok()) call random_name(temporary, status)
        if (status%ok()) then
            temporary = to // '.tmp-' // temporary
            if (present(share)) then
                if (share) done = host_share(source%handle, temporary, to_at) == 0
            end if
            if (done) then
                call file_open(target, temporary, OPEN_READ, status, at=to_at)
            else
                call file_open(target, temporary, OPEN_WRITE, status, MUST_CREATE, int(o'600'), to_at)
            end if
        end if
        if (.not. status%ok()) then
            call file_close(source, other)
            return
        end if
        allocate (character(len=min(16 * BLOCK, max(BLOCK, info%size + 1))) :: buffer)
        n = 0
        do while (.not. done)
            call file_read_at(source, n, buffer, len(buffer, int64), got, status)
            if (.not. status%ok() .or. got == 0) exit
            call file_write_at(target, n, buffer, got, status)
            if (.not. status%ok()) exit
            n = n + got
        end do
        call file_close(source, other)
        mode = info%permissions
        if (present(permissions)) mode = permissions
        if (status%ok()) call file_set_permissions(target, mode, status)
        if (status%ok() .and. syncs) call file_sync(target, status)
        call file_close(target, other)
        if (status%ok()) status = other
        if (status%ok()) call name_rename(temporary, to, status, to_at, to_at)
        if (.not. status%ok()) then
            call file_remove(temporary, other, to_at)
            return
        end if
        if (present(shared)) shared = done
        if (syncs) call sync_parent(to, status, to_at)
    end subroutine file_copy

    subroutine set_permissions_of_name(name, permissions, status, at)
        !! POSIX bits, for example int(o'644'). Windows keeps only whether anyone
        !! may write.
        character(*), intent(in) :: name
        integer, intent(in) :: permissions
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        if (.not. usable(name, 'set permissions of', status)) return
        call report(status, host_set_permissions(name, permissions, at), 'set permissions of', name)
    end subroutine set_permissions_of_name

    subroutine set_permissions_of_file(file, permissions, status)
        !! On Windows the file must be open for writing.
        type(file_t), intent(in) :: file
        integer, intent(in) :: permissions
        type(status_t), intent(out) :: status
        call report(status, host_set_handle_permissions(file%handle, permissions), 'set permissions')
    end subroutine set_permissions_of_file

    subroutine file_set_modified(name, time, status, at)
        !! `time` as from `time_now`.
        character(*), intent(in) :: name
        integer(int64), intent(in) :: time
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        if (.not. usable(name, 'set time of', status)) return
        call report(status, host_set_modified(name, time, at), 'set time of', name)
    end subroutine file_set_modified

    subroutine file_remove(name, status, at)
        !! A symbolic link is removed itself.
        character(*), intent(in) :: name
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        if (.not. usable(name, 'remove', status)) return
        call report(status, host_remove(name, .false., at), 'remove', name)
    end subroutine file_remove

    logical function file_is_program(name, at)
        !! Whether this user can start the file.
        character(*), intent(in) :: name
        type(folder_t), intent(in), optional :: at
        type(status_t) :: status
        file_is_program = usable(name, 'look at', status)
        if (file_is_program) file_is_program = host_is_program(name, at)
    end function file_is_program

    logical function name_is_own(name, at, alone)
        !! Whether the file or folder belongs to this user. With `alone` also
        !! whether nobody else may use it, apart from administrators. A symbolic
        !! link is never the user's own.
        character(*), intent(in) :: name
        type(folder_t), intent(in), optional :: at
        logical, intent(in), optional :: alone
        type(file_info_t) :: info
        type(status_t) :: status
        logical :: only
        only = .false.
        if (present(alone)) only = alone
        call info_of_name(name, info, status, at, follow=.false.)
        name_is_own = status%ok() .and. info%kind /= KIND_LINK
        if (name_is_own) name_is_own = host_is_own(name, info, only, at)
    end function name_is_own

    logical function open_file_is_own(file, alone)
        type(file_t), intent(in) :: file
        logical, intent(in), optional :: alone
        type(file_info_t) :: info
        type(status_t) :: status
        logical :: only
        only = .false.
        if (present(alone)) only = alone
        call info_of_file(file, info, status)
        open_file_is_own = status%ok()
        if (open_file_is_own) open_file_is_own = host_handle_is_own(file%handle, info, only)
    end function open_file_is_own

    subroutine program_own(path, status)
        !! The file of this program, without symbolic links.
        character(len=:), allocatable, intent(out) :: path
        type(status_t), intent(out) :: status
        call report(status, host_own_program(path), 'own program')
    end subroutine program_own

    subroutine program_open_own(file, status)
        !! The file that this program runs from, for reading. Its name may lead
        !! to another file by now. That is found on Linux through the system, and
        !! elsewhere the status is STD_ERR_NOT_FOUND. Windows keeps the file.
        type(file_t), intent(out) :: file
        type(status_t), intent(out) :: status
        integer(c_int) :: e
        e = host_open_own(file%handle)
        if (e /= 0) file%handle = NO_HANDLE
        call report(status, e, 'open own program')
    end subroutine program_open_own

    subroutine program_find(command, path, status)
        !! The file that a shell would start for `command`: the name itself if it
        !! contains a folder, else the first match in the folders of the variable
        !! PATH. Windows also finds it with ".exe" added.
        character(*), intent(in) :: command
        character(len=:), allocatable, intent(out) :: path
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: folders
        integer :: first, last, n
#ifdef FORTSTD_WINDOWS
        character(*), parameter :: SEPARATOR = ';', IN_A_FOLDER = '/\:'
#else
        character(*), parameter :: SEPARATOR = ':', IN_A_FOLDER = '/'
#endif
        path = ''
        if (.not. usable(command, 'find program', status)) return
        if (scan(command, IN_A_FOLDER) > 0) then
            call take(command)
#ifdef FORTSTD_FORTOS
        else
            path = command              ! the kernel knows its programs by name and says at the start if it has none
#else
        else
            call get_environment_variable('PATH', length=n)
            allocate (character(len=n) :: folders)
            if (n > 0) call get_environment_variable('PATH', folders)
            first = 1
            if (n == 0) first = 2       ! no PATH does not mean the current folder
            do while (first <= n + 1 .and. len(path) == 0)
                last = index(folders(first:), SEPARATOR) + first - 2
                if (last < first - 1) last = n
                if (last < first) then
                    call take('./' // command)
                else
                    call take(folders(first:last) // '/' // command)
                end if
                first = last + 2
            end do
#endif
        end if
        if (len(path) == 0) status = status_fail(STD_ERR_NOT_FOUND, 'find program ' // command // ': not found')

    contains

        subroutine take(name)
            character(*), intent(in) :: name
            if (file_is_program(name)) then
                path = name
#ifdef FORTSTD_WINDOWS
            else if (file_is_program(name // '.exe')) then
                path = name // '.exe'
#endif
            end if
        end subroutine take

    end subroutine program_find

    ! folders

    subroutine folder_open(folder, name, status, at, follow)
        !! With `follow=.false.` a symbolic link in the last part of the name is
        !! an error, STD_ERR_ARGUMENT.
        type(folder_t), intent(out) :: folder
        character(*), intent(in) :: name
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        logical, intent(in), optional :: follow
        type(file_info_t) :: info, opened
        type(status_t) :: closing
        integer(c_int) :: e
        logical :: follows
        if (.not. usable(name, 'open folder', status)) return
        follows = .true.
        if (present(follow)) follows = follow
        if (.not. follows) then
            call info_of_name(name, info, status, at, follow=.false.)
            if (.not. status%ok()) return
            if (info%kind == KIND_LINK) then
                status = status_fail(STD_ERR_ARGUMENT, 'open folder ' // name // ': is a symbolic link')
                return
            end if
        end if
        e = host_open_folder(name, folder, at)
        if (e /= 0) folder%handle = NO_HANDLE
        call report(status, e, 'open folder', name)
        if (follows .or. .not. status%ok()) return
        call report(status, host_handle_info(folder%handle, opened), 'look at', name)
        if (status%ok() .and. .not. same_file(info, opened)) &
            status = status_fail(STD_ERR_BUSY, 'open folder ' // name // ': was exchanged meanwhile')
        if (.not. status%ok()) call folder_close(folder, closing)
    end subroutine folder_open

    subroutine folder_close(folder, status)
        type(folder_t), intent(inout) :: folder
        type(status_t), intent(out) :: status
        if (folder%handle == NO_HANDLE) return
        call report(status, host_close(folder%handle), 'close folder')
        folder%handle = NO_HANDLE
    end subroutine folder_close

    logical function folder_exists(name, at)
        character(*), intent(in) :: name
        type(folder_t), intent(in), optional :: at
        type(file_info_t) :: info
        type(status_t) :: status
        call info_of_name(name, info, status, at)
        folder_exists = status%ok() .and. info%kind == KIND_FOLDER
    end function folder_exists

    subroutine folder_list(name, names, kinds, status, at)
        !! The entries in no particular order, without "." and "..", and the
        !! kind KIND_... of each in `kinds(1:names%n)`.
        character(*), intent(in) :: name
        type(string_list_t), intent(out) :: names
        integer, allocatable, intent(out) :: kinds(:)
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        type(folder_t) :: folder
        type(status_t) :: closing
        call folder_open(folder, name, status, at)
        if (.not. status%ok()) then
            allocate (kinds(0))
            return
        end if
        call report(status, host_list(folder, names, kinds), 'list', name)
        call folder_close(folder, closing)
    end subroutine folder_list

    recursive subroutine folder_create(name, status, at, permissions, parents)
        !! With `parents=.true.` the folders above are created too if they are
        !! missing, and a folder that is already there is no error. Without it
        !! both are errors.
        character(*), intent(in) :: name
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        integer, intent(in), optional :: permissions
        logical, intent(in), optional :: parents
        integer :: mode, above
        logical :: all
        if (.not. usable(name, 'create folder', status)) return
        mode = ORDINARY_FOLDER
        if (present(permissions)) mode = permissions
        all = .false.
        if (present(parents)) all = parents
        call report(status, host_create_folder(name, mode, at), 'create folder', name)
        if (status%ok() .or. .not. all) return
        ! the system may refuse for another reason, for example on a disk that is
        ! read-only, although the folder is there
        if (folder_exists(name, at)) then
            status = status_t()
            return
        end if
        if (status%code /= STD_ERR_NOT_FOUND) return
        above = parent_end(name(1:last_letter(name)))
        above = last_letter(name(1:above))
        if (above == 0) return
        call folder_create(name(1:above), status, at, permissions, .true.)
        if (.not. status%ok()) return
        call report(status, host_create_folder(name, mode, at), 'create folder', name)
        if (status%code == STD_ERR_EXISTS) then     ! another program was faster
            if (folder_exists(name, at)) status = status_t()
        end if
    end subroutine folder_create

    pure integer function last_letter(name) result(n)
        !! The length without separators at the end, but at least 1 of 1.
        character(*), intent(in) :: name
        n = len(name)
        do while (n > 1)
#ifdef FORTSTD_WINDOWS
            if (scan(name(n:n), '/\') == 0) exit
#else
            if (name(n:n) /= '/') exit
#endif
            n = n - 1
        end do
    end function last_letter

    subroutine folder_remove(name, status, at)
        !! An empty folder.
        character(*), intent(in) :: name
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        if (.not. usable(name, 'remove folder', status)) return
        call report(status, host_remove(name, .true., at), 'remove folder', name)
    end subroutine folder_remove

    recursive subroutine folder_remove_tree(name, status, at)
        !! The name with everything below it. Symbolic links are removed, not
        !! followed. A name that does not exist is no error.
        character(*), intent(in) :: name
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        integer, parameter :: ATTEMPTS = 10
        type(folder_t) :: folder
        type(string_list_t) :: names
        type(status_t) :: other
        type(file_info_t) :: info, opened
        integer, allocatable :: kinds(:)
        integer :: k, attempt
        call info_of_name(name, info, status, at, follow=.false.)
        if (status%code == STD_ERR_NOT_FOUND .and. len(name) > 0) then
            status = status_t()
            return
        end if
        if (.not. status%ok()) return
        if (info%kind /= KIND_FOLDER) then
            call file_remove(name, status, at)
            if (status%code == STD_ERR_NOT_FOUND) status = status_t()
            return
        end if
        ! entries of a folder that its owner may not write cannot be removed
        if (system_can(CAN_SET_PERMISSIONS) .and. iand(info%permissions, int(o'700')) /= int(o'700')) &
            call file_set_permissions(name, ior(info%permissions, int(o'700')), other, at)
        call folder_open(folder, name, status, at)
        if (.not. status%ok()) return
        call report(status, host_handle_info(folder%handle, opened), 'look at', name)
        if (status%ok() .and. .not. same_file(opened, info)) &
            status = status_fail(STD_ERR_BUSY, 'remove ' // name // ': was exchanged meanwhile')
        if (.not. status%ok()) then
            call folder_close(folder, other)
            return
        end if
        ! Network file systems show a removed entry for a moment or keep it until
        ! it is closed, and Windows while a virus scanner holds it.
        do attempt = 1, ATTEMPTS
            call report(status, host_list(folder, names, kinds), 'list', name)
            do k = 1, names%n
                if (.not. status%ok()) exit
                if (kinds(k) == KIND_FOLDER) then
                    call folder_remove_tree(names%items(k)%s, status, folder)
                else
                    call file_remove(names%items(k)%s, status, folder)
                    if (status%code == STD_ERR_NOT_FOUND) status = status_t()
                end if
            end do
            if (status%ok() .and. names%n == 0) exit
            if (.not. status%ok() .and. status%code /= STD_ERR_BUSY) exit
            if (attempt > 1) call time_sleep(1000000_int64 * 2_int64**attempt)
        end do
        call folder_close(folder, other)
        if (.not. status%ok()) return
        call folder_remove(name, status, at)
        if (status%code == STD_ERR_NOT_FOUND) status = status_t()
    end subroutine folder_remove_tree

    subroutine folder_sync(name, status, at)
        !! Makes new, renamed and removed names in the folder permanent.
        character(*), intent(in) :: name
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        type(folder_t) :: folder
        type(status_t) :: closing
        call folder_open(folder, name, status, at)
        if (.not. status%ok()) return
        call report(status, host_sync(folder%handle), 'make permanent', name)
        call folder_close(folder, closing)
    end subroutine folder_sync

    subroutine disk_sync(name, status, at)
        !! Makes everything permanent that was written so far to the disk of the
        !! folder, by any program. For many files this is much faster than one
        !! after another. STD_ERR_UNSUPPORTED without the ability CAN_SYNC_DISK.
        character(*), intent(in) :: name
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        type(folder_t) :: folder
        type(status_t) :: closing
        call folder_open(folder, name, status, at)
        if (.not. status%ok()) return
        call report(status, host_sync_disk(folder), 'make the disk permanent', name)
        call folder_close(folder, closing)
    end subroutine disk_sync

    subroutine folder_locks_shared(name, shared, status, at)
        !! Whether a lock on a file in the folder also holds for programs on
        !! other computers that use the same folder over the network.
        character(*), intent(in) :: name
        logical, intent(out) :: shared
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        type(folder_t) :: folder
        type(status_t) :: closing
        shared = .false.
        call folder_open(folder, name, status, at)
        if (.not. status%ok()) return
        call report(status, host_locks_shared(folder, shared), 'ask about locks', name)
        call folder_close(folder, closing)
    end subroutine folder_locks_shared

    subroutine folder_free_space(name, bytes, status, at, total)
        !! Bytes that this user can still write on the disk of the folder, and the
        !! size of that disk.
        character(*), intent(in) :: name
        integer(int64), intent(out) :: bytes
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        integer(int64), intent(out), optional :: total
        type(folder_t) :: folder
        type(status_t) :: closing
        integer(int64) :: size
        bytes = 0
        if (present(total)) total = 0
        call folder_open(folder, name, status, at)
        if (.not. status%ok()) return
        call report(status, host_free_space(folder, bytes, size), 'free space of', name)
        if (present(total)) total = size
        call folder_close(folder, closing)
    end subroutine folder_free_space

    subroutine folder_temporary(path)
        !! The folder that the system names for temporary files.
        character(len=:), allocatable, intent(out) :: path
#ifdef FORTSTD_FORTOS
        type(status_t) :: status
        call host_temporary_folder(path)
        call folder_create(path, status, parents=.true.)            ! a new store has no folder for them
#else
        call host_temporary_folder(path)
#endif
    end subroutine folder_temporary

    subroutine folder_create_temporary(prefix, path, status)
        !! A new folder for this user alone, `path` is its full name.
        character(*), intent(in) :: prefix
        character(len=:), allocatable, intent(out) :: path
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: suffix
        path = ''
        call random_name(suffix, status)
        if (.not. status%ok()) return
        call folder_temporary(path)
        path = path // '/' // prefix // suffix
        call folder_create(path, status, permissions=int(o'700'))
    end subroutine folder_create_temporary

    ! names

    subroutine name_rename(from, to, status, at, to_at, replace)
        !! In one step. With `replace=.false.` the status is STD_ERR_EXISTS if
        !! `to` is there.
        character(*), intent(in) :: from, to
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at, to_at
        logical, intent(in), optional :: replace
        logical :: replaces
        if (.not. usable(from, 'rename', status)) return
        if (.not. usable(to, 'rename', status)) return
        replaces = .true.
        if (present(replace)) replaces = replace
        call report(status, host_rename(from, to, replaces, at, to_at), 'rename', from // ' to ' // to)
    end subroutine name_rename

    subroutine name_key(name, key, status)
        !! Two entries of one folder with equal keys are the same file on the
        !! usual disks of this system, for example "a" and "A" on macOS and
        !! Windows. `name` has no separators. STD_ERR_ARGUMENT if the system does
        !! not take such a name.
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: key
        type(status_t), intent(out) :: status
        key = ''
        if (.not. usable(name, 'compare', status)) return
        call report(status, host_name_key(name, key), 'compare', name)
    end subroutine name_key

    subroutine name_resolve(name, whole, status)
        !! The absolute name without symbolic links, "." and "..". The name "."
        !! gives the folder that the program was started in.
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: whole
        type(status_t), intent(out) :: status
        whole = ''
        if (.not. usable(name, 'resolve', status)) return
        call report(status, host_resolve(name, whole), 'resolve', name)
    end subroutine name_resolve

    subroutine link_create(target, name, status, at)
        !! A symbolic link `name` that contains `target`.
        character(*), intent(in) :: target, name
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        if (.not. usable(target, 'link', status)) return
        if (.not. usable(name, 'link', status)) return
        call report(status, host_link(target, name, at), 'link', name)
    end subroutine link_create

    subroutine link_read(name, target, status, at)
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: target
        type(status_t), intent(out) :: status
        type(folder_t), intent(in), optional :: at
        target = ''
        if (.not. usable(name, 'read link', status)) return
        call report(status, host_read_link(name, target, at), 'read link', name)
    end subroutine link_read

    ! time and chance

    integer(int64) function time_now()
        !! Nanoseconds since 1970, UTC. The user can set this clock.
        time_now = host_time(.false.)
    end function time_now

    integer(int64) function time_steady()
        !! Nanoseconds from an arbitrary start, for differences only.
        time_steady = host_time(.true.)
    end function time_steady

    subroutine time_sleep(time)
        !! At least `time` nanoseconds.
        integer(int64), intent(in) :: time
        if (time > 0) call host_sleep(time)
    end subroutine time_sleep

    subroutine random_bytes(buffer, n, status)
        !! Bytes that nobody can predict, fit for keys.
        character(kind=c_char), intent(inout) :: buffer(*)
        integer(int64), intent(in) :: n
        type(status_t), intent(out) :: status
        call report(status, host_random(buffer, n), 'random bytes')
    end subroutine random_bytes

    subroutine random_name(name, status)
        !! 16 random hexadecimal digits.
        character(len=:), allocatable, intent(out) :: name
        type(status_t), intent(out) :: status
        character(*), parameter :: DIGITS = '0123456789abcdef'
        character(len=8) :: bytes
        integer :: k, b
        allocate (character(len=16) :: name)
        name = repeat('0', 16)
        call random_bytes(bytes, 8_int64, status)
        if (.not. status%ok()) return
        do k = 1, 8
            b = iachar(bytes(k:k))
            name(2 * k - 1:2 * k - 1) = DIGITS(b / 16 + 1:b / 16 + 1)
            name(2 * k:2 * k) = DIGITS(modulo(b, 16) + 1:modulo(b, 16) + 1)
        end do
    end subroutine random_name

end module fortstd_system
