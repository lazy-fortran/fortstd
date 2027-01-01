module fortstd_files_fortos
#ifdef FORTSTD_FORTOS
    !! Files and folders in the store of FortOS, by requests with paths
    !! (store/requests.f90 there). What was read under a hash never changes, so
    !! an open file is the content that it had when it was opened. A changed
    !! file is written whole when it is closed or made permanent, in one step.
    use iso_c_binding, only: c_int, c_char, c_loc, c_ptr, c_null_ptr, c_associated
    use iso_fortran_env, only: int64
    use fortstd_string, only: string_list_t
    use fortstd_system_types
    use fortstd_store_fortos, only: store_ask, store_memory, view_memory, forget_view, HEAD_LENGTH
    use fortstd_wait_fortos, only: sleep_fortos
    implicit none
    private

    public :: is_stored, memory_of_stored
    public :: host_open, host_read, host_read_at_hand, host_write, host_map, host_unmap, host_sync, host_resize, host_free_part, host_lock, &
        host_unlock, host_info, host_handle_info, host_set_permissions, host_set_modified, &
        host_open_folder, host_create_folder, host_list, host_remove, host_rename, host_link, &
        host_read_link, host_free_space, host_set_handle_permissions, host_sync_disk, &
        host_locks_shared, host_name_key, host_resolve, host_is_program, close_stored

    ! As in Linux
    integer(c_int), parameter :: MISSING = 1, NOT_FOUND = 2, NO_SUCH_HANDLE = 9, IN_USE = 16, IS_THERE = 17, &
        NO_FOLDER = 20, IS_A_FOLDER = 21, INVALID = 22, NO_ROOM = 28, NOT_EMPTY = 39

    ! Requests, and where their numbers stand in the head
    integer, parameter :: HASH_OF_VALUE = 3, CLAIM = 8, RELEASE = 9, FIND_PATH = 12, READ_CONTENT = 13, &
        LIST_PATH = 14, SHARE_CONTENT = 16, PUT_WHOLE = 21, BEGIN_VALUE = 22, ADD_PART = 23, FINISH_VALUE = 24, CHANGE_PATH = 32
    integer, parameter :: AT_OPERATION = 2, AT_ROOM = 6, AT_EPOCH = 9, AT_FIRST = 10
    integer(int64), parameter :: IS_DONE = 1, WAS_IN_USE = 2
    integer(int64), parameter :: PART = 1048576, SMALL = 72         ! bytes in one message and in an entry itself
    integer(int64), parameter :: LEAST_SHARED = 65536               ! a smaller content is read sooner than shared
    integer, parameter :: USUAL_LIST = 1048576, LARGEST_LIST = 16777216
    integer, parameter :: FORMAT_BITS = 61440, FOLDER_MODE = 16384, FILE_MODE = 32768, LINK_MODE = 40960
    integer(int64), parameter :: TICK = 10000000_int64
    integer, parameter :: PATIENCE = 500                            ! ticks until another program has ended its change

    type :: entry_t
        integer :: mode = 0                                         ! 0: nothing is there
        integer(int64) :: length = 0, time = 0, hash(4) = 0
        character(len=:), allocatable :: content                    ! of a small one
    end type entry_t

    type :: open_t
        logical :: used = .false., is_changed = .false.
        integer :: access = OPEN_READ
        character(len=:), allocatable :: path
        type(entry_t) :: entry
        ! The whole content once something was written, of which `length` bytes count
        character(len=:), allocatable :: bytes
    end type open_t

    ! Handles of the kernel are small numbers
    integer(int64), parameter :: FIRST_HANDLE = 4096
    type(open_t), allocatable, save :: files(:)
    integer(int64), save :: head(HEAD_LENGTH) = 0

contains

    ! ------ Requests

    integer(c_int) function request(operation, outgoing, incoming, got) result(e)
        !! The numbers of the request stand in `head`, afterwards those of the answer.
        integer, intent(in) :: operation
        character(*), intent(in), target :: outgoing
        character(*), intent(inout), target :: incoming
        integer(int64), intent(out) :: got
        head(AT_OPERATION) = operation
        got = store_ask(head, c_loc(outgoing), len(outgoing, int64), c_loc(incoming), len(incoming, int64))
        e = 0
        if (got < 0 .or. head(AT_OPERATION) /= IS_DONE) e = INVALID
        if (got >= 0 .and. head(AT_OPERATION) == WAS_IN_USE) e = IN_USE
        got = max(got, 0_int64)
    end function request

    integer(c_int) function find(path, follows, entry) result(e)
        !! Nothing there is no error, but mode 0.
        character(*), intent(in) :: path
        logical, intent(in) :: follows
        type(entry_t), intent(out) :: entry
        character(len=SMALL) :: content
        integer(int64) :: got
        entry%content = ''
        head(AT_FIRST) = merge(1, 0, follows)
        e = request(FIND_PATH, path, content, got)
        if (e /= 0) return
        entry%mode = int(head(AT_FIRST))
        entry%length = head(AT_FIRST + 1)
        entry%time = head(AT_FIRST + 2)
        entry%hash = head(AT_FIRST + 3:AT_FIRST + 6)
        entry%content = content(1:got)
    end function find

    integer(c_int) function begin_change() result(e)
        !! Only one program at a time changes files.
        character(len=1) :: nothing
        integer(int64) :: got
        integer :: turn
        do turn = 1, PATIENCE
            e = request(CLAIM, '', nothing, got)
            if (e /= IN_USE) return
            call sleep_fortos(TICK)
        end do
    end function begin_change

    subroutine end_change()
        character(len=1) :: nothing
        integer(int64) :: got
        integer(c_int) :: ignored
        ignored = request(RELEASE, '', nothing, got)
    end subroutine end_change

    integer(c_int) function place(path, entry) result(e)
        !! The entry stands at this path from now on, nothing with mode 0.
        character(*), intent(in) :: path
        type(entry_t), intent(in) :: entry
        character(len=1) :: nothing
        integer(int64) :: got
        head(AT_FIRST:) = [len(path, int64), int(entry%mode, int64), entry%length, entry%hash]
        if (allocated(entry%content)) then
            e = request(CHANGE_PATH, path // entry%content, nothing, got)
        else
            e = request(CHANGE_PATH, path, nothing, got)
        end if
        if (e == INVALID) e = NOT_FOUND
    end function place

    integer(c_int) function keep(text, entry) result(e)
        !! The content goes into the store, its hash into the entry.
        character(*), intent(in) :: text
        type(entry_t), intent(inout) :: entry
        character(len=1) :: nothing
        integer(int64) :: got, done, now
        entry%length = len(text, int64)
        entry%hash = 0
        entry%content = ''
        e = 0
        if (entry%length <= SMALL) then
            entry%content = text
            return
        end if
        if (entry%length <= PART) then
            e = request(PUT_WHOLE, text, nothing, got)
        else
            head(AT_FIRST) = entry%length
            e = request(BEGIN_VALUE, '', nothing, got)
            done = 0
            do while (e == 0 .and. done < entry%length)
                now = min(PART, entry%length - done)
                e = request(ADD_PART, text(done + 1:done + now), nothing, got)
                done = done + now
            end do
            if (e == 0) e = request(FINISH_VALUE, '', nothing, got)
        end if
        ! The number that the answer holds is the question now
        if (e == 0) e = request(HASH_OF_VALUE, '', nothing, got)
        entry%hash = head(AT_FIRST:AT_FIRST + 3)
        if (e /= 0) e = NO_ROOM
    end function keep

    ! ------ Names

    function whole_path(name, at) result(path)
        !! A program has no working folder: a name begins at the main one.
        character(*), intent(in) :: name
        type(folder_t), intent(in), optional :: at
        character(len=:), allocatable :: path
        path = name
        if (index(name, '/') == 1) return
        path = '/' // name
        if (.not. present(at)) return
        if (allocated(at%path)) path = at%path // '/' // name
    end function whole_path

    integer(c_int) function host_resolve(name, whole) result(e)
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: whole
        type(entry_t) :: entry
        whole = whole_path(name)
        e = find(whole, .true., entry)
        if (e == 0 .and. entry%mode == 0) e = NOT_FOUND
    end function host_resolve

    integer(c_int) function host_name_key(name, key) result(e)
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: key
        key = name
        e = 0
    end function host_name_key

    pure integer function kind_of(mode)
        integer, intent(in) :: mode
        kind_of = KIND_OTHER
        if (iand(mode, FORMAT_BITS) == FILE_MODE) kind_of = KIND_FILE
        if (iand(mode, FORMAT_BITS) == FOLDER_MODE) kind_of = KIND_FOLDER
        if (iand(mode, FORMAT_BITS) == LINK_MODE) kind_of = KIND_LINK
    end function kind_of

    ! ------ Open files

    logical function is_stored(handle)
        integer(int64), intent(in) :: handle
        is_stored = .false.
        if (.not. allocated(files) .or. handle <= FIRST_HANDLE) return
        if (handle <= FIRST_HANDLE + size(files)) is_stored = files(handle - FIRST_HANDLE)%used
    end function is_stored

    integer(c_int) function host_open(name, access, creation, permissions, handle, at) result(e)
        character(*), intent(in) :: name
        integer, intent(in) :: access, creation, permissions
        integer(int64), intent(out) :: handle
        type(folder_t), intent(in), optional :: at
        type(open_t) :: file
        handle = NO_HANDLE
        file%path = whole_path(name, at)
        e = find(file%path, .true., file%entry)
        if (e /= 0) return
        file%used = .true.
        file%access = access
        if (file%entry%mode == 0) then
            e = NOT_FOUND
            if (creation == MUST_EXIST) return
            file%entry%mode = FILE_MODE + iand(permissions, int(o'777'))
            file%is_changed = .true.
            ! It is there from now on, for others as well
            e = commit(file)
        else if (creation == MUST_CREATE) then
            e = IS_THERE
        else if (access /= OPEN_READ .and. kind_of(file%entry%mode) == KIND_FOLDER) then
            e = IS_A_FOLDER
        else if (creation == CREATE_OR_EMPTY) then
            file%bytes = ''
            file%entry%length = 0
            file%is_changed = .true.
        end if
        if (e == 0) handle = kept_open(file)
    end function host_open

    integer(int64) function kept_open(file) result(handle)
        type(open_t), intent(in) :: file
        type(open_t), allocatable :: more(:)
        integer :: k
        if (.not. allocated(files)) allocate (files(8))
        do k = 1, size(files)
            if (.not. files(k)%used) exit
        end do
        if (k > size(files)) then
            allocate (more(2 * size(files)))
            more(1:size(files)) = files
            call move_alloc(more, files)
        end if
        files(k) = file
        handle = FIRST_HANDLE + k
    end function kept_open

    integer(c_int) function close_stored(handle) result(e)
        integer(int64), intent(in) :: handle
        associate (file => files(handle - FIRST_HANDLE))
            e = commit(file)
            file = open_t()
        end associate
    end function close_stored

    integer(c_int) function commit(file) result(e)
        type(open_t), intent(inout) :: file
        e = 0
        if (.not. file%is_changed) return
        if (.not. allocated(file%bytes)) file%bytes = ''
        e = begin_change()
        if (e /= 0) return
        e = keep(file%bytes(1:file%entry%length), file%entry)
        if (e == 0) e = place(file%path, file%entry)
        call end_change()
        file%is_changed = e /= 0
    end function commit

    integer(c_int) function host_read(handle, offset, buffer, n, got) result(e)
        integer(int64), intent(in) :: handle, offset, n
        character(kind=c_char), intent(inout), target :: buffer(*)
        integer(int64), intent(out) :: got
        integer(int64) :: k
        got = 0
        e = NO_SUCH_HANDLE
        if (.not. is_stored(handle)) return
        associate (file => files(handle - FIRST_HANDLE))
            e = IS_A_FOLDER
            if (kind_of(file%entry%mode) == KIND_FOLDER) return
            e = INVALID
            if (offset < 0) return
            e = 0
            got = max(0_int64, min(n, file%entry%length - offset))
            if (got == 0) return
            if (allocated(file%bytes)) then
                do k = 1, got
                    buffer(k) = file%bytes(offset + k:offset + k)
                end do
            else if (file%entry%length <= SMALL) then
                do k = 1, got
                    buffer(k) = file%entry%content(offset + k:offset + k)
                end do
            else
                got = min(got, PART)
                head(AT_FIRST:AT_FIRST + 3) = file%entry%hash
                head(AT_FIRST + 4) = offset
                head(AT_FIRST + 5) = got
                e = read_there(buffer, got)
            end if
        end associate
    end function host_read

    integer(c_int) function host_read_at_hand(handle, offset, buffer, n, got, is_at_hand) result(e)
        !! host_read, since nothing here tells whether it has to wait
        integer(int64), intent(in) :: handle, offset, n
        character(kind=c_char), intent(inout), target :: buffer(*)
        integer(int64), intent(out) :: got
        logical, intent(out) :: is_at_hand
        is_at_hand = .true.
        e = host_read(handle, offset, buffer, n, got)
    end function host_read_at_hand

    integer(c_int) function host_map(handle, n, address) result(e)
        !! The store brings each page when somebody reads it first, and all
        !! programs with this content have the same pages.
        integer(int64), intent(in) :: handle, n
        type(c_ptr), intent(out) :: address
        integer(int64) :: memory
        address = c_null_ptr
        e = NO_SUCH_HANDLE
        if (.not. is_stored(handle)) return
        e = MISSING
        memory = memory_of_stored(handle, n)
        if (memory == 0) return
        address = view_memory(memory, n)
        if (c_associated(address)) e = 0
    end function host_map

    integer(int64) function memory_of_stored(handle, n) result(memory)
        !! A handle of the common memory with the content of the file, which has
        !! at least `n` bytes. 0: it has to be read.
        integer(int64), intent(in) :: handle, n
        character(len=1) :: nothing
        integer(int64) :: got
        memory = 0
        if (.not. is_stored(handle)) return
        associate (file => files(handle - FIRST_HANDLE))
            if (allocated(file%bytes) .or. n < LEAST_SHARED .or. n > file%entry%length) return
            head(AT_FIRST:AT_FIRST + 3) = file%entry%hash
            if (request(SHARE_CONTENT, '', nothing, got) /= 0) return
        end associate
        memory = store_memory()
    end function memory_of_stored

    integer(c_int) function host_unmap(address, n) result(e)
        type(c_ptr), intent(in) :: address
        integer(int64), intent(in) :: n
        associate (unused => n); end associate
        e = INVALID
        if (forget_view(address)) e = 0
    end function host_unmap

    integer(c_int) function read_there(buffer, n) result(e)
        integer(int64), intent(inout) :: n
        character(kind=c_char), intent(inout), target :: buffer(n)
        integer(int64) :: got
        head(AT_OPERATION) = READ_CONTENT
        got = store_ask(head, c_loc(buffer), 0_int64, c_loc(buffer), n)
        e = 0
        if (got /= n .or. head(AT_OPERATION) /= IS_DONE) e = INVALID
        if (e /= 0) n = 0
    end function read_there

    integer(c_int) function host_write(handle, offset, buffer, n, got) result(e)
        integer(int64), intent(in) :: handle, offset, n
        character(kind=c_char), intent(in) :: buffer(*)
        integer(int64), intent(out) :: got
        integer(int64) :: k
        got = 0
        e = NO_SUCH_HANDLE
        if (.not. is_stored(handle)) return
        associate (file => files(handle - FIRST_HANDLE))
            if (file%access == OPEN_READ) return
            e = INVALID
            if (offset < 0) return
            e = grow(file, max(file%entry%length, offset + n))
            if (e /= 0) return
            do k = 1, n
                file%bytes(offset + k:offset + k) = buffer(k)
            end do
            got = n
        end associate
    end function host_write

    integer(c_int) function grow(file, length) result(e)
        !! Brings the content into memory, `length` bytes of it from now on.
        !! What is new are zeros.
        type(open_t), intent(inout) :: file
        integer(int64), intent(in) :: length
        character(len=:), allocatable :: more
        integer(int64) :: have, room
        have = min(length, file%entry%length)
        if (.not. allocated(file%bytes)) then
            e = load(file)
            if (e /= 0) return
        end if
        e = 0
        if (length > len(file%bytes)) then
            room = max(length, 2 * len(file%bytes, int64), 4096_int64)
            allocate (character(len=room) :: more)
            more(1:have) = file%bytes(1:have)
            call move_alloc(more, file%bytes)
        end if
        if (length > have) file%bytes(have + 1:length) = repeat(achar(0), int(length - have))
        file%entry%length = length
        file%is_changed = .true.
    end function grow

    integer(c_int) function load(file) result(e)
        type(open_t), intent(inout) :: file
        character(len=:), allocatable :: whole
        integer(int64) :: done, now
        allocate (character(len=file%entry%length) :: whole)
        e = 0
        done = 0
        if (file%entry%length <= SMALL) then
            whole = file%entry%content
            done = file%entry%length
        end if
        do while (done < file%entry%length)
            now = min(PART, file%entry%length - done)
            head(AT_FIRST:AT_FIRST + 3) = file%entry%hash
            head(AT_FIRST + 4) = done
            head(AT_FIRST + 5) = now
            e = request(READ_CONTENT, '', whole(done + 1:done + now), now)
            if (e /= 0) return
            done = done + now
        end do
        call move_alloc(whole, file%bytes)
    end function load

    integer(c_int) function host_resize(handle, size) result(e)
        integer(int64), intent(in) :: handle, size
        e = NO_SUCH_HANDLE
        if (is_stored(handle)) e = grow(files(handle - FIRST_HANDLE), size)
    end function host_resize

    integer(c_int) function host_sync(handle) result(e)
        integer(int64), intent(in) :: handle
        e = NO_SUCH_HANDLE
        if (is_stored(handle)) e = commit(files(handle - FIRST_HANDLE))
    end function host_sync

    ! ------ What is known of them

    integer(c_int) function host_info(name, follow, info, at) result(e)
        character(*), intent(in) :: name
        logical, intent(in) :: follow
        type(file_info_t), intent(out) :: info
        type(folder_t), intent(in), optional :: at
        type(entry_t) :: entry
        e = find(whole_path(name, at), follow, entry)
        if (e == 0 .and. entry%mode == 0) e = NOT_FOUND
        if (e == 0) call describe(entry, info)
    end function host_info

    integer(c_int) function host_handle_info(handle, info) result(e)
        integer(int64), intent(in) :: handle
        type(file_info_t), intent(out) :: info
        e = NO_SUCH_HANDLE
        if (.not. is_stored(handle)) return
        e = 0
        call describe(files(handle - FIRST_HANDLE)%entry, info)
    end function host_handle_info

    subroutine describe(entry, info)
        !! The hash identifies the content, which is all that the store knows
        !! of what a name leads to.
        type(entry_t), intent(in) :: entry
        type(file_info_t), intent(out) :: info
        info%kind = kind_of(entry%mode)
        info%size = entry%length
        info%occupied = entry%length
        info%modified = entry%time
        info%changed = entry%time
        info%permissions = iand(entry%mode, 4095)
        info%links = 1
        info%device = 1
        info%id = entry%hash(1)
    end subroutine describe

    logical function host_is_program(name, at)
        character(*), intent(in) :: name
        type(folder_t), intent(in), optional :: at
        type(entry_t) :: entry
        host_is_program = .false.
        if (find(whole_path(name, at), .true., entry) /= 0) return
        host_is_program = kind_of(entry%mode) == KIND_FILE .and. iand(entry%mode, int(o'111')) /= 0
    end function host_is_program

    ! ------ Folders

    integer(c_int) function host_open_folder(name, folder, at) result(e)
        character(*), intent(in) :: name
        type(folder_t), intent(out) :: folder
        type(folder_t), intent(in), optional :: at
        type(open_t) :: file
        file%used = .true.
        file%path = whole_path(name, at)
        e = find(file%path, .true., file%entry)
        if (e /= 0) return
        if (kind_of(file%entry%mode) /= KIND_FOLDER) e = NO_FOLDER
        if (file%entry%mode == 0) e = NOT_FOUND
        if (e /= 0) return
        folder%path = file%path
        folder%handle = kept_open(file)
    end function host_open_folder

    integer(c_int) function host_list(folder, names, kinds) result(e)
        type(folder_t), intent(in) :: folder
        type(string_list_t), intent(out) :: names
        integer, allocatable, intent(out) :: kinds(:)
        character(len=:), allocatable :: list
        integer(int64) :: got
        integer :: at, length, n
        allocate (kinds(0))
        allocate (character(len=USUAL_LIST) :: list)
        e = request(LIST_PATH, folder%path, list, got)
        if (e /= 0) then
            deallocate (list)
            allocate (character(len=LARGEST_LIST) :: list)
            e = request(LIST_PATH, folder%path, list, got)
        end if
        if (e /= 0) return
        n = 0
        at = 1
        do while (at < got)
            n = n + 1
            at = at + 3 + length_at(at)
        end do
        deallocate (kinds)
        allocate (kinds(n))
        n = 0
        at = 1
        do while (at < got)
            n = n + 1
            length = length_at(at)
            kinds(n) = KIND_OTHER
            if (list(at:at) == 'f') kinds(n) = KIND_FILE
            if (list(at:at) == 'd') kinds(n) = KIND_FOLDER
            if (list(at:at) == 'l') kinds(n) = KIND_LINK
            call names%push(list(at + 3:at + 2 + length))
            at = at + 3 + length
        end do

    contains

        pure integer function length_at(at)
            integer, intent(in) :: at
            length_at = ichar(list(at + 1:at + 1)) + 256 * ichar(list(at + 2:at + 2))
        end function length_at
    end function host_list

    integer(c_int) function host_create_folder(name, permissions, at) result(e)
        character(*), intent(in) :: name
        integer, intent(in) :: permissions
        type(folder_t), intent(in), optional :: at
        type(entry_t) :: entry
        e = begin_change()
        if (e /= 0) return
        e = find(whole_path(name, at), .false., entry)
        if (e == 0 .and. entry%mode /= 0) e = IS_THERE
        if (e == 0) then
            entry = entry_t(mode=FOLDER_MODE + iand(permissions, int(o'777')))
            e = place(whole_path(name, at), entry)
        end if
        call end_change()
    end function host_create_folder

    integer(c_int) function host_remove(name, folder, at) result(e)
        character(*), intent(in) :: name
        logical, intent(in) :: folder
        type(folder_t), intent(in), optional :: at
        character(len=:), allocatable :: path
        character(len=1) :: first
        type(entry_t) :: entry
        integer(int64) :: got
        path = whole_path(name, at)
        e = begin_change()
        if (e /= 0) return
        e = find(path, .false., entry)
        if (e == 0) then
            if (entry%mode == 0) then
                e = NOT_FOUND
            else if (folder .and. kind_of(entry%mode) /= KIND_FOLDER) then
                e = NO_FOLDER
            else if (.not. folder .and. kind_of(entry%mode) == KIND_FOLDER) then
                e = IS_A_FOLDER
            else if (folder) then
                ! No room for the answer is an answer as well
                if (request(LIST_PATH, path, first, got) /= 0 .or. got /= 0) e = NOT_EMPTY
            end if
        end if
        if (e == 0) e = place(path, entry_t())
        call end_change()
    end function host_remove

    integer(c_int) function host_rename(from, to, replace, at, to_at) result(e)
        character(*), intent(in) :: from, to
        logical, intent(in) :: replace
        type(folder_t), intent(in), optional :: at, to_at
        type(entry_t) :: entry, there
        e = begin_change()
        if (e /= 0) return
        e = find(whole_path(from, at), .false., entry)
        if (e == 0 .and. entry%mode == 0) e = NOT_FOUND
        if (e == 0) e = find(whole_path(to, to_at), .false., there)
        if (e == 0 .and. there%mode /= 0) then
            if (.not. replace) e = IS_THERE
            if (kind_of(there%mode) == KIND_FOLDER) e = IS_A_FOLDER
        end if
        ! The new name first: whatever happens in between, nothing is lost
        if (e == 0) e = place(whole_path(to, to_at), entry)
        if (e == 0) e = place(whole_path(from, at), entry_t())
        call end_change()
    end function host_rename

    integer(c_int) function host_link(target, name, at) result(e)
        character(*), intent(in) :: target, name
        type(folder_t), intent(in), optional :: at
        type(entry_t) :: entry, there
        e = begin_change()
        if (e /= 0) return
        e = find(whole_path(name, at), .false., there)
        if (e == 0 .and. there%mode /= 0) e = IS_THERE
        entry%mode = LINK_MODE + int(o'777')
        if (e == 0) e = keep(target, entry)
        if (e == 0) e = place(whole_path(name, at), entry)
        call end_change()
    end function host_link

    integer(c_int) function host_read_link(name, target, at) result(e)
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: target
        type(folder_t), intent(in), optional :: at
        type(open_t) :: file
        target = ''
        e = find(whole_path(name, at), .false., file%entry)
        if (e /= 0) return
        if (kind_of(file%entry%mode) /= KIND_LINK) e = INVALID
        if (file%entry%mode == 0) e = NOT_FOUND
        if (e == 0) e = load(file)
        if (e == 0) target = file%bytes
    end function host_read_link

    integer(c_int) function host_set_permissions(name, permissions, at) result(e)
        character(*), intent(in) :: name
        integer, intent(in) :: permissions
        type(folder_t), intent(in), optional :: at
        type(entry_t) :: entry
        e = begin_change()
        if (e /= 0) return
        e = find(whole_path(name, at), .false., entry)
        if (e == 0 .and. entry%mode == 0) e = NOT_FOUND
        entry%mode = iand(entry%mode, FORMAT_BITS) + iand(permissions, 4095)
        if (e == 0) e = place(whole_path(name, at), entry)
        call end_change()
    end function host_set_permissions

    integer(c_int) function host_set_handle_permissions(handle, permissions) result(e)
        integer(int64), intent(in) :: handle
        integer, intent(in) :: permissions
        e = NO_SUCH_HANDLE
        if (.not. is_stored(handle)) return
        associate (file => files(handle - FIRST_HANDLE))
            e = grow(file, file%entry%length)
            file%entry%mode = iand(file%entry%mode, FORMAT_BITS) + iand(permissions, 4095)
        end associate
    end function host_set_handle_permissions

    integer(c_int) function host_free_space(folder, bytes, total) result(e)
        type(folder_t), intent(in) :: folder
        integer(int64), intent(out) :: bytes, total
        type(entry_t) :: ignored
        e = find(folder%path, .true., ignored)
        bytes = head(AT_ROOM)
        total = 0
    end function host_free_space

    integer(c_int) function host_sync_disk(folder) result(e)
        !! Every change is on the disk when its request returns.
        type(folder_t), intent(in) :: folder
        associate (unused => folder); end associate
        e = 0
    end function host_sync_disk

    ! ------ What the store does not offer

    integer(c_int) function host_set_modified(name, time, at) result(e)
        character(*), intent(in) :: name
        integer(int64), intent(in) :: time
        type(folder_t), intent(in), optional :: at
        associate (unused => name, unused_too => time, unused_at => present(at)); end associate
        e = MISSING
    end function host_set_modified

    integer(c_int) function host_free_part(handle, offset, length) result(e)
        integer(int64), intent(in) :: handle, offset, length
        associate (unused => handle, unused_too => offset, unused_length => length); end associate
        e = MISSING
    end function host_free_part

    integer(c_int) function host_lock(handle, exclusive, wait) result(e)
        integer(int64), intent(in) :: handle
        logical, intent(in) :: exclusive, wait
        associate (unused => handle, unused_too => exclusive, unused_wait => wait); end associate
        e = MISSING
    end function host_lock

    integer(c_int) function host_unlock(handle) result(e)
        integer(int64), intent(in) :: handle
        associate (unused => handle); end associate
        e = MISSING
    end function host_unlock

    integer(c_int) function host_locks_shared(folder, shared) result(e)
        type(folder_t), intent(in) :: folder
        logical, intent(out) :: shared
        associate (unused => folder); end associate
        shared = .false.
        e = MISSING
    end function host_locks_shared
#endif
end module fortstd_files_fortos
