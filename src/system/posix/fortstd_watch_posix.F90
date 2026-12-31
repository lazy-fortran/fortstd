module fortstd_watch_posix
#ifndef FORTSTD_WINDOWS
#ifndef FORTSTD_WEB
#ifdef FORTSTD_POSIX
    !! Changes in a folder and everything below it. Linux tells changes of
    !! single folders, so each one below is added. macOS tells them for the
    !! whole tree on a thread of its own, which passes them on through a pipe.
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_program_types
    use fortstd_string, only: string_list_t
    use fortstd_system_types
    use fortstd_host_posix
    implicit none
    private

    public :: watch_begin, watch_take, watch_end

#ifdef FORTSTD_LINUX
    integer(c_int32_t), parameter :: IN_MODIFY = 2, IN_ATTRIB = 4, IN_MOVED_FROM = 64, IN_MOVED_TO = 128, &
        IN_CREATE = 256, IN_DELETE = 512, IN_OVERFLOW = 16384, IN_IGNORED = 32768, IN_ISDIR = int(z'40000000', c_int32_t)
    integer(c_int32_t), parameter :: WATCHED = IN_MODIFY + IN_ATTRIB + IN_MOVED_FROM + IN_MOVED_TO + IN_CREATE + IN_DELETE
    integer(c_int), parameter :: NONBLOCK_CLOEXEC = 2048 + 524288
    integer(c_int), parameter :: ENOENT = 2, EACCES = 13, ENOTDIR = 20
    integer, parameter :: HEAD = 16

    interface
        function c_inotify_init(flags) bind(C, name='inotify_init1') result(fd)
            import :: c_int
            integer(c_int), value :: flags
            integer(c_int) :: fd
        end function c_inotify_init

        function c_inotify_add(fd, path, mask) bind(C, name='inotify_add_watch') result(number)
            import :: c_int, c_int32_t, c_char
            integer(c_int), value :: fd
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int32_t), value :: mask
            integer(c_int) :: number
        end function c_inotify_add

        function c_inotify_remove(fd, number) bind(C, name='inotify_rm_watch') result(rc)
            import :: c_int
            integer(c_int), value :: fd, number
            integer(c_int) :: rc
        end function c_inotify_remove
    end interface
#endif
#ifdef FORTSTD_MACOS
    integer(c_int32_t), parameter :: LOST = 1 + 2 + 4 + 8, ROOT_CHANGED = 32, MOUNTED = 64 + 128, &
        ITEM_CHANGED = 256 + 512 + 2048 + 4096, ITEM_ATTRIBUTES = 1024 + 16384, IS_FILE = 65536, IS_FOLDER = 131072
    integer(c_int32_t), parameter :: STREAM_FLAGS = 2 + 4 + 16  ! first event at once, root, single files
    integer(c_int64_t), parameter :: SINCE_NOW = -1
    real(c_double), parameter :: LATENCY = 0.05_c_double        ! seconds in which events are collected
    integer(c_int32_t), parameter :: UTF8 = int(z'08000100', c_int32_t)
    integer(c_int), parameter :: F_GETPATH = 50, EIO = 5, ENOSYS = 78

    type :: state_t
        integer(c_int) :: fd = -1               ! the writing end of the pipe
        type(c_ptr) :: stream = c_null_ptr, thread = c_null_ptr, path = c_null_ptr, paths = c_null_ptr
        type(c_ptr) :: library = c_null_ptr
    end type state_t

    type, bind(C) :: context_t
        integer(c_long) :: version = 0
        type(c_ptr) :: info = c_null_ptr, retain = c_null_ptr, release = c_null_ptr, describe = c_null_ptr
    end type context_t

    interface
        function c_control_apple(fd, command, r3, r4, r5, r6, r7, r8, value) bind(C, name='fcntl') result(rc)
            ! see fortstd_program_posix
            import :: c_int, c_long, c_ptr
            integer(c_int), value :: fd, command
            integer(c_long), value :: r3, r4, r5, r6, r7, r8
            type(c_ptr), value :: value
            integer(c_int) :: rc
        end function c_control_apple

        function c_write(fd, bytes, n) bind(C, name='write') result(written)
            import :: c_int, c_size_t, c_ptr
            integer(c_int), value :: fd
            type(c_ptr), value :: bytes
            integer(c_size_t), value :: n
            integer(c_size_t) :: written
        end function c_write

        pure function c_strlen(text) bind(C, name='strlen') result(n)
            import :: c_ptr, c_size_t
            type(c_ptr), value :: text
            integer(c_size_t) :: n
        end function c_strlen

        ! The library is loaded here, since the package manager cannot link it
        ! on macOS only.
        function c_dlopen(name, mode) bind(C, name='dlopen') result(library)
            import :: c_char, c_int, c_ptr
            character(kind=c_char), intent(in) :: name(*)
            integer(c_int), value :: mode
            type(c_ptr) :: library
        end function c_dlopen

        function c_dlsym(library, name) bind(C, name='dlsym') result(address)
            import :: c_char, c_ptr, c_funptr
            type(c_ptr), value :: library
            character(kind=c_char), intent(in) :: name(*)
            type(c_funptr) :: address
        end function c_dlsym

        function c_thread_create(name, kind) bind(C, name='dispatch_queue_create') result(thread)
            import :: c_char, c_ptr
            character(kind=c_char), intent(in) :: name(*)
            type(c_ptr), value :: kind
            type(c_ptr) :: thread
        end function c_thread_create

        subroutine c_thread_run(thread, context, work) bind(C, name='dispatch_sync_f')
            import :: c_ptr, c_funptr
            type(c_ptr), value :: thread, context
            type(c_funptr), value :: work
        end subroutine c_thread_run

        subroutine c_thread_release(thread) bind(C, name='dispatch_release')
            import :: c_ptr
            type(c_ptr), value :: thread
        end subroutine c_thread_release
    end interface

    abstract interface
        function make_string(allocator, text, encoding) bind(C) result(string)
            import :: c_ptr, c_char, c_int32_t
            type(c_ptr), value :: allocator
            character(kind=c_char), intent(in) :: text(*)
            integer(c_int32_t), value :: encoding
            type(c_ptr) :: string
        end function make_string

        function make_array(allocator, values, n, callbacks) bind(C) result(array)
            import :: c_ptr, c_long
            type(c_ptr), value :: allocator
            type(c_ptr), intent(in) :: values(*)
            integer(c_long), value :: n
            type(c_ptr), value :: callbacks
            type(c_ptr) :: array
        end function make_array

        function make_stream(allocator, callback, context, paths, since, latency, flags) bind(C) result(stream)
            import :: c_ptr, c_funptr, context_t, c_int64_t, c_int32_t, c_double
            type(c_ptr), value :: allocator
            type(c_funptr), value :: callback
            type(context_t), intent(in) :: context
            type(c_ptr), value :: paths
            integer(c_int64_t), value :: since
            real(c_double), value :: latency
            integer(c_int32_t), value :: flags
            type(c_ptr) :: stream
        end function make_stream

        subroutine give_thread(stream, thread) bind(C)
            import :: c_ptr
            type(c_ptr), value :: stream, thread
        end subroutine give_thread

        function start_stream(stream) bind(C) result(started)
            import :: c_ptr, c_signed_char
            type(c_ptr), value :: stream
            integer(c_signed_char) :: started
        end function start_stream

        subroutine act_on(object) bind(C)
            import :: c_ptr
            type(c_ptr), value :: object
        end subroutine act_on
    end interface
#endif

contains

#ifdef FORTSTD_LINUX
    integer(c_int) function watch_begin(queue, index, fds) result(e)
        !! `folder` of the source is the caller's and becomes our own handle.
        !! A user may have few watchers, so the queue has one for all folders.
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: index
        integer(c_int), intent(in) :: fds(2)
        type(folder_t) :: own, given
        integer(c_int) :: fd
        given%handle = queue%sources(index)%folder
        queue%sources(index)%folder = NO_HANDLE
        if (queue%watcher == NO_HANDLE) then
            fd = c_inotify_init(NONBLOCK_CLOEXEC)
            if (fd < 0) then
                e = last_error()
                return
            end if
            queue%watcher = fd
        end if
        e = host_open_folder('.', own, given)
        if (e /= 0) return
        queue%sources(index)%folder = own%handle
        queue%sources(index)%handle = queue%watcher
        call look_above(queue, index)
        e = cover(queue, index, '', .false.)
        if (e /= 0) call watch_end(queue, index)
    end function watch_begin

    subroutine look_above(queue, index)
        !! The end of the folder is seen from above, since a folder itself tells
        !! it only when nobody has it open any more.
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: index
        character(len=:), allocatable :: whole
        character(len=32) :: own
        integer :: slash
        integer(c_int) :: number
        write (own, '(a,i0)') '/proc/self/fd/', queue%sources(index)%folder
        if (host_read_link(trim(own), whole) /= 0) return
        slash = scan(whole, '/', back=.true.)
        if (slash == 0 .or. slash == len(whole)) return
        number = c_inotify_add(int(queue%watcher, c_int), whole(1:slash) // c_null_char, WATCHED)
        if (number > 0) call enter(queue, number, queue%sources(index)%id, .true., whole(slash + 1:))
    end subroutine look_above

    subroutine watch_end(queue, index)
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: index
        integer(c_int) :: e
        integer :: k
        if (allocated(queue%watched)) then
            do k = 1, size(queue%watched)
                if (queue%watched(k)%number /= 0 .and. queue%watched(k)%id == queue%sources(index)%id) &
                    call leave(queue, k)
            end do
        end if
        if (queue%sources(index)%folder /= NO_HANDLE) e = host_close(queue%sources(index)%folder)
        queue%sources(index)%folder = NO_HANDLE
    end subroutine watch_end

    subroutine enter(queue, number, id, above, name)
        !! Two sources can have the same folder, which has one number.
        type(queue_t), intent(inout) :: queue
        integer(c_int), intent(in) :: number
        integer, intent(in) :: id
        logical, intent(in) :: above
        character(*), intent(in) :: name
        type(watched_t), allocatable :: grown(:)
        integer, allocatable :: numbers(:)
        integer :: k, n
        if (.not. allocated(queue%watched)) allocate (queue%watched(0), queue%watched_at(0))
        if (number > size(queue%watched_at)) then
            allocate (numbers(2 * number + 64))
            numbers = 0
            numbers(1:size(queue%watched_at)) = queue%watched_at
            call move_alloc(numbers, queue%watched_at)
        end if
        k = queue%watched_at(number)
        do while (k /= 0)
            if (queue%watched(k)%id == id .and. (queue%watched(k)%above .eqv. above)) exit
            k = queue%watched(k)%next
        end do
        if (k == 0) then
            if (queue%unused == 0) then
                n = size(queue%watched)
                allocate (grown(2 * n + 64))
                do k = 1, n
                    grown(k)%number = queue%watched(k)%number
                    grown(k)%id = queue%watched(k)%id
                    grown(k)%next = queue%watched(k)%next
                    grown(k)%above = queue%watched(k)%above
                    call move_alloc(queue%watched(k)%name, grown(k)%name)
                end do
                do k = n + 1, size(grown) - 1
                    grown(k)%next = k + 1
                end do
                queue%unused = n + 1
                call move_alloc(grown, queue%watched)
            end if
            k = queue%unused
            queue%unused = queue%watched(k)%next
            queue%watched(k)%number = number
            queue%watched(k)%id = id
            queue%watched(k)%above = above
            queue%watched(k)%next = queue%watched_at(number)
            queue%watched_at(number) = k
        end if
        queue%watched(k)%name = name
    end subroutine enter

    subroutine leave(queue, k)
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: k
        integer :: before, number
        integer(c_int) :: rc
        number = queue%watched(k)%number
        before = queue%watched_at(number)
        if (before == k) then
            queue%watched_at(number) = queue%watched(k)%next
            if (queue%watched(k)%next == 0) &
                rc = c_inotify_remove(int(queue%watcher, c_int), int(number, c_int))
        else
            do while (queue%watched(before)%next /= k)
                before = queue%watched(before)%next
            end do
            queue%watched(before)%next = queue%watched(k)%next
        end if
        queue%watched(k)%number = 0
        queue%watched(k)%next = queue%unused
        queue%unused = k
    end subroutine leave

    recursive integer(c_int) function cover(queue, index, name, tell) result(e)
        !! Adds a folder with those below, and tells what is in it already. A
        !! folder that is gone or closed to us is no error, except the first.
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: index
        character(*), intent(in) :: name
        logical, intent(in) :: tell
        type(string_list_t) :: names
        type(folder_t) :: root, folder
        character(len=:), allocatable :: below
        integer, allocatable :: kinds(:)
        character(len=32) :: path
        integer(c_int) :: number, ignored
        integer :: k
        root%handle = queue%sources(index)%folder
        e = host_open_folder(merge_name('.', name), folder, root)
        if (e == 0) then
            write (path, '(a,i0,a)') '/proc/self/fd/', folder%handle, c_null_char
            number = c_inotify_add(int(queue%watcher, c_int), path, WATCHED)
            if (number < 0) e = last_error()
            if (e == 0) then
                call enter(queue, number, queue%sources(index)%id, .false., name)
                ! only now, so that nothing is made unseen in between
                if (queue%sources(index)%below) e = host_list(folder, names, kinds)
            end if
            ignored = host_close(folder%handle)
        end if
        if (e /= 0) then
            if (name /= '' .and. any(e == [ENOENT, EACCES, ENOTDIR])) e = 0
            return
        end if
        do k = 1, names%n
            below = merge_name(names%items(k)%s, name)
            if (is_without(queue%sources(index)%without, below)) cycle
            if (tell) call queue_report(queue, index, EVENT_CHANGED, below, entry=kinds(k))
            if (kinds(k) == KIND_FOLDER) e = cover(queue, index, below, tell)
            if (e /= 0) return
        end do
    end function cover

    subroutine uncover(queue, id, name)
        !! Forgets a folder that was moved away. Its events would come with
        !! its old name.
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: id
        character(*), intent(in) :: name
        integer :: k
        do k = 1, size(queue%watched)
            if (queue%watched(k)%number == 0 .or. queue%watched(k)%id /= id .or. queue%watched(k)%above) cycle
            if (is_in(queue%watched(k)%name, name)) call leave(queue, k)
        end do
    end subroutine uncover

    logical function is_in(name, folder)
        character(*), intent(in) :: name, folder
        is_in = name == folder
        if (len(name) > len(folder)) is_in = name(1:len(folder) + 1) == folder // '/'
    end function is_in

    subroutine watch_take(queue, index, bytes, n)
        !! Turns what was read into reports for all sources.
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: index
        character(kind=c_char), intent(in) :: bytes(:)
        integer, intent(in) :: n
        character(len=:), allocatable :: name
        integer(c_int32_t) :: record(4)
        integer, allocatable :: entries(:)
        type(watched_t) :: entry
        integer :: at, k, length
        at = 0
        do while (at + HEAD <= n)
            record = transfer(bytes(at + 1:at + HEAD), record)
            length = 0
            do while (length < record(4))
                if (bytes(at + HEAD + length + 1) == c_null_char) exit
                length = length + 1
            end do
            allocate (character(len=length) :: name)
            do k = 1, length
                name(k:k) = bytes(at + HEAD + k)
            end do
            if (iand(record(2), IN_OVERFLOW) /= 0) then
                call look_again()
            else
                call entries_of(record(1), entries)
                do k = 1, size(entries)
                    if (iand(record(2), IN_IGNORED) /= 0) then
                        call leave(queue, entries(k))
                    else
                        ! A copy, since the report may leave the entry.
                        entry = queue%watched(entries(k))
                        call one(entry, record(2))
                    end if
                end do
            end if
            deallocate (name)
            at = at + HEAD + record(4)
        end do

    contains

        subroutine look_again()
            !! New folders may have been missed too.
            integer :: i
            do i = 1, queue%n
                if (queue%sources(i)%kind /= SOURCE_FOLDER .or. queue%sources(i)%gone) cycle
                call queue_report(queue, i, EVENT_RESCAN, '')
                call fail_with(i, cover(queue, i, '', .false.))
            end do
        end subroutine look_again

        subroutine fail_with(i, e)
            integer, intent(in) :: i
            integer(c_int), intent(in) :: e
            if (e == 0) return
            queue%sources(i)%gone = .true.
            call queue_report(queue, i, EVENT_CLOSED, '', error=int(e))
        end subroutine fail_with

        subroutine entries_of(number, list)
            integer(c_int32_t), intent(in) :: number
            integer, allocatable, intent(out) :: list(:)
            integer :: i, m
            allocate (list(0))
            if (number < 1 .or. number > size(queue%watched_at)) return
            deallocate (list)
            m = 0
            i = queue%watched_at(number)
            do while (i /= 0)
                m = m + 1
                i = queue%watched(i)%next
            end do
            allocate (list(m))
            i = queue%watched_at(number)
            do m = 1, size(list)
                list(m) = i
                i = queue%watched(i)%next
            end do
        end subroutine entries_of

        subroutine one(entry, mask)
            type(watched_t), intent(in) :: entry
            integer(c_int32_t), intent(in) :: mask
            character(len=:), allocatable :: whole
            integer :: i, kind
            logical :: removed
            if (entry%number /= record(1)) return       ! left because of the entry before
            do i = 1, queue%n
                if (queue%sources(i)%id == entry%id) exit
            end do
            if (queue%sources(i)%gone) return
            removed = iand(mask, IN_DELETE + IN_MOVED_FROM) /= 0
            if (entry%above) then
                if (.not. removed .or. length /= len(entry%name) .or. name /= entry%name) return
                queue%sources(i)%gone = .true.
                call queue_report(queue, i, EVENT_CLOSED, '')
                return
            end if
            ! The folder above tells the attributes of all folders but the first.
            if (length == 0 .and. entry%name /= '') return
            if (iand(mask, IN_ATTRIB) /= 0 .and. .not. queue%sources(i)%attributes) return
            whole = name
            if (entry%name /= '') whole = merge_name(name, entry%name)
            if (is_without(queue%sources(i)%without, whole)) return
            kind = merge(KIND_FOLDER, KIND_FILE, iand(mask, IN_ISDIR) /= 0)
            if (removed) then
                if (iand(mask, IN_ISDIR) /= 0) call uncover(queue, entry%id, whole)
                call queue_report(queue, i, EVENT_REMOVED, whole, entry=kind)
                return
            end if
            call queue_report(queue, i, EVENT_CHANGED, whole, entry=kind)
            if (iand(mask, IN_ISDIR) == 0 .or. iand(mask, IN_ATTRIB) /= 0 .or. .not. queue%sources(i)%below) return
            call fail_with(i, cover(queue, i, whole, .true.))
        end subroutine one
    end subroutine watch_take

    function merge_name(name, folder) result(whole)
        character(*), intent(in) :: name, folder
        character(len=len(name)*merge(0, 1, name == '.' .and. len(folder) > 0) + len(folder) + &
            merge(1, 0, len(folder) > 0 .and. name /= '.')) :: whole
        whole = name
        if (len(folder) > 0 .and. name == '.') whole = folder
        if (len(folder) > 0 .and. name /= '.') whole = folder // '/' // name
    end function merge_name
#endif

#ifdef FORTSTD_MACOS
    integer(c_int) function watch_begin(queue, index, fds) result(e)
        !! Takes over both ends of the pipe.
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: index
        integer(c_int), intent(in) :: fds(2)
        e = begin(queue%sources(index), fds)
        if (e /= 0) call watch_end(queue, index)
    end function watch_begin

    integer(c_int) function begin(source, fds) result(e)
        type(source_t), intent(inout) :: source
        integer(c_int), intent(in) :: fds(2)
        type(state_t), pointer :: state
        type(context_t) :: context
        character(kind=c_char), target :: path(1024)
        procedure(make_string), pointer :: string_create
        procedure(make_array), pointer :: array_create
        procedure(make_stream), pointer :: stream_create
        procedure(give_thread), pointer :: set_thread
        procedure(start_stream), pointer :: stream_start
        integer :: n, k
        allocate (state)
        state%fd = fds(2)
        source%handle = fds(1)
        source%operation = c_loc(state)
        source%text = ''
        e = 0
        path = c_null_char
        if (c_control_apple(int(source%folder, c_int), F_GETPATH, 0_c_long, 0_c_long, 0_c_long, 0_c_long, &
            0_c_long, 0_c_long, c_loc(path)) /= 0) e = last_error()
        source%folder = NO_HANDLE
        if (e == 0) then
            n = int(c_strlen(c_loc(path)))
            source%root = repeat(' ', n)
            do k = 1, n
                source%root(k:k) = path(k)
            end do
            state%library = c_dlopen('/System/Library/Frameworks/CoreServices.framework/CoreServices' // &
                c_null_char, 2_c_int)
            if (.not. c_associated(state%library)) e = ENOSYS
        end if
        if (e == 0) then
            call c_f_procpointer(call_named(state, 'CFStringCreateWithCString'), string_create)
            call c_f_procpointer(call_named(state, 'CFArrayCreate'), array_create)
            call c_f_procpointer(call_named(state, 'FSEventStreamCreate'), stream_create)
            call c_f_procpointer(call_named(state, 'FSEventStreamSetDispatchQueue'), set_thread)
            call c_f_procpointer(call_named(state, 'FSEventStreamStart'), stream_start)
            state%path = string_create(c_null_ptr, path, UTF8)
            if (.not. c_associated(state%path)) then
                e = EIO         ! a name that is no UTF-8
                return
            end if
            state%paths = array_create(c_null_ptr, [state%path], 1_c_long, c_null_ptr)
            context%info = c_loc(state%fd)
            state%stream = stream_create(c_null_ptr, c_funloc(tell), context, state%paths, SINCE_NOW, &
                LATENCY, STREAM_FLAGS)
            if (c_associated(state%stream)) then
                state%thread = c_thread_create('fortstd' // c_null_char, c_null_ptr)
                call set_thread(state%stream, state%thread)
                if (stream_start(state%stream) == 0) e = EIO
            else
                e = EIO
            end if
        end if
    end function begin

    type(c_funptr) function call_named(state, name)
        type(state_t), intent(in) :: state
        character(*), intent(in) :: name
        call_named = c_dlsym(state%library, name // c_null_char)
    end function call_named

    subroutine watch_end(queue, index)
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: index
        type(state_t), pointer :: state
        procedure(act_on), pointer :: stop_stream, invalidate, release_stream, release
        integer(c_int) :: e
        call c_f_pointer(queue%sources(index)%operation, state)
        ! frees the thread if it waits for room in the pipe
        e = host_close(queue%sources(index)%handle)
        queue%sources(index)%handle = NO_HANDLE
        if (c_associated(state%stream)) then
            call c_f_procpointer(call_named(state, 'FSEventStreamStop'), stop_stream)
            call c_f_procpointer(call_named(state, 'FSEventStreamInvalidate'), invalidate)
            call c_f_procpointer(call_named(state, 'FSEventStreamRelease'), release_stream)
            call stop_stream(state%stream)
            call invalidate(state%stream)
            call release_stream(state%stream)
            ! returns once the thread has nothing more to do
            call c_thread_run(state%thread, c_null_ptr, c_funloc(nothing))
            call c_thread_release(state%thread)
        end if
        if (c_associated(state%library)) then
            call c_f_procpointer(call_named(state, 'CFRelease'), release)
            if (c_associated(state%paths)) call release(state%paths)
            if (c_associated(state%path)) call release(state%path)
        end if
        e = host_close(int(state%fd, int64))
        deallocate (state)
        queue%sources(index)%operation = c_null_ptr
    end subroutine watch_end

    recursive subroutine nothing(context) bind(C)
        type(c_ptr), value :: context
    end subroutine nothing

    recursive subroutine tell(stream, info, n, paths, flags, ids) bind(C)
        !! Runs on the thread of the stream, for several streams at once. For
        !! each event the pipe gets the flags, the length of the path and the
        !! path.
        type(c_ptr), value :: stream, info
        integer(c_size_t), value :: n
        type(c_ptr), intent(in) :: paths(*)
        integer(c_int32_t), intent(in) :: flags(*)
        type(c_ptr), value :: ids
        integer(c_int), pointer :: fd
        integer(c_int32_t), target :: head(2)
        integer(c_size_t) :: k
        call c_f_pointer(info, fd)
        do k = 1, n
            head(1) = flags(k)
            head(2) = int(c_strlen(paths(k)), c_int32_t)
            if (.not. all_written(fd, c_loc(head), 8_c_size_t)) return
            if (.not. all_written(fd, paths(k), int(head(2), c_size_t))) return
        end do
    end subroutine tell

    recursive logical function all_written(fd, bytes, n)
        integer(c_int), intent(in) :: fd
        type(c_ptr), intent(in) :: bytes
        integer(c_size_t), intent(in) :: n
        character(kind=c_char), pointer :: rest(:)
        integer(c_size_t) :: done, step
        integer(c_int), parameter :: EINTR = 4
        call c_f_pointer(bytes, rest, [n])
        all_written = .false.
        done = 0
        do while (done < n)
            step = c_write(fd, c_loc(rest(done + 1)), n - done)
            if (step < 0) then
                if (last_error() == EINTR) cycle
                return
            end if
            done = done + step
        end do
        all_written = .true.
    end function all_written

    subroutine watch_take(queue, index, bytes, n)
        !! Turns what was read into reports. An event may arrive in pieces.
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: index
        character(kind=c_char), intent(in) :: bytes(:)
        integer, intent(in) :: n
        character(len=:), allocatable :: text, rest
        integer(c_int32_t) :: head(2)
        integer :: at, k, m
        m = len(queue%sources(index)%text)
        allocate (character(len=m + n) :: text)
        text(1:m) = queue%sources(index)%text
        do k = 1, n
            text(m + k:m + k) = bytes(k)
        end do
        at = 0
        do while (at + 8 <= len(text) .and. .not. queue%sources(index)%gone)
            head = transfer(text(at + 1:at + 8), head)
            if (at + 8 + head(2) > len(text)) exit
            call one(head(1), text(at + 9:at + 8 + head(2)))
            at = at + 8 + head(2)
        end do
        rest = text(at + 1:)
        call move_alloc(rest, queue%sources(index)%text)

    contains

        subroutine one(flags, path)
            integer(c_int32_t), intent(in) :: flags
            character(*), intent(in) :: path
            character(len=:), allocatable :: name
            type(file_info_t) :: info
            integer :: n_root, last, kind
            logical :: attributes
            n_root = len(queue%sources(index)%root)
            if (iand(flags, ROOT_CHANGED) /= 0) then
                queue%sources(index)%gone = host_info(queue%sources(index)%root, .false., info) /= 0
                call queue_report(queue, index, merge(EVENT_CLOSED, EVENT_RESCAN, queue%sources(index)%gone), '')
                return
            end if
            name = ''
            last = len(path)
            if (last > 0) then
                if (path(last:last) == '/') last = last - 1
            end if
            if (last > n_root + 1) then
                if (path(1:n_root + 1) == queue%sources(index)%root // '/') name = path(n_root + 2:last)
            end if
            if (.not. queue%sources(index)%below .and. scan(name, '/') > 0) return
            attributes = queue%sources(index)%attributes .and. iand(flags, ITEM_ATTRIBUTES) /= 0
            if (iand(flags, LOST + MOUNTED) /= 0) then
                call queue_report(queue, index, EVENT_RESCAN, name)
            else if ((iand(flags, ITEM_CHANGED) /= 0 .and. name /= '') .or. attributes) then
                ! Flags of several events come together, so look what is true now.
                if (host_info(path(1:last), .false., info) == 0) then
                    call queue_report(queue, index, EVENT_CHANGED, name, entry=info%kind)
                else
                    kind = 0
                    if (iand(flags, IS_FILE) /= 0) kind = KIND_FILE
                    if (iand(flags, IS_FOLDER) /= 0) kind = KIND_FOLDER
                    call queue_report(queue, index, EVENT_REMOVED, name, entry=kind)
                end if
            end if
        end subroutine one
    end subroutine watch_take
#endif
#endif
#endif
#endif
end module fortstd_watch_posix
