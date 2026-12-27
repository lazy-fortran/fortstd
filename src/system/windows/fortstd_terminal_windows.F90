module fortstd_terminal_windows
#ifdef FORTSTD_WINDOWS
    !! The console of Windows 10 and later, which understands and sends escape
    !! sequences itself. Each function returns 0, the error number of the
    !! system or a negative number of `fortstd_terminal_types`.
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_terminal_types
    use fortstd_system_types, only: NO_HANDLE
    use fortstd_host_windows, only: host_close, wide, narrow
    implicit none
    private

    public :: term_open, term_close, term_size, term_write, term_read, term_take
    public :: term_create, term_set_size, term_end

    integer, parameter :: DW = c_int32_t, WC = c_int16_t, HND = c_intptr_t
    integer(HND), parameter :: INVALID = -1
    integer(DW), parameter :: READ_WRITE = -1073741824_DW, SHARED = 3, OPEN_EXISTING = 3
    integer(DW), parameter :: WINDOW_INPUT = 8, MOUSE_INPUT = 16, EXTENDED = 128, SEQUENCES_IN = 512, &
        PROCESSED_OUTPUT = 1, WRAPPED = 2, SEQUENCES_OUT = 4, NO_AUTO_RETURN = 8
    integer(c_int), parameter :: UTF8 = 65001
    integer(WC), parameter :: KEY_EVENT = 1, SIZE_EVENT = 4, ALT_KEY = 18
    integer, parameter :: RECORDS = 1024

    ! A program has one console, and the system calls `restore` without an
    ! argument that could carry these.
    integer(HND), save :: open_input = 0, open_output = 0
    integer(DW), save :: former_input = 0, former_output = 0
    integer(c_int), save :: former_input_code = 0, former_output_code = 0
    logical, save :: is_registered = .false.
    integer(WC), save :: half_letter = 0        ! first part of a letter that has two

    type, bind(C) :: screen_t
        integer(WC) :: size(2) = 0, cursor(2) = 0
        integer(WC) :: attributes = 0
        integer(WC) :: left = 0, top = 0, right = 0, bottom = 0
        integer(WC) :: largest(2) = 0
    end type screen_t

    type, bind(C) :: font_t
        integer(DW) :: size = 84, number = 0
        integer(WC) :: width = 0, height = 0
        integer(DW) :: family = 0, weight = 0
        integer(WC) :: name(32) = 0
    end type font_t

    interface
        function w_last_error() bind(C, name='GetLastError') result(e)
            import :: DW
            integer(DW) :: e
        end function w_last_error

        function w_open(name, access, share, security, creation, flags, template) &
                bind(C, name='CreateFileW') result(h)
            import :: WC, DW, HND, c_ptr
            integer(WC), intent(in) :: name(*)
            integer(DW), value :: access, share, creation, flags
            type(c_ptr), value :: security
            integer(HND), value :: template
            integer(HND) :: h
        end function w_open

        function w_get_mode(h, mode) bind(C, name='GetConsoleMode') result(ok)
            import :: DW, HND, c_int
            integer(HND), value :: h
            integer(DW), intent(inout) :: mode
            integer(c_int) :: ok
        end function w_get_mode

        function w_set_mode(h, mode) bind(C, name='SetConsoleMode') result(ok)
            import :: DW, HND, c_int
            integer(HND), value :: h
            integer(DW), value :: mode
            integer(c_int) :: ok
        end function w_set_mode

        function w_get_input_code() bind(C, name='GetConsoleCP') result(code)
            import :: c_int
            integer(c_int) :: code
        end function w_get_input_code

        function w_get_output_code() bind(C, name='GetConsoleOutputCP') result(code)
            import :: c_int
            integer(c_int) :: code
        end function w_get_output_code

        function w_set_input_code(code) bind(C, name='SetConsoleCP') result(ok)
            import :: c_int
            integer(c_int), value :: code
            integer(c_int) :: ok
        end function w_set_input_code

        function w_set_output_code(code) bind(C, name='SetConsoleOutputCP') result(ok)
            import :: c_int
            integer(c_int), value :: code
            integer(c_int) :: ok
        end function w_set_output_code

        function w_screen(h, screen) bind(C, name='GetConsoleScreenBufferInfo') result(ok)
            import :: HND, c_int, screen_t
            integer(HND), value :: h
            type(screen_t), intent(inout) :: screen
            integer(c_int) :: ok
        end function w_screen

        function w_font(h, largest, font) bind(C, name='GetCurrentConsoleFontEx') result(ok)
            import :: HND, c_int, font_t
            integer(HND), value :: h
            integer(c_int), value :: largest
            type(font_t), intent(inout) :: font
            integer(c_int) :: ok
        end function w_font

        function w_peek_input(h, events, n, got) bind(C, name='PeekConsoleInputW') result(ok)
            import :: WC, DW, HND, c_int
            integer(HND), value :: h
            integer(WC), intent(inout) :: events(10, *)
            integer(DW), value :: n
            integer(DW), intent(inout) :: got
            integer(c_int) :: ok
        end function w_peek_input

        function w_read_input(h, events, n, got) bind(C, name='ReadConsoleInputW') result(ok)
            import :: WC, DW, HND, c_int
            integer(HND), value :: h
            integer(WC), intent(inout) :: events(10, *)
            integer(DW), value :: n
            integer(DW), intent(inout) :: got
            integer(c_int) :: ok
        end function w_read_input

        function w_forget_input(h) bind(C, name='FlushConsoleInputBuffer') result(ok)
            import :: HND, c_int
            integer(HND), value :: h
            integer(c_int) :: ok
        end function w_forget_input

        function w_wait(handle, ms) bind(C, name='WaitForSingleObject') result(state)
            import :: DW, HND
            integer(HND), value :: handle
            integer(DW), value :: ms
            integer(DW) :: state
        end function w_wait

        function w_write(h, buffer, n, done, token) bind(C, name='WriteFile') result(ok)
            import :: DW, HND, c_int, c_ptr
            integer(HND), value :: h
            type(c_ptr), value :: buffer, done, token
            integer(DW), value :: n
            integer(c_int) :: ok
        end function w_write

        function c_atexit(procedure) bind(C, name='atexit') result(rc)
            import :: c_int, c_funptr
            type(c_funptr), value :: procedure
            integer(c_int) :: rc
        end function c_atexit

        ! These three give an HRESULT. The size is a record of two short
        ! integers, which is passed in one register.
        function w_create_terminal(size, input, output, flags, terminal) &
                bind(C, name='CreatePseudoConsole') result(hr)
            import :: DW, HND
            integer(DW), value :: size, flags
            integer(HND), value :: input, output
            integer(HND), intent(inout) :: terminal
            integer(DW) :: hr
        end function w_create_terminal

        function w_resize_terminal(terminal, size) bind(C, name='ResizePseudoConsole') result(hr)
            import :: DW, HND
            integer(HND), value :: terminal
            integer(DW), value :: size
            integer(DW) :: hr
        end function w_resize_terminal

        subroutine w_close_terminal(terminal) bind(C, name='ClosePseudoConsole')
            import :: HND
            integer(HND), value :: terminal
        end subroutine w_close_terminal

        function w_library(name) bind(C, name='GetModuleHandleW') result(h)
            import :: WC, HND
            integer(WC), intent(in) :: name(*)
            integer(HND) :: h
        end function w_library

        function w_procedure(library, name) bind(C, name='GetProcAddress') result(p)
            import :: HND, c_char, c_funptr
            integer(HND), value :: library
            character(kind=c_char), intent(in) :: name(*)
            type(c_funptr) :: p
        end function w_procedure
    end interface

    abstract interface
        function release_terminal(terminal) bind(C) result(hr)
            import :: DW, HND
            integer(HND), value :: terminal
            integer(DW) :: hr
        end function release_terminal
    end interface

contains

    integer(c_int) function outcome(ok)
        integer(c_int), intent(in) :: ok
        outcome = 0
        if (ok == 0) outcome = w_last_error()
    end function outcome

    integer(c_int) function term_open(terminal) result(e)
        type(terminal_t), intent(inout) :: terminal
        integer(HND) :: input, output
        integer(c_int) :: ok
        e = TERMINAL_TAKEN
        if (open_input /= 0) return
        e = TERMINAL_NONE
        input = w_open(wide('CONIN$'), READ_WRITE, SHARED, c_null_ptr, OPEN_EXISTING, 0_DW, 0_HND)
        if (input == INVALID) return
        output = w_open(wide('CONOUT$'), READ_WRITE, SHARED, c_null_ptr, OPEN_EXISTING, 0_DW, 0_HND)
        if (output == INVALID) then
            ok = host_close(int(input, int64))
            return
        end if
        e = outcome(w_get_mode(input, former_input))
        if (e == 0) e = outcome(w_get_mode(output, former_output))
        if (e == 0) then
            former_input_code = w_get_input_code()
            former_output_code = w_get_output_code()
            half_letter = 0
            open_input = input
            open_output = output
            ok = w_set_input_code(UTF8)
            ok = w_set_output_code(UTF8)
            e = outcome(w_set_mode(input, ior(ior(WINDOW_INPUT, MOUSE_INPUT), ior(EXTENDED, SEQUENCES_IN))))
            if (e == 0) e = outcome(w_set_mode(output, ior(ior(PROCESSED_OUTPUT, WRAPPED), &
                ior(SEQUENCES_OUT, NO_AUTO_RETURN))))
            if (e /= 0) call restore()
        end if
        if (e /= 0) then
            ok = host_close(int(input, int64))
            ok = host_close(int(output, int64))
            return
        end if
        if (.not. is_registered) is_registered = c_atexit(c_funloc(restore)) == 0
        terminal%input = input
        terminal%output = output
    end function term_open

    subroutine restore() bind(C)
        !! Also at the end of a program that left the console open.
        integer(c_int) :: ok
        if (open_input == 0) return
        ok = w_forget_input(open_input)
        ok = w_set_mode(open_input, former_input)
        ok = w_set_mode(open_output, former_output)
        ok = w_set_input_code(former_input_code)
        ok = w_set_output_code(former_output_code)
        open_input = 0
    end subroutine restore

    integer(c_int) function term_close(terminal) result(e)
        type(terminal_t), intent(in) :: terminal
        integer(c_int) :: ok
        call restore()
        e = host_close(terminal%input)
        ok = host_close(terminal%output)
        if (e == 0) e = ok
    end function term_close

    integer(c_int) function term_size(terminal, size) result(e)
        type(terminal_t), intent(in) :: terminal
        type(terminal_size_t), intent(inout) :: size
        type(screen_t) :: screen
        type(font_t) :: font
        e = outcome(w_screen(int(terminal%output, HND), screen))
        if (e /= 0) return
        size = terminal_size_t(columns=screen%right - screen%left + 1, rows=screen%bottom - screen%top + 1)
        if (w_font(int(terminal%output, HND), 0_c_int, font) == 0) return
        size%width = size%columns * font%width
        size%height = size%rows * font%height
    end function term_size

    integer(c_int) function term_write(terminal, text) result(e)
        type(terminal_t), intent(in) :: terminal
        character(*), intent(in), target :: text
        integer, parameter :: BLOCK = 32768
        character(len=BLOCK), target :: buffer
        integer(DW), target :: written
        integer(int64) :: done
        integer :: n
        e = 0
        done = 0
        do while (done < len(text, int64))
            n = int(min(int(BLOCK, int64), len(text, int64) - done))
            buffer(1:n) = text(done + 1:done + n)
            written = 0
            e = outcome(w_write(int(terminal%output, HND), c_loc(buffer), int(n, DW), c_loc(written), &
                c_null_ptr))
            if (e /= 0) return
            done = done + written
        end do
    end function term_write

    integer(c_int) function term_read(terminal, limit, text, resized) result(e)
        !! Nothing after `limit` nanoseconds or earlier.
        type(terminal_t), intent(in) :: terminal
        integer(int64), intent(in) :: limit
        character(len=:), allocatable, intent(inout) :: text
        logical, intent(inout) :: resized
        integer(DW) :: ms, state
        ms = -1
        if (limit >= 0) ms = int(min((limit + 999999) / 1000000, 2147483646_int64), DW)
        state = w_wait(int(terminal%input, HND), ms)
        e = 0
        if (state == -1) e = w_last_error()
        if (state == 0) e = term_take(terminal%input, text, resized)
    end function term_read

    integer(c_int) function term_take(input, text, resized) result(e)
        !! The keys up to a change of size, or that change, or nothing if there
        !! were other events only.
        integer(int64), intent(in) :: input
        character(len=:), allocatable, intent(inout) :: text
        logical, intent(inout) :: resized
        integer(WC) :: events(10, RECORDS)
        integer(WC), allocatable :: letters(:)
        integer(DW) :: got
        integer :: k, n
        text = ''
        got = 0
        e = outcome(w_peek_input(int(input, HND), events, int(RECORDS, DW), got))
        if (e /= 0 .or. got == 0) return
        n = 0
        resized = events(1, 1) == SIZE_EVENT
        do while (n < got)
            if ((events(1, n + 1) == SIZE_EVENT) .neqv. resized) exit
            n = n + 1
        end do
        e = outcome(w_read_input(int(input, HND), events, int(n, DW), got))
        if (e /= 0 .or. resized) return
        allocate (letters(0))
        if (half_letter /= 0) letters = [half_letter]
        half_letter = 0
        do k = 1, got
            if (events(1, k) /= KEY_EVENT .or. events(8, k) == 0) cycle
            ! pressed, or a letter that was typed as a number with the alt key
            if (events(3, k) == 0 .and. events(6, k) /= ALT_KEY) cycle
            letters = [letters, spread(events(8, k), 1, max(1, int(events(5, k))))]
        end do
        n = size(letters)
        if (n == 0) return
        if (iand(int(letters(n)), int(z'FC00')) == int(z'D800')) then
            half_letter = letters(n)
            n = n - 1
        end if
        call narrow(letters(1:n), text)
    end function term_take

    pure integer(DW) function packed(size)
        type(terminal_size_t), intent(in) :: size
        packed = min(max(1, size%rows), 32767) * 65536 + min(max(1, size%columns), 32767)
    end function packed

    integer(c_int) function term_create(size, input, output, terminal) result(e)
        !! A new console that reads keys from one pipe and writes to the other.
        type(terminal_size_t), intent(in) :: size
        integer(HND), intent(in) :: input, output
        integer(HND), intent(out) :: terminal
        integer(DW) :: hr
        terminal = 0
        hr = w_create_terminal(packed(size), input, output, 0_DW, terminal)
        e = error_of(hr)
        if (e /= 0) terminal = 0
    end function term_create

    integer(c_int) function error_of(hr) result(e)
        integer(DW), intent(in) :: hr
        e = 0
        if (hr < 0) e = iand(hr, 65535)
    end function error_of

    integer(c_int) function term_set_size(terminal, size) result(e)
        integer(HND), intent(in) :: terminal
        type(terminal_size_t), intent(in) :: size
        e = error_of(w_resize_terminal(terminal, packed(size)))
    end function term_set_size

    subroutine term_end(terminal, after_programs)
        !! Ends the console, at once or, if Windows offers that, with the last
        !! program in it.
        integer(HND), intent(in) :: terminal
        logical, intent(in) :: after_programs
        procedure(release_terminal), pointer :: release
        type(c_funptr) :: found
        integer(DW) :: hr
        if (.not. after_programs) then
            call w_close_terminal(terminal)
            return
        end if
        found = w_procedure(w_library(wide('kernel32.dll')), 'ReleasePseudoConsole' // c_null_char)
        if (.not. c_associated(found)) return
        call c_f_procpointer(found, release)
        hr = release(terminal)
    end subroutine term_end
#endif
end module fortstd_terminal_windows
