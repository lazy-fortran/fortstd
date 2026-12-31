module fortstd_service_entries
    !! Reads what fortstd_service wrote for systemd, launchd or Windows.
    use fortstd_service_types, only: service_t
    use fortstd_string, only: string_list_t
    implicit none
    private

    public :: read_systemd_unit, read_launchd_list, read_command_line

    character(*), parameter :: LF = new_line('a')

contains

    subroutine read_systemd_unit(text, service)
        character(*), intent(in) :: text
        type(service_t), intent(inout) :: service
        character(len=:), allocatable :: line
        call read_line('ExecStart=', line)
        call read_command_line(line, .false., service)
        call read_line('WorkingDirectory=', line)
        if (line /= '') call single(line, '%', service%folder)

    contains

        pure subroutine read_line(name, line)
            character(*), intent(in) :: name
            character(len=:), allocatable, intent(out) :: line
            integer :: first
            line = ''
            first = index(LF // text, LF // name)
            if (first == 0) return
            first = first + len(name)
            line = text(first:first + index(text(first:) // LF, LF) - 2)
        end subroutine read_line
    end subroutine read_systemd_unit

    subroutine read_launchd_list(text, service)
        character(*), intent(in) :: text
        type(service_t), intent(inout) :: service
        type(string_list_t) :: words
        integer :: first, last
        first = index(text, '<key>ProgramArguments</key>')
        last = index(text(first + 1:), '</array>') + first
        if (first > 0 .and. last > first) call read_strings(text(first:last), words)
        call share(words, service)
        first = index(text, '<key>WorkingDirectory</key>')
        if (first == 0) return
        last = index(text(first:), '</string>') + first + 8
        words = string_list_t()
        call read_strings(text(first:min(last, len(text))), words)
        if (words%n > 0) service%folder = words%items(1)%s
    end subroutine read_launchd_list

    subroutine read_strings(text, words)
        character(*), intent(in) :: text
        type(string_list_t), intent(inout) :: words
        character(*), parameter :: BEGIN = '<string>', END = '</string>'
        character(len=:), allocatable :: word
        integer :: at, first, length
        at = 1
        do
            first = index(text(at:), BEGIN)
            if (first == 0) return
            first = at + first - 1 + len(BEGIN)
            length = index(text(first:), END) - 1
            if (length < 0) return
            call without_names(text(first:first + length - 1), word)
            call words%push(word)
            at = first + length
        end do
    end subroutine read_strings

    pure subroutine without_names(text, plain)
        !! &lt; &gt; and &amp; become signs again.
        character(*), intent(in) :: text
        character(len=:), allocatable, intent(out) :: plain
        integer :: i
        plain = ''
        i = 1
        do while (i <= len(text))
            if (index(text(i:), '&lt;') == 1) then
                plain = plain // '<'
                i = i + 4
            else if (index(text(i:), '&gt;') == 1) then
                plain = plain // '>'
                i = i + 4
            else if (index(text(i:), '&amp;') == 1) then
                plain = plain // '&'
                i = i + 5
            else
                plain = plain // text(i:i)
                i = i + 1
            end if
        end do
    end subroutine without_names

    subroutine read_command_line(line, for_windows, service)
        !! Program and arguments. On Windows a backslash counts only before a
        !! quotation mark.
        character(*), intent(in) :: line
        logical, intent(in) :: for_windows
        type(service_t), intent(inout) :: service
        type(string_list_t) :: words
        character(len=:), allocatable :: word
        logical :: in_quotes, in_word
        integer :: i, n
        word = ''
        in_quotes = .false.
        in_word = .false.
        i = 1
        do while (i <= len(line))
            n = verify(line(i:) // ' ', '\') - 1            ! backslashes
            if (n > 0) then
                in_word = .true.
                if (.not. for_windows .or. line(i + n:min(i + n, len(line))) == '"') then
                    word = word // repeat('\', n / 2)
                    i = i + n
                    if (mod(n, 2) == 0) cycle
                    word = word // merge(LF, line(i:i), .not. for_windows .and. line(i:i) == 'n')
                    i = i + 1
                else
                    word = word // repeat('\', n)
                    i = i + n
                end if
                cycle
            end if
            if (line(i:i) == '"') then
                in_quotes = .not. in_quotes
                in_word = .true.
            else if (line(i:i) == ' ' .and. .not. in_quotes) then
                if (in_word) call words%push(word)
                word = ''
                in_word = .false.
            else
                word = word // line(i:i)
                in_word = .true.
            end if
            i = i + 1
        end do
        if (in_word) call words%push(word)
        if (.not. for_windows) then
            do i = 1, words%n
                call single(words%items(i)%s, '%$', word)
                words%items(i)%s = word
            end do
        end if
        call share(words, service)
    end subroutine read_command_line

    pure subroutine single(text, signs, plain)
        !! Each of the signs was written twice.
        character(*), intent(in) :: text, signs
        character(len=:), allocatable, intent(out) :: plain
        integer :: i
        plain = ''
        i = 1
        do while (i <= len(text))
            plain = plain // text(i:i)
            i = i + merge(2, 1, scan(text(i:i), signs) > 0)
        end do
    end subroutine single

    subroutine share(words, service)
        type(string_list_t), intent(in) :: words
        type(service_t), intent(inout) :: service
        integer :: i
        service%arguments = string_list_t()
        if (words%n > 0) service%program = words%items(1)%s
        do i = 2, words%n
            call service%arguments%push(words%items(i)%s)
        end do
    end subroutine share

end module fortstd_service_entries
