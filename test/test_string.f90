program test_string
    use fortstd_test, only: test_suite_t, test_suite_init, &
        test_suite_summary, test_suite_exit, &
        test_assert, test_assert_equal_int, &
        test_assert_equal_str
    use fortstd_string, only: to_lower, to_upper, split, starts_with, ends_with, &
        contains_str, replace_str => replace_all, find_str, strip, repeat_str, string_list_t, string_t, str, &
        len, assignment(=), operator(//), operator(==), operator(/=), operator(<), operator(<=), operator(>), &
        operator(>=)
    use fortstd_utf8, only: utf8_len => utf8_count, utf8_upper, utf8_lower, utf8_fold, utf8_encode, fold_cp, upper_cp
    use, intrinsic :: iso_fortran_env, only: int64, real32, real64
    implicit none

    type(test_suite_t) :: suite

    call test_suite_init(suite, 'fortstd_string')
    call test_to_lower_upper(suite)
    call test_split_join(suite)
    call test_operators()
    call test_cases_of_letters()
    call test_starts_ends_with(suite)
    call test_contains_find(suite)
    call test_replace(suite)
    call test_strip(suite)
    call test_utf8_len(suite)
    call test_sort()
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine test_sort()
        !! By bytes: a shorter name first, a letter beyond ASCII last.
        character(*), parameter :: UMLAUT = char(195) // char(164)
        type(string_list_t) :: list
        integer :: n, k, m
        logical :: right
        call list%sort()
        call test_assert_equal_int(suite, 0, list%n, 'sort nothing')
        call list%push('b/c')
        call list%push(UMLAUT)
        call list%push('b')
        call list%push('b-c')
        call list%push('B')
        call list%push('b ')
        call list%push('b')
        call list%sort()
        call test_assert(suite, list%get(1) == 'B' .and. len(list%get(2)) == 1 .and. len(list%get(3)) == 1 .and. &
            len(list%get(4)) == 2 .and. list%get(5) == 'b-c' .and. list%get(6) == 'b/c' .and. &
            list%get(7) == UMLAUT, 'order of bytes')
        right = .true.
        do n = 1, 40
            list = string_list_t()
            do k = 1, n
                m = modulo(k * 17, 41)          ! all different
                call list%push(achar(48 + m / 10) // achar(48 + modulo(m, 10)))
            end do
            call list%sort()
            do k = 2, n
                right = right .and. llt(list%items(k - 1)%s, list%items(k)%s)
            end do
        end do
        call test_assert(suite, right, 'lists of 1 to 40')
    end subroutine test_sort

    subroutine test_to_lower_upper(suite)
        type(test_suite_t), intent(inout) :: suite

        call test_assert_equal_str(suite, 'hello', to_lower('HELLO'), &
            'to_lower: all caps')
        call test_assert_equal_str(suite, 'hello world', to_lower('Hello World'), &
            'to_lower: mixed')
        call test_assert_equal_str(suite, 'hello', to_lower('hello'), &
            'to_lower: already lower')
        call test_assert_equal_str(suite, '', to_lower(''), 'to_lower: empty')

        call test_assert_equal_str(suite, 'HELLO', to_upper('hello'), &
            'to_upper: all lower')
        call test_assert_equal_str(suite, 'HELLO WORLD', to_upper('Hello World'), &
            'to_upper: mixed')
        call test_assert_equal_str(suite, 'HELLO', to_upper('HELLO'), &
            'to_upper: already upper')
        call test_assert_equal_str(suite, '', to_upper(''), 'to_upper: empty')
    end subroutine test_to_lower_upper

    subroutine test_split_join(suite)
        type(test_suite_t), intent(inout) :: suite
        type(string_list_t) :: list
        character(len=:), allocatable :: long
        integer :: k

        list = split('a,,b ,', ',')
        call test_assert_equal_int(suite, 4, list%n, 'split: count')
        call test_assert_equal_str(suite, 'a', list%get(1), 'split: first part')
        call test_assert_equal_str(suite, '', list%get(2), 'split: nothing between two separators')
        call test_assert(suite, len(list%items(3)) == 2, 'split: blank at the end kept')
        call test_assert_equal_str(suite, '', list%get(4), 'split: nothing behind the last separator')
        call test_assert(suite, list%has('b ') .and. .not. list%has('b'), 'has')
        call test_assert_equal_str(suite, 'a->->b ->', list%join('->'), 'join')

        list = split('hello', ', ')
        call test_assert(suite, list%n == 1 .and. list%get(1) == 'hello', 'split: no separator inside')
        list = split('hello', '')
        call test_assert(suite, list%n == 1 .and. list%get(1) == 'hello', 'split: empty separator')
        list = split('', ',')
        call test_assert(suite, list%n == 1 .and. len(list%items(1)) == 0, 'split: empty text')

        ! longer than 256 characters and more than 16 parts, which an earlier version cut off
        long = repeat('x', 1000)
        list = split(long//';'//long, ';')
        call test_assert(suite, len(list%items(2)) == 1000, 'split: long part')
        long = '0'
        do k = 1, 99
            long = long//';'//str(k)
        end do
        list = split(long, ';')
        call test_assert_equal_int(suite, 100, list%n, 'split: many parts')
        call test_assert_equal_str(suite, long, list%join(';'), 'split and join')
    end subroutine test_split_join

    subroutine test_operators()
        type(string_t) :: a, b, none
        character(len=:), allocatable :: text
        character(len=20) :: written
        a = 'ab'
        b = a//'c'
        text = b
        call test_assert_equal_str(suite, 'abc', text, 'string to text')
        text = 'x'//a//b//'y'
        call test_assert_equal_str(suite, 'xababcy', text, 'joined')
        text = a//b
        call test_assert_equal_str(suite, 'ababc', text, 'two strings joined')
        text = 'n = '//7//', '//1234567890123_int64//', '//0.1_real32//', '//2.5_real64//', '//.true.
        call test_assert_equal_str(suite, 'n = 7, 1234567890123, 0.1, 2.5, true', text, 'numbers behind text')
        text = 7//' '//(-8_int64//' ')//(0.1_real32//' ')//(2.5_real64//' ')//(.false.//'.')
        call test_assert_equal_str(suite, '7 -8 0.1 2.5 false.', text, 'numbers in front of text')
        call test_assert_equal_str(suite, '3.142', str(3.14159_real64, 3), 'given decimals')
        call test_assert_equal_str(suite, '-0.50', str(-0.5_real32, 2), 'given decimals of a single')
        call test_assert_equal_str(suite, '2', str(1.6_real64, 0), 'no decimals')

        call test_assert(suite, a == 'ab' .and. 'ab' == a .and. .not. a == b, 'equal')
        call test_assert(suite, a /= b .and. a /= 'x' .and. 'x' /= a .and. .not. a /= 'ab', 'different')
        b = 'ab '
        call test_assert(suite, a /= b .and. .not. a == 'ab ' .and. .not. 'ab ' == a, 'blank at the end counts')
        call test_assert(suite, a < b .and. a <= b .and. b > a .and. b >= a, 'order')
        call test_assert(suite, .not. b < a .and. .not. b <= a .and. .not. a > b .and. .not. a >= b, 'reverse order')
        b = a
        call test_assert(suite, a <= b .and. a >= b .and. .not. a < b .and. .not. a > b, 'order of equal ones')

        call test_assert(suite, len(none) == 0 .and. none == '' .and. none//'a' == 'a', 'without a value')
        write (written, *) a
        call test_assert_equal_str(suite, 'ab', trim(adjustl(written)), 'written')
        write (written, '(dt,a)') a, '|'
        call test_assert_equal_str(suite, 'ab|', trim(written), 'written with a format')
    end subroutine test_operators

    subroutine test_cases_of_letters()
        integer :: cp, wrong
        call test_assert_equal_str(suite, utf8('C4 D6 178 416 3A3 3A3'), utf8_upper(utf8('E4 F6 FF 436 3C3 3C2')), 'capitals')
        call test_assert_equal_str(suite, utf8('E4 F6 FF 436 3C3 DF'), utf8_lower(utf8('C4 D6 178 416 3A3 DF')), 'small letters')
        call test_assert_equal_str(suite, 'ab1', utf8_fold('Ab1'), 'fold')
        wrong = 0
        do cp = 0, 2000
            if (fold_cp(cp) /= cp .and. upper_cp(fold_cp(cp)) /= cp) wrong = wrong + 1
            if (upper_cp(cp) /= cp .and. fold_cp(upper_cp(cp)) /= cp .and. cp /= 962) wrong = wrong + 1
        end do
        call test_assert_equal_int(suite, 0, wrong, 'capitals and small letters belong together')
    end subroutine test_cases_of_letters

    function utf8(points) result(s)
        !! Text from hexadecimal code points.
        character(*), intent(in) :: points
        character(len=:), allocatable :: s
        type(string_list_t) :: list
        integer :: k, cp
        list = split(points, ' ')
        s = ''
        do k = 1, list%n
            read (list%items(k)%s, '(z8)') cp
            s = s//utf8_encode(cp)
        end do
    end function utf8

    subroutine test_starts_ends_with(suite)
        type(test_suite_t), intent(inout) :: suite

        call test_assert(suite, starts_with('hello world', 'hello'), &
            'starts_with: match')
        call test_assert(suite, .not. starts_with('hello world', 'world'), &
            'starts_with: no match')
        call test_assert(suite, starts_with('hello', ''), &
            'starts_with: empty prefix')
        call test_assert(suite, starts_with('', ''), &
            'starts_with: both empty')
        call test_assert(suite, .not. starts_with('hi', 'hello'), &
            'starts_with: prefix longer than string')

        call test_assert(suite, ends_with('hello world', 'world'), &
            'ends_with: match')
        call test_assert(suite, .not. ends_with('hello world', 'hello'), &
            'ends_with: no match')
        call test_assert(suite, ends_with('hello', ''), &
            'ends_with: empty suffix')
        call test_assert(suite, .not. ends_with('hi', 'hello'), &
            'ends_with: suffix longer than string')
    end subroutine test_starts_ends_with

    subroutine test_contains_find(suite)
        type(test_suite_t), intent(inout) :: suite

        call test_assert(suite, contains_str('hello world', 'world'), &
            'contains_str: found')
        call test_assert(suite, .not. contains_str('hello world', 'xyz'), &
            'contains_str: not found')
        call test_assert(suite, contains_str('hello', ''), &
            'contains_str: empty substr')

        call test_assert_equal_int(suite, 7, find_str('hello world', 'world', 1), &
            'find_str: found from start')
        call test_assert_equal_int(suite, 0, find_str('hello world', 'xyz', 1), &
            'find_str: not found')
        call test_assert_equal_int(suite, 0, find_str('hello', 'world', 6), &
            'find_str: start beyond end')
        call test_assert_equal_int(suite, 3, find_str('abcabc', 'c', 3), &
            'find_str: from mid offset')
        call test_assert_equal_int(suite, 6, find_str('abcabc', 'c', 4), &
            'find_str: second occurrence')
    end subroutine test_contains_find

    subroutine test_replace(suite)
        type(test_suite_t), intent(inout) :: suite

        call test_assert_equal_str(suite, 'hXXlo', &
            replace_str('hello', 'el', 'XX'), &
            'replace_str: basic')
        call test_assert_equal_str(suite, 'XbXbXb', &
            replace_str('ababab', 'a', 'X'), &
            'replace_str: multiple')
        call test_assert_equal_str(suite, 'hello', &
            replace_str('hello', 'xyz', 'ABC'), &
            'replace_str: no match')
        call test_assert_equal_str(suite, 'hello', &
            replace_str('hello', '', 'X'), &
            'replace_str: empty old unchanged')
        call test_assert_equal_str(suite, '', &
            replace_str('aaa', 'a', ''), &
            'replace_str: delete all')
    end subroutine test_replace

    subroutine test_strip(suite)
        type(test_suite_t), intent(inout) :: suite

        call test_assert_equal_str(suite, 'hello', strip('  hello  '), &
            'strip: spaces both sides')
        call test_assert_equal_str(suite, 'hello', strip('hello'), &
            'strip: no whitespace')
        call test_assert_equal_str(suite, '', strip('   '), &
            'strip: all spaces')
        call test_assert_equal_str(suite, '', strip(''), &
            'strip: empty')
        call test_assert_equal_str(suite, 'a b', strip('  a b  '), &
            'strip: internal space preserved')
    end subroutine test_strip

    subroutine test_utf8_len(suite)
        type(test_suite_t), intent(inout) :: suite

        call test_assert_equal_int(suite, 5, utf8_len('hello'), &
            'utf8_len: ascii')
        call test_assert_equal_int(suite, 0, utf8_len(''), &
            'utf8_len: empty')
        ! 2-byte codepoint: U+00E9 (é) = 0xC3 0xA9
        call test_assert_equal_int(suite, 1, &
            utf8_len(achar(195) // achar(169)), &
            'utf8_len: 2-byte codepoint')
        ! 3-byte codepoint: U+20AC (€) = 0xE2 0x82 0xAC
        call test_assert_equal_int(suite, 1, &
            utf8_len(achar(226) // achar(130) // achar(172)), &
            'utf8_len: 3-byte codepoint')
    end subroutine test_utf8_len

end program test_string
