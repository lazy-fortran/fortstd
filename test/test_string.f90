program test_string
    use fortstd_test, only: test_suite_t, test_suite_init, &
        test_suite_summary, test_suite_exit, &
        test_assert, test_assert_equal_int, &
        test_assert_equal_str
    use fortstd_string, only: to_lower, to_upper, split, join, starts_with, ends_with, &
        contains_str, replace_str => replace_all, find_str, strip, repeat_str, string_list_t
    use fortstd_utf8, only: utf8_len => utf8_count
    implicit none

    type(test_suite_t) :: suite

    call test_suite_init(suite, 'fortstd_string')
    call test_to_lower_upper(suite)
    call test_split_join(suite)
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
        character(len=256) :: parts(16)
        integer :: n

        call split('a,b,c', ',', parts, n)
        call test_assert_equal_int(suite, 3, n, 'split: count')
        call test_assert_equal_str(suite, 'a', trim(parts(1)), 'split: part 1')
        call test_assert_equal_str(suite, 'b', trim(parts(2)), 'split: part 2')
        call test_assert_equal_str(suite, 'c', trim(parts(3)), 'split: part 3')

        call split('hello', ',', parts, n)
        call test_assert_equal_int(suite, 1, n, 'split: no delimiter')
        call test_assert_equal_str(suite, 'hello', trim(parts(1)), &
            'split: no delimiter content')

        call split('a,,b', ',', parts, n)
        call test_assert_equal_int(suite, 3, n, 'split: consecutive delimiters')
        call test_assert_equal_str(suite, '', trim(parts(2)), &
            'split: empty part between delimiters')

        call split('', ',', parts, n)
        call test_assert_equal_int(suite, 1, n, 'split: empty string')

        parts(1) = 'x'
        parts(2) = 'y'
        parts(3) = 'z'
        call test_assert_equal_str(suite, '', join(parts, 0, ':'), &
            'join: zero parts')
        call test_assert_equal_str(suite, 'x:y:z', join(parts, 3, ':'), &
            'join: three parts')
        call test_assert_equal_str(suite, 'x', join(parts, 1, ':'), &
            'join: one part')
    end subroutine test_split_join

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
