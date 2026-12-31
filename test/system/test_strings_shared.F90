program test_strings_shared
    !! Threads that call functions with texts of different length at the same
    !! time each get their own. gfortran keeps the length of a result with
    !! `len=:` in a static variable, which one thread overwrites for another.
    use iso_c_binding, only: c_ptr, c_null_ptr
    use iso_fortran_env, only: int64
    use fortstd_parallel, only: parallel_do
    use fortstd_status, only: status_t
    use fortstd_string, only: builder_t, replace_all, str, string_list_t, strip
    use fortstd_utf8, only: utf8_encode, utf8_fold
    use fortstd_xml
    implicit none
    integer, parameter :: THREADS = 8
    integer :: wrong(THREADS) = 0

    call parallel_do(work, int(THREADS, int64), THREADS, c_null_ptr)
    if (any(wrong > 0)) then
        print *, 'wrong texts of each thread:', wrong
        error stop 'threads share the length of a text'
    end if
    print *, 'test_strings_shared: ok'

contains

    subroutine work(item, thread, context)
        integer(int64), intent(in) :: item
        integer, intent(in) :: thread
        type(c_ptr), intent(in) :: context
        type(xml_doc_t) :: doc
        type(status_t) :: status
        type(builder_t) :: b
        type(string_list_t) :: names
        character(len=int(item)*7) :: name
        character(len=:), allocatable :: text
        integer :: i, root
        associate (unused => context); end associate
        name = repeat(achar(96 + thread), len(name))
        call xml_parse('<a><k>' // name // '</k></a>', doc, status)
        root = doc%root
        call names%push(name)
        call b%add(name)
        do i = 1, 20000
            text = xml_content(doc, xml_child(doc, root, 0, 'k'))
            call expect(text, name, thread)
            text = b%str()
            call expect(text, name, thread)
            text = names%get(1)
            call expect(text, name, thread)
            text = replace_all(name // '-', '-', 'xy')
            call expect(text, name // 'xy', thread)
            text = strip(' ' // name // ' ')
            call expect(text, name, thread)
            text = utf8_fold(name)
            call expect(text, name, thread)
            text = str(10**(thread - 1))
            if (len(text) /= thread) wrong(thread) = wrong(thread) + 1
            text = utf8_encode(merge(65, 8364, mod(thread, 2) == 0))
            if (len(text) /= merge(1, 3, mod(thread, 2) == 0)) wrong(thread) = wrong(thread) + 1
        end do
    end subroutine work

    subroutine expect(text, wanted, thread)
        character(*), intent(in) :: text, wanted
        integer, intent(in) :: thread
        if (len(text) /= len(wanted)) then
            wrong(thread) = wrong(thread) + 1
        else if (text /= wanted) then
            wrong(thread) = wrong(thread) + 1
        end if
    end subroutine expect
end program test_strings_shared
