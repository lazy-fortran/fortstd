program test_xml
    !! XML kept as its bytes: entities, CDATA and comments parse, elements
    !! resolve by namespace, an unpatched document serialises to its input
    !! and a patch changes only its bytes.
    use fortstd
    implicit none
    integer :: failures = 0, checked = 0
    call check_xml()
    write (*, '(a, i0, a, i0, a)') "xml: ", checked, " checks, ", failures, " failures"
    if (failures > 0) error stop 1

contains

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        checked = checked + 1
        if (ok) return
        failures = failures + 1
        write (*, '(a)') "FAIL: " // what
    end subroutine check

    subroutine check_xml()
        type(xml_doc_t) :: x
        type(status_t) :: st
        character(len=:), allocatable :: src, out
        integer :: w, p, t
        src = '<?xml version="1.0"?>' // achar(10) // '<!-- head --><q:doc xmlns:q="urn:w" ' // &
            "a='1 &amp; 2'><q:p id=" // '"x">Tom &lt;&amp;&gt; Jerry&#xE9;&#233;</q:p>' // &
            '<q:p/><![CDATA[<raw>]]></q:doc>' // achar(10)
        call xml_parse(src, x, st)
        call check(st%ok(), "XML with comment, entities and CDATA parses")
        if (.not. st%ok()) return
        w = xml_ns_number(x, "urn:w")
        p = xml_child(x, x%root, w, "p")
        call check(xml_is(x, x%root, w, "doc") .and. p > 0, "elements resolve by namespace")
        call check(xml_attr(x, x%root, "a") == "1 & 2", "attribute decoded")
        call check(xml_content(x, p) == "Tom <&> Jerry" // utf8_encode(233) // utf8_encode(233), &
            "text decoded with character references")
        call check(xml_serialize(x) == src, "unpatched serialisation is the input")
        t = x%nodes(p)%first
        out = xml_serialize(x, [xml_patch_t(lo=x%nodes(t)%open_lo, hi=x%nodes(t)%open_hi, &
            text=xml_escape("Spike & Tyke"))])
        call check(out == replace_once(src, "Tom &lt;&amp;&gt; Jerry&#xE9;&#233;", "Spike &amp; Tyke"), &
            "a patch changes only its bytes")
        call check(xml_content(x, 0) == "", "no element has no content")
        call xml_parse('<a><b></a>', x, st)
        call check(.not. st%ok(), "a mismatched end tag is an error")
    end subroutine check_xml

    function replace_once(s, what, with) result(t)
        character(*), intent(in) :: s, what, with
        character(len=:), allocatable :: t
        integer :: k
        k = index(s, what)
        t = s(1:k - 1) // with // s(k + len(what):)
    end function replace_once

end program test_xml
