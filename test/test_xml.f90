program test_xml
    !! XML kept as its bytes: entities, CDATA and comments parse, elements
    !! resolve by namespace, an unpatched document serialises to its input
    !! and a patch changes only its bytes.
    use fortstd
    implicit none
    integer :: failures = 0, checked = 0
    call check_xml()
    call check_writer()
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

    subroutine check_writer()
        !! Written XML parses back to the same elements, attributes and text.
        type(xml_writer_t) :: w
        type(xml_doc_t) :: x
        type(status_t) :: st
        character(len=:), allocatable :: tricky, out
        integer :: ns, p, e
        tricky = 'a<b>&"c"' // achar(9) // 'd' // achar(10) // 'e' // achar(13) // 'f'
        call xml_write_declaration(w, standalone=.true.)
        call xml_write_start(w, "q:doc")
        call xml_write_attr(w, "xmlns:q", "urn:w")
        call xml_write_attr(w, "q:v", tricky)
        call xml_write_start(w, "q:p")
        call xml_write_text(w, tricky)
        call xml_write_end(w)
        call xml_write_element(w, "q:empty")
        call xml_write_raw(w, "<q:kept a='1'/>")
        call xml_write_end(w)
        out = xml_written(w)
        call check(index(out, '<q:empty/>') > 0, "an element without content is an empty tag")
        call xml_parse(out, x, st)
        call check(st%ok(), "written XML parses")
        if (.not. st%ok()) return
        ns = xml_ns_number(x, "urn:w")
        p = xml_child(x, x%root, ns, "p")
        e = xml_child(x, x%root, ns, "kept")
        call check(xml_attr(x, x%root, "q:v") == tricky, "an attribute value comes back unchanged")
        call check(xml_content(x, p) == tricky, "text comes back unchanged")
        call check(e > 0 .and. xml_attr(x, e, "a") == "1", "raw markup is kept")
    end subroutine check_writer

    function replace_once(s, what, with) result(t)
        character(*), intent(in) :: s, what, with
        character(len=:), allocatable :: t
        integer :: k
        k = index(s, what)
        t = s(1:k - 1) // with // s(k + len(what):)
    end function replace_once

end program test_xml
