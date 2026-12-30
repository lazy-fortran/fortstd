module fortstd_authorities
    !! Certificates of the authorities that Windows trusts. Other systems keep them in files, which their programs read.
    use fortstd_status, only: status_t, status_fail, STD_ERR_NOT_FOUND, STD_ERR_UNSUPPORTED
#ifdef FORTSTD_WINDOWS
    use iso_c_binding
#endif
    implicit none
    private

    public :: system_authorities

#ifdef FORTSTD_WINDOWS
    integer, parameter :: DW = c_int32_t, HND = c_intptr_t
    integer(DW), parameter :: SYSTEM_FOLDER_ONLY = 2048

    type, bind(C) :: context_t                  ! CERT_CONTEXT
        integer(DW) :: encoding
        type(c_ptr) :: bytes
        integer(DW) :: length
        type(c_ptr) :: info
        integer(HND) :: store
    end type context_t

    abstract interface
        function open_i(provider, name) bind(C) result(store)
            import :: c_char, HND
            integer(HND), value :: provider
            character(kind=c_char), intent(in) :: name(*)
            integer(HND) :: store
        end function open_i

        function next_i(store, before) bind(C) result(context)
            import :: c_ptr, HND
            integer(HND), value :: store
            type(c_ptr), value :: before
            type(c_ptr) :: context
        end function next_i

        integer(c_int) function close_i(store, flags) bind(C)
            import :: c_int, DW, HND
            integer(HND), value :: store
            integer(DW), value :: flags
        end function close_i
    end interface

    interface
        function w_load(name, file, flags) bind(C, name='LoadLibraryExA') result(h)
            import :: c_char, DW, HND
            character(kind=c_char), intent(in) :: name(*)
            integer(HND), value :: file
            integer(DW), value :: flags
            integer(HND) :: h
        end function w_load

        function w_address(library, name) bind(C, name='GetProcAddress') result(address)
            import :: c_char, HND, c_funptr
            integer(HND), value :: library
            character(kind=c_char), intent(in) :: name(*)
            type(c_funptr) :: address
        end function w_address
    end interface
#endif

contains

    subroutine system_authorities(certificates, status)
        !! One after the other in DER, each of which begins with its length. Windows adds an authority to its store only when
        !! one of its own programs first needs it, so a new computer has few.
        character(len=:), allocatable, intent(out) :: certificates
        type(status_t), intent(out) :: status
#ifdef FORTSTD_WINDOWS
        procedure(open_i), pointer :: open_store
        procedure(next_i), pointer :: next_certificate
        procedure(close_i), pointer :: close_store
        type(context_t), pointer :: context
        character(kind=c_char), pointer :: bytes(:)
        type(c_ptr) :: item
        integer(HND) :: library, store
        integer(c_int) :: ignored
        integer :: i, n
        certificates = ''
        store = 0
        library = w_load('crypt32.dll' // c_null_char, 0_HND, SYSTEM_FOLDER_ONLY)
        if (library /= 0) then
            call c_f_procpointer(w_address(library, 'CertOpenSystemStoreA' // c_null_char), open_store)
            call c_f_procpointer(w_address(library, 'CertEnumCertificatesInStore' // c_null_char), next_certificate)
            call c_f_procpointer(w_address(library, 'CertCloseStore' // c_null_char), close_store)
            store = open_store(0_HND, 'ROOT' // c_null_char)
        end if
        if (store == 0) then
            status = status_fail(STD_ERR_NOT_FOUND, 'authorities: Windows does not open their store')
            return
        end if
        item = c_null_ptr
        do
            item = next_certificate(store, item)        ! releases the one before
            if (.not. c_associated(item)) exit
            call c_f_pointer(item, context)
            n = context%length
            call c_f_pointer(context%bytes, bytes, [n])
            certificates = certificates // repeat(' ', n)
            do i = 1, n
                certificates(len(certificates) - n + i:len(certificates) - n + i) = bytes(i)
            end do
        end do
        ignored = close_store(store, 0_DW)
#else
        certificates = ''
        status = status_fail(STD_ERR_UNSUPPORTED, 'authorities: this system keeps their certificates in files')
#endif
    end subroutine system_authorities

end module fortstd_authorities
