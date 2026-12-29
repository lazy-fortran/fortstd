module fortstd_hash_native
    !! SHA-256 of the system's library or processor, from fortstd_sha256.c.
    !! FortOS has no C, and everything runs through the Fortran version.
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_ptr, c_null_ptr
    implicit none
    public

#ifndef FORTSTD_FORTOS
    interface
        integer(c_int) function fortstd_c_sha256_available() bind(C)
            import :: c_int
        end function fortstd_c_sha256_available

        integer(c_int) function fortstd_c_sha256_digest(data, n, out_hex) bind(C)
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: data(*)
            integer(c_int), value :: n
            character(kind=c_char), intent(out) :: out_hex(*)
        end function fortstd_c_sha256_digest

        type(c_ptr) function fortstd_c_sha256_stream_new() bind(C)
            import :: c_ptr
        end function fortstd_c_sha256_stream_new

        integer(c_int) function fortstd_c_sha256_stream_update(ctx, data, n) bind(C)
            import :: c_ptr, c_char, c_int
            type(c_ptr), value :: ctx
            character(kind=c_char), intent(in) :: data(*)
            integer(c_int), value :: n
        end function fortstd_c_sha256_stream_update

        integer(c_int) function fortstd_c_sha256_stream_final(ctx, out_hex) bind(C)
            import :: c_ptr, c_char, c_int
            type(c_ptr), value :: ctx
            character(kind=c_char), intent(out) :: out_hex(*)
        end function fortstd_c_sha256_stream_final
    end interface
#else

contains

    integer(c_int) function fortstd_c_sha256_available()
        fortstd_c_sha256_available = 0
    end function fortstd_c_sha256_available

    integer(c_int) function fortstd_c_sha256_digest(data, n, out_hex)
        character(kind=c_char), intent(in) :: data(*)
        integer(c_int), value :: n
        character(kind=c_char), intent(out) :: out_hex(*)
        associate (unused => data(1:n)); end associate
        out_hex(1:64) = ' '
        fortstd_c_sha256_digest = 1
    end function fortstd_c_sha256_digest

    type(c_ptr) function fortstd_c_sha256_stream_new()
        fortstd_c_sha256_stream_new = c_null_ptr
    end function fortstd_c_sha256_stream_new

    integer(c_int) function fortstd_c_sha256_stream_update(ctx, data, n)
        type(c_ptr), value :: ctx
        character(kind=c_char), intent(in) :: data(*)
        integer(c_int), value :: n
        associate (unused => ctx, unused_too => data(1:n)); end associate
        fortstd_c_sha256_stream_update = 1
    end function fortstd_c_sha256_stream_update

    integer(c_int) function fortstd_c_sha256_stream_final(ctx, out_hex)
        type(c_ptr), value :: ctx
        character(kind=c_char), intent(out) :: out_hex(*)
        associate (unused => ctx); end associate
        out_hex(1:64) = ' '
        fortstd_c_sha256_stream_final = 1
    end function fortstd_c_sha256_stream_final
#endif
end module fortstd_hash_native
