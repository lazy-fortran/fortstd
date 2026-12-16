/* File size, modification time, contents and kind for fortstd_hash: stat and
   stdio, which Linux, macOS and Windows (MinGW, MSVC) all provide. */
#include <stdio.h>
#include <sys/stat.h>
#include <sys/types.h>

#if defined(_WIN32) && !defined(S_ISDIR)
#define S_ISDIR(m) (((m) & _S_IFMT) == _S_IFDIR)
#endif

int fortstd_c_file_stat(const char *path, long long *size_bytes, long long *mtime)
{
    struct stat st;
    if (size_bytes != NULL) *size_bytes = 0;
    if (mtime != NULL) *mtime = 0;
    if (stat(path, &st) != 0) return -1;
    if (size_bytes != NULL) *size_bytes = (long long)st.st_size;
    if (mtime != NULL) *mtime = (long long)st.st_mtime;
    return 0;
}

/* At most *n_bytes bytes of the file into content; *n_bytes becomes the count read. */
int fortstd_c_file_read(const char *path, char *content, int *n_bytes)
{
    FILE *f;
    size_t got;
    int max = *n_bytes;
    *n_bytes = 0;
    f = fopen(path, "rb");
    if (f == NULL) return -1;
    got = max > 0 ? fread(content, 1, (size_t)max, f) : 0;
    if (ferror(f)) {
        fclose(f);
        return -1;
    }
    fclose(f);
    *n_bytes = (int)got;
    return 0;
}

int fortstd_c_path_is_dir(const char *path)
{
    struct stat st;
    if (stat(path, &st) != 0) return 0;
    return S_ISDIR(st.st_mode) ? 1 : 0;
}
