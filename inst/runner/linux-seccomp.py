"""Install the Linux worker's socket restrictions before running R."""

import ctypes
import errno
import os
import sys


def main():
    library = ctypes.CDLL("libseccomp.so.2")
    library.seccomp_init.argtypes = [ctypes.c_uint32]
    library.seccomp_init.restype = ctypes.c_void_p
    library.seccomp_release.argtypes = [ctypes.c_void_p]
    library.seccomp_syscall_resolve_name.argtypes = [ctypes.c_char_p]
    library.seccomp_rule_add.argtypes = [
        ctypes.c_void_p, ctypes.c_uint32, ctypes.c_int, ctypes.c_uint
    ]
    library.seccomp_load.argtypes = [ctypes.c_void_p]
    allow = 0x7FFF0000
    deny = 0x00050000 | errno.EPERM
    context = library.seccomp_init(allow)
    if not context:
        raise RuntimeError("Could not initialize seccomp")
    try:
        # The network namespace does not isolate pathname Unix sockets.
        # Block socket creation and io_uring, which can issue socket requests.
        for name in (b"socket", b"socketcall", b"io_uring_setup"):
            syscall = library.seccomp_syscall_resolve_name(name)
            if name == b"socketcall" and syscall < 0:
                continue  # This ABI uses individual socket syscalls.
            if syscall < 0 or library.seccomp_rule_add(context, deny, syscall, 0):
                raise RuntimeError(f"Could not restrict {name.decode()}")
        if library.seccomp_load(context):
            raise RuntimeError("Could not install seccomp policy")
    finally:
        library.seccomp_release(context)
    os.execv(sys.argv[1], sys.argv[1:])


if __name__ == "__main__":
    main()
