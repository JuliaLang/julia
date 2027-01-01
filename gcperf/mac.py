"""What the macOS kernel says about processes and the machine, without admin rights."""
import ctypes, struct, subprocess

_lib = ctypes.CDLL("/usr/lib/libSystem.B.dylib", use_errno=True)
TICK_NS = 125 / 3  # Apple Silicon: 24 MHz


def _sysctl(name):
    return subprocess.run(["sysctl", "-n", name], capture_output=True, text=True).stdout.strip()


CORES = int(_sysctl("hw.physicalcpu"))
SLOW_CORES = int(_sysctl("hw.perflevel1.physicalcpu"))  # numbered first
FAST_CORES = CORES - SLOW_CORES
_host = _lib.mach_host_self()


def process(pid):
    """(CPU seconds, bytes charged to the process, CPU seconds on fast cores, seconds its threads were ready without a core)."""
    b = ctypes.create_string_buffer(512)
    if _lib.proc_pid_rusage(pid, 6, b) != 0:  # RUSAGE_INFO_V6
        return None
    v = struct.unpack_from("<40Q", b, 16)
    return (v[0] + v[1]) * TICK_NS / 1e9, v[7], (v[36] + v[37]) * TICK_NS / 1e9, v[34] * TICK_NS / 1e9


def busy():
    """CPU seconds used by everyone since boot, in steps of 10 ms."""
    b = (ctypes.c_uint32 * 4)()
    n = ctypes.c_uint32(4)
    assert _lib.host_statistics(_host, 3, b, ctypes.byref(n)) == 0  # HOST_CPU_LOAD_INFO
    return (b[0] + b[1] + b[3]) / 100


def squeezed():
    """MiB compressed or swapped out since boot. A full Mac compresses memory long before it swaps, which costs CPU."""
    mib = 0
    for line in subprocess.run(["vm_stat"], capture_output=True, text=True).stdout.splitlines():
        if line.startswith(("Swapouts", "Compressions")):
            mib += int(line.split()[-1].rstrip(".")) * 16384 / 2**20
    return mib


def thermal():
    """Thermal pressure: 0 is none."""
    tok, state = ctypes.c_int(), ctypes.c_uint64()
    if _lib.notify_register_check(b"com.apple.system.thermalpressurelevel", ctypes.byref(tok)):
        return None
    _lib.notify_get_state(tok, ctypes.byref(state)); _lib.notify_cancel(tok)
    return state.value
