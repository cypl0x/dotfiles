/-! The system as the bridge sees it: descriptors, a Unix socket, poll, inotify, a monotonic
clock.  The bindings are in `c/unix.c`; every call that can fail throws Lean's `IO.Error` for its
errno, so callers match on `.noFileOrDirectory` (no socket, ENOENT) or `.noSuchThing` (refused, ECONNREFUSED). -/
namespace FamiliarMcp.Sys

/-- A file descriptor.  `none` is -1, which poll(2) skips. -/
structure Fd where
  raw : Int32
  deriving BEq, Inhabited, Repr

namespace Fd
def none : Fd := ⟨-1⟩
def stdin : Fd := ⟨0⟩
def stdout : Fd := ⟨1⟩
def isNone (fd : Fd) : Bool := fd.raw < 0
end Fd

@[extern "fmcp_init"] opaque init : IO Unit
@[extern "fmcp_connect_unix"] private opaque connectRaw (path : @& String) : IO Int32
@[extern "fmcp_set_nonblocking"] private opaque setNonblockingRaw (fd : Int32) : IO Unit
@[extern "fmcp_close"] private opaque closeRaw (fd : Int32) : IO Unit
@[extern "fmcp_shutdown_write"] private opaque shutdownWriteRaw (fd : Int32) : IO Unit
@[extern "fmcp_poll4"] private opaque poll4Raw (fd0 fd1 fd2 fd3 : Int32) (ev0 ev1 ev2 ev3 : UInt16)
  (timeout : Int32) : IO UInt64
@[extern "fmcp_read"] private opaque readRaw (fd : Int32) (max : UInt32) : IO (Option ByteArray)
@[extern "fmcp_write"] private opaque writeRaw (fd : Int32) (data : @& ByteArray) (off : UInt64) : IO UInt64
@[extern "fmcp_watch_dir"] private opaque watchDirRaw (dir : @& String) : IO Int32
@[extern "fmcp_watch_saw"] private opaque watchSawRaw (fd : Int32) (name : @& String) : IO Bool
@[extern "fmcp_now_ms"] opaque nowMs : IO UInt64
@[extern "fmcp_getppid"] opaque getppid : IO UInt32
@[extern "fmcp_isatty"] private opaque isattyRaw (fd : Int32) : IO Bool

/-- A non-blocking stream socket connected to the Unix socket at `path`. -/
def connectUnix (path : System.FilePath) : IO Fd := do return ⟨← connectRaw path.toString⟩
def setNonblocking (fd : Fd) : IO Unit := setNonblockingRaw fd.raw
def close (fd : Fd) : IO Unit := closeRaw fd.raw
def shutdownWrite (fd : Fd) : IO Unit := shutdownWriteRaw fd.raw
def isatty (fd : Fd) : IO Bool := isattyRaw fd.raw

/-- poll(2)'s event bits. -/
def pollIn : UInt16 := 0x001
def pollOut : UInt16 := 0x004
def pollErr : UInt16 := 0x008
def pollHup : UInt16 := 0x010

/-- What to wait for on one descriptor. -/
structure Interest where
  fd : Fd := .none
  events : UInt16 := 0

/-- What happened on one descriptor. -/
structure Ready where
  bits : UInt16
  deriving Inhabited

namespace Ready
def readable (r : Ready) : Bool := r.bits &&& (pollIn ||| pollHup ||| pollErr) != 0
def writable (r : Ready) : Bool := r.bits &&& (pollOut ||| pollErr) != 0
end Ready

/-- Wait for any of four descriptors, at most `timeout` ms (`none`: no limit). -/
def poll (a b c d : Interest) (timeout : Option Nat) : IO (Ready × Ready × Ready × Ready) := do
  let t : Int32 := match timeout with
    | some ms => Int32.ofNat (min ms 2147483647)
    | none => -1
  let r ← poll4Raw a.fd.raw b.fd.raw c.fd.raw d.fd.raw a.events b.events c.events d.events t
  let ready (i : UInt64) : Ready := ⟨(r >>> (16 * i) &&& 0xffff).toUInt16⟩
  return (ready 0, ready 1, ready 2, ready 3)

/-- What a read gave. -/
inductive Got where
  | bytes (data : ByteArray)
  | nothingYet
  | eof

/-- Up to `max` bytes from `fd`, which may be non-blocking. -/
def read (fd : Fd) (max : Nat := 65536) : IO Got := do
  match ← readRaw fd.raw (UInt32.ofNat max) with
  | none => return .eof
  | some b => return if b.isEmpty then .nothingYet else .bytes b

/-- Write `data` from byte `off` on; how many bytes went (0: the descriptor is full). -/
def write (fd : Fd) (data : ByteArray) (off : Nat) : IO Nat := do
  return (← writeRaw fd.raw data (UInt64.ofNat off)).toNat

/-- Write all of `data`, waiting while the descriptor is full (for the one-shot commands). -/
partial def writeAll (fd : Fd) (data : ByteArray) : IO Unit := do
  let rec go (off : Nat) : IO Unit := do
    if off < data.size then
      let n ← write fd data off
      if n == 0 then
        let _ ← poll ⟨fd, pollOut⟩ {} {} {} none
      go (off + n)
  go 0

/-- A watch on `dir` for entries appearing, or `Fd.none` when it can't be watched. -/
def watchDir (dir : System.FilePath) : IO Fd := do return ⟨← watchDirRaw dir.toString⟩

/-- Read a watch's events: whether one of them named `name`. -/
def watchSaw (fd : Fd) (name : String) : IO Bool := watchSawRaw fd.raw name

end FamiliarMcp.Sys
