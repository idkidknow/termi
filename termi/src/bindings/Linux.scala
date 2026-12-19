package termi.bindings

import scala.scalanative.posix.spawn.posix_spawn_file_actions_t
import scala.scalanative.unsafe.*

@extern
private[termi] object Linux {
  type WindowSize = CStruct4[Short, Short, Short, Short]
  def ioctl(fd: Int, request: CUnsignedLong, size: Ptr[WindowSize]): Int =
    extern
  def ptsname_r(fd: Int, name: CString, length: CSize): Int = extern
  def pidfd_open(pid: Int, flags: Int): Int = extern
  def memfd_create(name: CString, flags: Int): Int = extern
  def inotify_init1(flags: Int): Int = extern
  def inotify_add_watch(fd: Int, path: CString, mask: CUnsignedInt): Int =
    extern
  def inotify_rm_watch(fd: Int, wd: Int): Int = extern
  def posix_spawn_file_actions_addchdir_np(
      actions: Ptr[posix_spawn_file_actions_t],
      cwd: CString,
  ): Int = extern
  def posix_spawn_file_actions_addclosefrom_np(
      actions: Ptr[posix_spawn_file_actions_t],
      lowFd: Int,
  ): Int = extern
  def wcwidth(cp: Int): Int = extern
}
