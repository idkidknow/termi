package termi

import cats.effect.{IO, Resource}
import scala.scalanative.posix.sys.{mman, stat}
import scala.scalanative.posix.sys.statOps.*
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

private[termi] object MappedFile {

  /** The caller owns the fd. Map keymaps privately and wl_shm buffers shared.
   */
  def map(fd: Int, length: Int, writable: Boolean): Resource[IO, Ptr[Byte]] = {
    val size = length.toUSize
    Resource.make(IO {
      val info = stackalloc[stat.stat]()
      Platform.check(
        length > 0 && stat
          .fstat(fd, info) == 0 && info.st_size.toLong >= length,
        "short mapping",
      )
      val flags = if (writable) mman.MAP_SHARED else mman.MAP_PRIVATE
      val prot =
        if (writable) mman.PROT_READ | mman.PROT_WRITE else mman.PROT_READ
      val data = mman.mmap(null, size, prot, flags, fd, 0.toSize)
      Platform.checked(data, _ != mman.MAP_FAILED, "mmap failed")
    })(data => IO(mman.munmap(data, size)).void)
  }
}
