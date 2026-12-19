package termi.vt

import java.lang.ref.{Reference, ReferenceQueue, WeakReference}
import scala.collection.mutable

/** Charge a value once even when shared across rows, snapshots and reflow. */
private[vt] final class RetainedBytes[A <: AnyRef](limit: Int) {
  private val collected = new ReferenceQueue[A]
  private val costs = mutable.HashMap.empty[Reference[? <: A], Int]
  private var used = 0

  def keep(bytes: Int)(value: => A): Option[A] = {
    var key = collected.poll()
    while (key != null) {
      used -= costs.remove(key).getOrElse(0)
      key = collected.poll()
    }
    Option.when(bytes <= limit - used) {
      val retained = value
      costs(new WeakReference(retained, collected)) = bytes
      used += bytes
      retained
    }
  }
}
