package termi.input

import cats.effect.{Deferred, IO}
import cats.effect.std.Supervisor
import termi.vt.{Hover, LinkIndex, LinkSnapshot, LinkUri, Page}

/** Only the event loop touches this state. While a scan runs, pointer motion
 *  and PTY updates coalesce into the next request, without queuing snapshots.
 */
private[termi] final class LinkDetection(
    supervisor: Supervisor[IO],
    scan: (LinkSnapshot, List[String]) => IO[LinkIndex] = (line, prefixes) =>
      IO.blocking(line.scan(prefixes)),
) {
  private final case class Result(
      revision: Long,
      range: Range,
      links: LinkIndex,
  )
  private final case class Click(revision: Long, from: Int, to: Int)
  private var running = Option.empty[Deferred[IO, Result]]
  private var cached = Option.empty[Result]
  private var click = Option.empty[Click]

  def await(events: IO[Int]): IO[Int] = running match {
    case None => events
    case Some(done) => IO.race(done.get, events).map(_.fold(_ => 0, identity))
  }

  private def result(revision: Long, cell: Int): Option[Result] =
    cached.filter(r => r.revision == revision && r.range.contains(cell))

  def at(page: Page, revision: Long, cell: Int): Option[Hover] = {
    val index = result(revision, cell).fold(LinkIndex.empty)(_.links)
    Hover.at(page, cell, index)
  }

  def needsScan(page: Page, revision: Long, cell: Int): Boolean =
    result(revision, cell).isEmpty && Hover.automatic(page, cell)

  // A press and release can both arrive before the first hover result.
  def deferClick(revision: Long, from: Int, to: Int): Unit =
    click = Some(Click(revision, from, to))

  private def receive(revision: Long): IO[Unit] = running match {
    case None => IO.unit
    case Some(done) =>
      done.tryGet.map {
        case None => ()
        case Some(result) =>
          running = None
          if (result.revision == revision) cached = Some(result)
      }
  }

  private def start(
      page: Page,
      revision: Long,
      cell: Int,
      prefixes: List[String],
  ): IO[Unit] = {
    val line = LinkSnapshot.capture(page, cell)
    Deferred[IO, Result].flatMap { done =>
      val work = scan(line, prefixes)
        .handleError(_ => LinkIndex.empty)
        .flatMap(index => done.complete(Result(revision, line.range, index)))
      supervisor.supervise(work).map(_ => running = Some(done))
    }
  }

  def update(
      page: Page,
      revision: Long,
      cell: Int,
      prefixes: List[String],
  ): IO[Option[LinkUri]] =
    receive(revision).flatMap { _ =>
      click = click.filter(_.revision == revision)
      val open =
        click.filter(c => result(revision, c.from).isDefined).flatMap { c =>
          click = None
          at(page, revision, c.from)
            .filter(h => h.covers(c.to, Hover.cell(page, c.to)))
            .map(_.uri)
        }
      val target = click.fold(cell)(_.from)
      if (
        running.isEmpty && prefixes.nonEmpty && needsScan(
          page,
          revision,
          target,
        )
      )
        start(page, revision, target, prefixes).as(open)
      else IO.pure(open)
    }
}
