package termi.vt

import cats.effect.{Deferred, IO, Ref}
import cats.effect.std.Supervisor
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import termi.input.LinkDetection

class LinkDetectionSuite extends VtSuite {
  private val prefixes = List("https://")
  private val first = "https://first.test/"
  private val second = "https://second.test/"

  test(
    "a suspended scan leaves events runnable and coalesces stale revisions"
  ) {
    val s = new Screen(36, 4, 0)
    s.write(first)
    Supervisor[IO]
      .use { supervisor =>
        for {
          started <- Deferred[IO, Unit]
          gate <- Deferred[IO, Unit]
          count <- Ref[IO].of(0)
          links = new LinkDetection(
            supervisor,
            (line, prefixes) =>
              count.update(_ + 1) *> started.complete(()) *> gate.get *> IO(
                line.scan(prefixes)
              ),
          )
          _ <- links.update(s.page, 0, 1, prefixes)
          _ <- started.get
          _ <- IO {
            links.deferClick(0, 1, 1)
            s.write("\r" + second + "\r\n" + first)
          }
          mask <- links.await(IO.pure(4))
          _ <- IO(assertEquals(mask, 4))
          _ <- (1 to 100).toList.traverse_(i =>
            IO.defer(links.update(s.page, i, i % 2 * 36, prefixes))
          )
          before <- count.get
          _ <- IO(assertEquals(before, 1))
          _ <- gate.complete(())
          _ <- links.await(IO.never)
          stale <- links.update(s.page, 100, 1, prefixes)
          _ <- IO {
            assertEquals(stale, None)
            assertEquals(links.at(s.page, 100, 1), None)
          }
          _ <- links.await(IO.never)
          fresh <- links.update(s.page, 100, 4, prefixes)
          _ <- links.update(s.page, 100, 5, prefixes)
          after <- count.get
        } yield {
          assertEquals(fresh, None)
          assertEquals(after, 2)
          assertEquals(links.at(s.page, 100, 5).map(_.uri.value), Some(second))
          assertEquals(links.at(s.page, 101, 5), None)
        }
      }
      .unsafeToFuture()
  }

  test("early clicks resolve once, only within the pressed link") {
    val s = new Screen(64, 3, 0)
    s.write(s"$first $second\r\n$second")
    Supervisor[IO]
      .use { supervisor =>
        val links = new LinkDetection(supervisor)
        for {
          _ <- IO(links.deferClick(0, 1, 2))
          empty <- links.update(s.page, 0, 64, prefixes)
          _ <- links.await(IO.never)
          open <- links.update(s.page, 0, -1, prefixes)
          _ <- IO(links.deferClick(0, 1, first.length + 1))
          other <- links.update(s.page, 0, 64, prefixes)
          _ <- links.await(IO.never)
          repeated <- links.update(s.page, 0, 64, prefixes)
        } yield {
          assertEquals(empty, None)
          assertEquals(open.map(_.value), Some(first))
          assertEquals(other, None)
          assertEquals(repeated, None)
          assertEquals(links.at(s.page, 0, 64).map(_.uri.value), Some(second))
        }
      }
      .unsafeToFuture()
  }
}
