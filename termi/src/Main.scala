package termi

import cats.effect.{ExitCode, IO, IOApp, Resource}
import cats.syntax.all.*
import termi.config.{Cli, ConfigError, ConfigWatch, Options}
import termi.graphics.Fonts

object Main extends IOApp {
  override protected def computeWorkerThreadCount = 2

  private def launch(
      cli: Cli,
      timings: Timings,
  ): IO[ExitCode] = {
    // Font matching needs the initial output scale. Fontconfig setup can start earlier.
    val library = Fonts.library.evalTap(_ => IO(timings.mark("font-init")))
    val window = for {
      // Subscribe before reading so an edit during startup is not lost.
      watch <- ConfigWatch.open(cli.configPath).attempt
      monitoring <- Resource.eval(
        watch.left.toOption.traverse(e => Notice.watch(e).log)
      )
      loaded <- Resource.eval(IO.blocking(cli.load()._1).attempt.flatMap {
        case Right(options) => IO.pure((options, monitoring.toList))
        case Left(e: ConfigError) if cli.path.isEmpty =>
          Notice.fallback(e).log.map { warning =>
            (cli.applyTo(Options.defaults), warning :: monitoring.toList)
          }
        case Left(e) => IO.raiseError(e)
      })
      (options, warnings) = loaded
      _ <- Resource.eval(IO(timings.mark("config")))
      win <- Window.open(options)
      _ <- Resource.eval(IO(timings.mark("configured")))
    } yield (win, options, watch.toOption.flatten, warnings)

    IO(Platform.initialize()) *> library.both(window).use {
      case (_, (win, options, watch, warnings)) =>
        if (win.closed) IO.pure(ExitCode.Success)
        else
          Loop
            .open(win, options, timings, MainThread, watch, warnings)
            .use(_.run)
            .map(ExitCode(_))
    }
  }

  def run(args: List[String]): IO[ExitCode] = args match {
    case List("--help" | "-h") =>
      IO.println(Cli.usage).as(ExitCode.Success)
    case List("--version" | "-V") =>
      IO.println(s"termi $Version").as(ExitCode.Success)
    case _ =>
      IO(Cli.parse(args))
        .flatMap { cli =>
          val timings = new Timings(cli.timings)
          timings.mark("main")
          if (cli.check)
            IO.blocking(cli.load()).flatMap { (_, source) =>
              IO.println(s"termi: valid configuration: $source")
                .as(ExitCode.Success)
            }
          else launch(cli, timings)
        }
        .handleErrorWith { e =>
          IO {
            System.err.println(s"termi: ${e.getMessage}")
            if (
              !e.isInstanceOf[ConfigError] && args
                .takeWhile(a => a != "-e" && a != "--")
                .contains("--timings")
            ) e.printStackTrace()
            e match {
              case err: ExecError => ExitCode(err.status)
              case _ => ExitCode.Error
            }
          }
        }
  }
}
