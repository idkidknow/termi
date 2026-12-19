package termi

import cats.effect.{ExitCode, IO, IOApp, Resource}
import termi.config.{Cli, ConfigError, ConfigWatch, Options}
import termi.graphics.Fonts

object Main extends IOApp {
  override protected def computeWorkerThreadCount = 2

  private def launch(
      cli: Cli,
      config: IO[Options],
      timings: Timings,
  ): IO[ExitCode] = {
    // Font matching needs the initial output scale. Fontconfig setup can start earlier.
    val library = Fonts.library.evalTap(_ => IO(timings.mark("font-init")))
    val window = for {
      // Subscribe before reading so an edit during startup is not lost.
      watch <- ConfigWatch.open(cli.configPath)
      options <- Resource.eval(config)
      win <- Window.open(options)
      _ <- Resource.eval(IO(timings.mark("configured")))
    } yield (win, options, watch)

    IO(Platform.initialize()) *> library.both(window).use {
      case (_, (win, options, watch)) =>
        if (win.closed) IO.pure(ExitCode.Success)
        else
          Loop
            .open(win, options, timings, MainThread, watch)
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
          val config =
            IO.blocking(cli.load()).flatTap(_ => IO(timings.mark("config")))
          if (cli.check)
            config.flatMap { (_, source) =>
              IO.println(s"termi: valid configuration: $source")
                .as(ExitCode.Success)
            }
          else launch(cli, config.map(_._1), timings)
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
