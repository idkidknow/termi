package termi.config

final case class Cli(
    path: Option[String] = None,
    check: Boolean = false,
    timings: Boolean = false,
    command: List[String] = Nil,
) {
  def configPath: Option[String] = path.orElse(Cli.defaultPath)

  def load(): (Options, String) = {
    val file = configPath
    val loaded = try file.flatMap(p => Toml.load(p, optional = path.isEmpty))
    catch {
      case e: ConfigError if !check && path.isEmpty =>
        System.err.println(s"termi: ${e.getMessage}. Using built-in defaults.")
        None
    }
    val config = loaded.getOrElse(Options.defaults)
    val shell = command match {
      case Nil => config.shell
      case exe :: args => config.shell.copy(program = Some(exe), args = args)
    }
    val source =
      if (loaded.nonEmpty) file.get
      else "built-in defaults" + file.fold("")(p => s" ($p not found)")
    (config.copy(shell = shell, timings = timings), source)
  }
}

object Cli {
  val usage = """termi [-c FILE] [--timings] [-e PROGRAM [ARG ...]]
    |termi [-c FILE] --check-config
    |
    |  -c, --config FILE  Read this TOML file instead of the default
    |  --check-config     Validate settings and exit without opening a window
    |  -e, --            Run a command instead of the configured shell
    |  --timings         Print startup timings and renderer to stderr
    |  -V, --version     Show the version
    |  -h, --help        Show this help
    |
    |Default: $XDG_CONFIG_HOME/termi/config.toml or ~/.config/termi/config.toml""".stripMargin

  def home: Option[String] =
    Option(System.getenv("HOME")).filter(_.startsWith("/"))

  def defaultPath: Option[String] =
    Option(System.getenv("XDG_CONFIG_HOME"))
      .filter(_.startsWith("/"))
      .orElse(home.map(_ + "/.config"))
      .map(_ + "/termi/config.toml")

  def parse(args: List[String]): Cli = {
    def setting(name: String): Nothing =
      throw new ConfigError(
        s"Set $name in config.toml. See config.example.toml"
      )

    @annotation.tailrec
    def loop(rest: List[String], cli: Cli): Cli = rest match {
      case Nil => cli
      case ("-c" | "--config") :: p :: tail if cli.path.isEmpty && p.nonEmpty =>
        loop(tail, cli.copy(path = Some(p)))
      case "--check-config" :: tail if !cli.timings =>
        loop(tail, cli.copy(check = true))
      case "--timings" :: tail if !cli.check =>
        loop(tail, cli.copy(timings = true))
      case ("-e" | "--") :: cmd
          if !cli.check && cmd.headOption.exists(_.nonEmpty) =>
        cli.copy(command = cmd)
      case "--font" :: _ => setting("font.family")
      case "--size" :: _ => setting("font.size")
      case "--geometry" :: _ => setting("window.columns and window.rows")
      case "--title" :: _ => setting("window.title")
      case flag :: _ =>
        throw new ConfigError(
          s"invalid or incomplete option '$flag'. Try termi --help"
        )
    }
    loop(args, Cli())
  }
}
