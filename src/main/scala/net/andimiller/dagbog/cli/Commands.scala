package net.andimiller.dagbog.cli

import cats.syntax.all.*
import com.comcast.ip4s.{Host, Port}
import com.monovore.decline.*

case class CommonOpts(
    sourceDir: String,
    outputDir: String
)

case class ServerOpts(
    host: Host,
    port: Port
)

enum Command:
  case Build(common: CommonOpts)
  case Serve(common: CommonOpts, server: ServerOpts)
  case Clean(common: CommonOpts)
  case Watch(common: CommonOpts, server: ServerOpts)
  case Graph()
  case UpdateShebang()

object Commands:
  private val sourceOpt: Opts[String] =
    Opts.option[String]("source", "Source directory", short = "s").withDefault(".")

  private val outputOpt: Opts[String] =
    Opts.option[String]("output", "Output directory", short = "o").withDefault("_site")

  private val commonOpts: Opts[CommonOpts] =
    (sourceOpt, outputOpt).mapN(CommonOpts.apply)

  private val hostOpt: Opts[Host] =
    Opts
      .option[String]("host", "Server host", short = "H")
      .withDefault("127.0.0.1")
      .mapValidated { s =>
        Host.fromString(s).toValidNel(s"Invalid host: $s")
      }

  private val portOpt: Opts[Port] =
    Opts
      .option[Int]("port", "Server port", short = "p")
      .withDefault(8080)
      .mapValidated { n =>
        Port.fromInt(n).toValidNel(s"Invalid port: $n (must be 1-65535)")
      }

  private val serverOpts: Opts[ServerOpts] =
    (hostOpt, portOpt).mapN(ServerOpts.apply)

  val build: Opts[Command] =
    Opts.subcommand("build", "Build the site")(commonOpts.map(Command.Build.apply))

  val serve: Opts[Command] =
    Opts.subcommand("serve", "Build and serve the site")(
      (commonOpts, serverOpts).mapN(Command.Serve.apply)
    )

  val clean: Opts[Command] =
    Opts.subcommand("clean", "Remove the output directory")(commonOpts.map(Command.Clean.apply))

  val watch: Opts[Command] =
    Opts.subcommand("watch", "Watch for changes, rebuild and serve")(
      (commonOpts, serverOpts).mapN(Command.Watch.apply)
    )

  val graph: Opts[Command] =
    Opts.subcommand("graph", "Print Mermaid flowchart of the site rules")(Opts(Command.Graph()))

  val updateShebang: Opts[Command] =
    Opts.subcommand("update-shebang", "Update nix-shell shebang packages")(Opts(Command.UpdateShebang()))

  val all: Opts[Command] = build orElse serve orElse clean orElse watch orElse graph orElse updateShebang
