lazy val dagbog = (project in file("."))
  .settings(
    name         := "dagbog",
    organization := "net.andimiller",
    version      := "0.1.0-SNAPSHOT",
    scalaVersion := "3.3.4",
    libraryDependencies ++= Seq(
      "org.typelevel"  %% "cats-effect"           % "3.5.7",
      "org.typelevel"  %% "cats-parse"            % "1.1.0",
      "io.circe"       %% "circe-yaml"            % "0.16.0",
      "io.circe"       %% "circe-core"            % "0.14.10",
      "io.circe"       %% "circe-parser"          % "0.14.10",
      "io.circe"       %% "circe-generic"         % "0.14.10",
      "com.monovore"   %% "decline"               % "2.6.1",
      "com.monovore"   %% "decline-effect"        % "2.6.1",
      "org.http4s"     %% "http4s-ember-server"   % "0.23.33",
      "org.http4s"     %% "http4s-dsl"            % "0.23.33",
      "co.fs2"         %% "fs2-io"                % "3.10.1",
      "org.typelevel"  %% "log4cats-slf4j"        % "2.7.0",
      "ch.qos.logback"  % "logback-classic"       % "1.5.6"   % Runtime,
      "org.http4s"     %% "http4s-ember-client"   % "0.23.33" % Test,
      "net.andimiller" %% "hedgehogs-core"        % "0.4.4",
      "net.andimiller" %% "hedgehogs-mermaid"     % "0.4.4",
      "net.andimiller" %% "hedgehogs-dag-visitor" % "0.4.4",
      "com.lihaoyi"    %% "fansi"                 % "0.5.0",
      "org.scodec"             %% "scodec-bits"     % "1.1.38",
      "org.scala-lang.modules" %% "scala-xml"      % "2.3.0",
      "org.typelevel"  %% "log4cats-noop"         % "2.7.0",
      "org.typelevel"  %% "munit-cats-effect"     % "2.0.0"   % Test
    )
  )
