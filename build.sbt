ThisBuild / scalaVersion     := "3.7.1"
ThisBuild / organization     := "dev.psi"
ThisBuild / version          := "0.1.0-SNAPSHOT"
ThisBuild / organizationName := "Psi"
ThisBuild / scalacOptions ++= Seq(
  "-deprecation",
  "-feature",
  "-unchecked",
  "-Wunused:imports"
)

val llm4sVersion     = "0.3.4"
val termflowVersion  = "0.4.0"
val declineVersion   = "2.4.1"
val scalatestVersion = "3.2.19"
val jgitVersion      = "6.10.1.202505221210-r"

lazy val commonSettings = Seq(
  Test / fork := true,
  Test / javaOptions += s"-Duser.home=${target.value / "test-home"}",
  Compile / doc / sources := Seq.empty,
  Compile / packageDoc / publishArtifact := false
)

lazy val `psi-core` = (project in file("modules/core"))
  .settings(
    commonSettings,
    name := "psi-core",
    libraryDependencies ++= Seq(
      "org.llm4s"        %% "core"             % llm4sVersion,
      "org.typelevel"    %% "cats-core"        % "2.13.0",
      "org.eclipse.jgit"  % "org.eclipse.jgit" % jgitVersion,
      "org.scalatest"    %% "scalatest"        % scalatestVersion % Test
    )
  )

lazy val `psi-tui` = (project in file("modules/tui"))
  .dependsOn(`psi-core`)
  .settings(
    commonSettings,
    name := "psi-tui",
    libraryDependencies ++= Seq(
      "org.llm4s"     %% "termflow"  % termflowVersion,
      "org.scalatest" %% "scalatest" % scalatestVersion % Test
    )
  )

lazy val `psi-cli` = (project in file("modules/cli"))
  .dependsOn(`psi-core`, `psi-tui`)
  .enablePlugins(JavaAppPackaging)
  .settings(
    commonSettings,
    name                 := "psi-cli",
    Compile / mainClass  := Some("psi.cli.PsiMain"),
    executableScriptName := "psi",
    run / fork           := false,
    Universal / mappings ~= (_.filterNot(_._2 == "bin/psi.bat")),
    Universal / mappings ++= {
      val rootDir = (LocalRootProject / baseDirectory).value
      Seq((rootDir / "psi.cmd") -> "bin/psi.cmd", (rootDir / "psi.ps1") -> "bin/psi.ps1")
    },
    libraryDependencies ++= Seq(
      "com.monovore"  %% "decline"   % declineVersion,
      "org.scalatest" %% "scalatest" % scalatestVersion % Test
    )
  )

lazy val root = (project in file("."))
  .aggregate(`psi-core`, `psi-tui`, `psi-cli`)
  .settings(
    name           := "psi",
    publish / skip := true
  )

addCommandAlias("psi", "psi-cli/run")
