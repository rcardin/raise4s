inThisBuild(
  List(
    organization := "in.rcard.raise4s",
    homepage     := Some(url("https://github.com/rcardin")),
    licenses     := List(License.MIT),
    developers := List(
      Developer(
        "rcardin",
        "Riccardo Cardin",
        "riccardo DOT cardin AT gmail.com",
        url("https://github.com/rcardin/raise4s")
      )
    )
  )
)

name := "raise4s"
//version := "0.0.1-SNAPSHOT"
val scala3Version = "3.6.2"
scalaVersion := scala3Version

libraryDependencies ++= Seq(
  "org.scalatest" %% "scalatest" % "3.2.19" % Test
)

lazy val core = project
  .settings(
    name         := "core",
    scalaVersion := scala3Version,
    libraryDependencies ++= commonDependencies
  )

lazy val `cats-raise4s` = project
  .dependsOn(core)
  .settings(
    name         := "cats-raise4s",
    scalaVersion := scala3Version,
    libraryDependencies ++= commonDependencies ++ `cats-raise4sDependencies`
  )

lazy val `munit-raise4s` = project
  .dependsOn(core)
  .settings(
    name         := "munit-raise4s",
    scalaVersion := scala3Version,
    libraryDependencies ++= commonDependencies ++ `munit-raise4sDependencies`
  )

lazy val `scalatest-raise4s` = project
  .dependsOn(core)
  .settings(
    name         := "scalatest-raise4s",
    scalaVersion := scala3Version,
    libraryDependencies ++= `scalatest-raise4sDependencies`
  )

// The source links of the Scaladoc point to the release tag, because `main` moves on after a release.
// A version that is not a release has no tag, so its links point to `main`.
def sourceRevision(version: String): String =
  if (version.matches("""\d+\.\d+\.\d+""")) s"v$version" else "main"

// Without a path prefix, the members inherited from Cats, MUnit and the Scala library also get links
// to this repository, which does not have their files. The prefix of the core module ends with `in`
// because the sources of Cats are in `core/src/main/scala` too.
def sourceLinks(version: String): String =
  Seq(
    "core/src/main/scala/in",
    "cats-raise4s/src/main/scala",
    "munit-raise4s/src/main/scala",
    "scalatest-raise4s/src/main/scala"
  ).map(path => s"$path=github://rcardin/raise4s/${sourceRevision(version)}#$path").mkString(",")

lazy val raise4s = (project in file("."))
  .aggregate(core, `cats-raise4s`, `munit-raise4s`, `scalatest-raise4s`)
  .enablePlugins(ScalaUnidocPlugin)
  .settings(
    scalaVersion := scala3Version,
    // The root has no sources, so its artifact would be empty. Keep the skip in this project only:
    // in ThisBuild every module inherits it, and nothing is published.
    publish / skip := true,
    // One Scaladoc for the four modules, which the site in `website/` serves below `/api`.
    ScalaUnidoc / unidoc / unidocProjectFilter := inProjects(
      core,
      `cats-raise4s`,
      `munit-raise4s`,
      `scalatest-raise4s`
    ),
    ScalaUnidoc / unidoc / target := baseDirectory.value / "target" / "unidoc",
    ScalaUnidoc / unidoc / scalacOptions := Seq(
      "-project",
      "raise4s",
      "-project-version",
      version.value,
      "-project-footer",
      "Raise4s is released under the MIT License.",
      "-social-links:github::https://github.com/rcardin/raise4s",
      s"-source-links:${sourceLinks(version.value)}",
      "-doc-root-content",
      (baseDirectory.value / "website" / "api-root.md").getPath
    )
  )

lazy val dependencies =
  new {
    val scalatestVersion = "3.2.19"
    val scalatest        = "org.scalatest" %% "scalatest" % scalatestVersion
  }

lazy val commonDependencies = Seq(
  dependencies.scalatest % Test
)

lazy val `cats-raise4sDependencies` = Seq(
  "org.typelevel" %% "cats-core" % "2.13.0"
)

lazy val `munit-raise4sDependencies` = Seq(
  "org.scalameta" %% "munit" % "1.0.4"
)

lazy val `scalatest-raise4sDependencies` = Seq(
  dependencies.scalatest
)
