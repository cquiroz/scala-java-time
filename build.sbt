import org.scalajs.linker.interface.CheckedBehavior

val scala213 = "2.13.18"
// Scala 3.8.0+ compiles `scala.scalajs.LinkingInfo.linkTimeIf` (used by `java.util.TimeZone`
// on Scala.js); in Scala 3.3.x it is a stub that throws at run time
val scala3   = "3.9.0"
// Compiles only `tzdbScala3Next`, see there
val scala3Next = "3.10.1"
ThisBuild / scalaVersion       := scala213
ThisBuild / crossScalaVersions := Seq("2.12.21", scala213, scala3)

ThisBuild / tlBaseVersion := "2.11"

ThisBuild / githubWorkflowBuildMatrixFailFast := Some(false)

// Scala 3.8+ needs JDK 17 or later
val javaDistro = JavaSpec.corretto("17")
ThisBuild / githubWorkflowJavaVersions := Seq(javaDistro)

// Scala 2 on Native compiles the tests against the JDK's `java.time` signatures. On
// JDK 17+ `Clock.withZone` then refers to `java.time.InstantSource`, which this
// library does not have, and the test link fails. Build and test Scala 2 on Native
// with JDK 11, as before. Scala 3 and the release job need JDK 17.
ThisBuild / githubWorkflowBuildPreamble += WorkflowStep.Use(
  UseRef.Public("actions", "setup-java", "v5"),
  name = Some("Setup Java (corretto@11) for Scala 2 on Native"),
  params = Map("distribution" -> "corretto", "java-version" -> "11"),
  cond = Some("matrix.project == 'rootNative' && matrix.scala != '3'")
)

// The windows-latest MSVC STL requires Clang 22+, newer than the runner's bundled LLVM.
// Use the official installer: the Chocolatey feed is flaky and fails silently.
val llvmWindowsVersion = "22.1.8"
ThisBuild / githubWorkflowBuildPreamble += WorkflowStep.Run(
  List(
    s"curl -fsSL --retry 3 -o llvm.exe https://github.com/llvm/llvm-project/releases/download/llvmorg-$llvmWindowsVersion/LLVM-$llvmWindowsVersion-win64.exe",
    """powershell -Command "Start-Process -FilePath .\llvm.exe -ArgumentList '/S','/D=C:\LLVM' -Wait"""",
    "rm llvm.exe",
    """echo 'LLVM_BIN=C:\LLVM\bin' >> "$GITHUB_ENV"""",
    s"/c/LLVM/bin/clang --version | grep 'clang version $llvmWindowsVersion'"
  ),
  name = Some("Install LLVM on Windows"),
  cond = Some("contains(runner.os, 'windows')")
)

// Windows only runs the native tests on Scala 3, see the exclusions below
ThisBuild / githubWorkflowOSes := Seq("ubuntu-22.04", "windows-latest")

ThisBuild / githubWorkflowSbtCommand := "./sbt"

ThisBuild / githubWorkflowBuildMatrixExclusions ++= Seq(
  MatrixExclude(Map("scala" -> "3", "project" -> "rootJVM")), // TODO
  MatrixExclude(
    Map("scala" -> "3", "project" -> "rootNative", "os" -> "ubuntu-22.04")
  ), // run on macOS instead
  MatrixExclude(Map("os" -> "windows-latest", "project" -> "rootJS")),
  MatrixExclude(Map("os" -> "windows-latest", "project" -> "rootJVM")),
  MatrixExclude(Map("os" -> "windows-latest", "scala" -> "2.12")),
  MatrixExclude(Map("os" -> "windows-latest", "scala" -> "2.13"))
)

ThisBuild / githubWorkflowBuildMatrixInclusions +=
  MatrixInclude(Map("scala" -> "3", "java" -> javaDistro.render, "project" -> "rootNative"),
                Map("os"    -> "macos-latest")
  )

val tzdbVersion             = "2019c"
val scalajavaLocalesVersion = "1.6.0"
Global / onChangedBuildSource := ReloadOnSourceChanges

lazy val downloadFromZip: TaskKey[Unit] =
  taskKey[Unit]("Download the tzdb tarball and extract it")

inThisBuild(
  List(
    organization           := "io.github.cquiroz",
    licenses               := Seq("BSD 3-Clause License" -> url("https://opensource.org/licenses/BSD-3-Clause")),
    developers             := List(
      Developer("cquiroz",
                "Carlos Quiroz",
                "carlos.m.quiroz@gmail.com",
                url("https://github.com/cquiroz")
      )
    ),
    tlMimaPreviousVersions := Set(),
    tlCiReleaseBranches    := Seq("master"),
    tlCiHeaderCheck        := false
  )
)

lazy val root = tlCrossRootProject.aggregate(core, tzdb, tzdbScala3Next, tests, demo)

lazy val commonSettings = Seq(
  description                     := "java.time API implementation in Scala and Scala.js",
  versionScheme                   := Some("always"),
  // Don't include threeten on the binaries
  Compile / packageBin / mappings := (Compile / packageBin / mappings).value.filter { case (_, s) =>
    !s.contains("threeten")
  },
  Compile / packageSrc / mappings := (Compile / packageSrc / mappings).value.filter { case (_, s) =>
    !s.contains("threeten")
  },
  Compile / scalacOptions ++= {
    CrossVersion.partialVersion(scalaVersion.value) match {
      case Some((2, 12)) =>
        Seq.empty
      case _             =>
        Seq(
          "-Wconf:msg=object JavaConverters in package .+ is deprecated:s",
          "-Wconf:msg=method mapValues in trait MapOps is deprecated:s",
          "-Wconf:msg=Passing an explicit array value to a Scala varargs method is deprecated:s"
        )
    }
  },
  scalacOptions ++= Seq("-deprecation", "-feature"),
  scalacOptions ++= {
    if (tlIsScala3.value)
      Seq(
        // Scala 3.4+ deprecates `-Xfatal-warnings` in favour of `-Werror`
        "-Werror",
        // The sources are shared with Scala 2.12, which cannot use the Scala 3 syntax
        // `?` (wildcard types) and `xs*` (vararg splices) that these warnings ask for
        "-Wconf:msg=is deprecated for wildcard arguments of types:s",
        "-Wconf:msg=is no longer supported for vararg splices:s"
      )
    else Seq("-Xfatal-warnings")
  },
  javaOptions ++= Seq("-Dfile.encoding=UTF8"),
  Compile / doc / sources         := Seq()
)

/**
 * Copy source files and translate them to the java.time package
 */
def copyAndReplace(
  srcDirs:          Seq[File],
  destinationDir:   File,
  createNestedDirs: Boolean = false
): Seq[File] = {
  // Copy a directory and return the list of files
  def copyDirectory(
    source:               File,
    target:               File,
    overwrite:            Boolean = false,
    preserveLastModified: Boolean = false
  ): Set[File] =
    IO.copy(PathFinder(source).allPaths.pair(Path.rebase(source, target)).toTraversable,
            overwrite,
            preserveLastModified,
            false
    )

  val onlyScalaDirs                      = srcDirs.filter(_.getName.matches(".*scala(-\\d)?"))
  // Copy the source files from the base project, exclude classes on java.util and dirs
  val generatedFiles: List[java.io.File] = onlyScalaDirs
    .foldLeft(Set.empty[File]) { (files, sourceDir) =>
      val targetDestinationDir = if (createNestedDirs) {
        destinationDir / sourceDir.getName
      } else {
        destinationDir
      }
      files ++ copyDirectory(sourceDir, targetDestinationDir, overwrite = true)
    }
    .filterNot(_.isDirectory)
    .filter(_.getName.endsWith(".scala"))
    .filterNot(_.getParentFile.getName == "util")
    .toList

  // These replacements will in practice rename all the classes from
  // org.threeten to java.time
  //
  // !!! WARNING: AVOID MODIFYING FILE CONTENTS HERE MORE THAN ABSOLUTELY NECESSARY !!!
  //  - The more significant the change, in terms of changing source code position
  //    (line number + column), the more broken the Scala.js source maps will be,
  //    preventing debugging of Scala.js code that uses scala-java-code in the browser.
  //  - Line-for-line replacements of `package/import x` with `package/import y` are
  //    mostly ok because they don't affect the remaining code in the file.
  def replacements(line: String): String =
    line
      .replaceAll("package org.threeten$", "package java")
      .replaceAll("package object bp", "package object time")
      .replaceAll("package org.threeten.bp", "package java.time")
      .replaceAll("""import org.threeten.bp(\..*)?(\.[A-Z_{][^\.]*)""", "import java.time$1$2")
      .replaceAll("import zonedb.threeten", "import zonedb.java")
      .replaceAll("private\\s*\\[bp\\]", "private[time]")

  // Visit each file and read the content replacing key strings
  generatedFiles.foreach { f =>
    val replacedLines = IO.readLines(f).map(replacements)
    IO.writeLines(f, replacedLines)
  }
  generatedFiles
}

lazy val core = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Full)
  .in(file("core"))
  .disablePlugins(TypelevelScalaJSGitHubPlugin)
  .settings(commonSettings)
  .settings(
    name                                          := "scala-java-time",
    libraryDependencies += ("org.portable-scala" %%% "portable-scala-reflect" % "1.1.3")
      .cross(CrossVersion.for3Use2_13)
  )
  .jsSettings(
    scalacOptions ++= {
      if (tlIsScala3.value) Seq("-scalajs-genStaticForwardersForNonTopLevelObjects")
      else Seq("-P:scalajs:genStaticForwardersForNonTopLevelObjects")
    },
    scalaJsGithubSourceMaps("core/shared"),
    Compile / sourceGenerators += Def.task {
      val srcDirs        = (Compile / sourceDirectories).value
      val destinationDir = (Compile / sourceManaged).value
      copyAndReplace(srcDirs, destinationDir, createNestedDirs = true)
    }.taskValue,
    libraryDependencies ++= Seq(
      "io.github.cquiroz" %%% "scala-java-locales" % scalajavaLocalesVersion
    )
  )
  .nativeSettings(
    scalacOptions += "-P:scalanative:genStaticForwardersForNonTopLevelObjects",
    Compile / sourceGenerators += Def.task {
      val srcDirs        = (Compile / sourceDirectories).value
      val destinationDir = (Compile / sourceManaged).value
      copyAndReplace(srcDirs, destinationDir)
    }.taskValue,
    libraryDependencies ++= Seq(
      "io.github.cquiroz" %%% "scala-java-locales" % scalajavaLocalesVersion
    )
  )

lazy val tzdb = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Full)
  .in(file("tzdb"))
  .settings(commonSettings)
  .settings(
    name        := "scala-java-time-tzdb",
    includeTTBP := true,
    dbVersion   := TzdbPlugin.Version(tzdbVersion)
  )
  .jsSettings(
    // Also generate a portable copy of the data, linked only on Wasm targets without a JS host.
    tzdbWasmSupport := true,
    Compile / sourceGenerators += Def.task {
      val srcDirs        = (Compile / sourceManaged).value
      val destinationDir = (Compile / sourceManaged).value
      copyAndReplace(Seq(srcDirs), destinationDir)
    }.taskValue
  )
  .nativeSettings(
    tzdbPlatform := TzdbPlugin.Platform.Native,
    Compile / sourceGenerators += Def.task {
      val srcDirs        = (Compile / sourceManaged).value
      val destinationDir = (Compile / sourceManaged).value
      copyAndReplace(Seq(srcDirs), destinationDir)
    }.taskValue
  )
  .jvmSettings(
    tzdbPlatform := TzdbPlugin.Platform.Jvm
  )
  .dependsOn(core)
  .enablePlugins(TzdbPlugin)

// The same Scala.js tzdb as `tzdb`, but compiled with a Scala Next compiler, published as
// `scala-java-time-tzdb-scala3-next`. `tzdb` stays on the Scala 3 LTS line of `core`.
//
// The provider's `@EnableReflectiveInstantiation` registration runs in a static initializer,
// which the linker always keeps. Scala 3 < 3.10.1 emits it with the js.Array-based
// `Reflect.registerInstantiatableClass`, which does not link on Wasm without a JS host.
// 3.10.1 emits the Scala-typed `registerInstantiatableClassV2` (scala/scala3@3bb676972,
// defined in scalajs-library since 1.20). Use this artifact instead of `tzdb` (never both: they
// contain the same classes) on such Wasm targets. It requires Scala 3.10.1 or newer.
lazy val tzdbScala3Next = project
  .in(file("tzdb-scala3-next"))
  .enablePlugins(ScalaJSPlugin, TzdbPlugin)
  .settings(commonSettings)
  .settings(
    name               := "scala-java-time-tzdb-scala3-next",
    scalaVersion       := scala3Next,
    crossScalaVersions := Seq(scala3Next),
    // New artifact: no earlier release to check binary compatibility against
    tlMimaPreviousVersions := Set.empty,
    // `++ 2.12` / `++ 2.13` cannot switch this project, but it stays in `rootJS`, now next to a
    // Scala 2 `core`, whose `_sjs1_2.1x` artifact a Scala 3 project cannot resolve or read.
    // There, drop the dependency on `core` and skip it (compile, publish, publishLocal), so the
    // `+publish` of a release publishes it only in the Scala 3 runs.
    projectDependencies := {
      if ((core.js / tlIsScala3).value) projectDependencies.value
      else projectDependencies.value.filterNot(_.name == (core.js / moduleName).value)
    },
    skip := !(core.js / tlIsScala3).value,
    // `skip` also skips `update`, which fails unless a cached `+update` result exists
    update / skip := false,
    includeTTBP        := true,
    dbVersion          := TzdbPlugin.Version(tzdbVersion),
    tzdbWasmSupport    := true,
    Compile / sourceGenerators += Def.task {
      val srcDirs        = (Compile / sourceManaged).value
      val destinationDir = (Compile / sourceManaged).value
      copyAndReplace(Seq(srcDirs), destinationDir)
    }.taskValue
  )
  .dependsOn(core.js)

lazy val tests = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Full)
  .in(file("tests"))
  .enablePlugins(NoPublishPlugin)
  .settings(commonSettings)
  .settings(
    name               := "tests",
    Keys.`package`     := file(""),
    libraryDependencies +=
      "org.scalatest" %%% "scalatest" % "3.2.20" % Test,
    scalacOptions ~= (_.filterNot(
      Set("-Wnumeric-widen", "-Ywarn-numeric-widen", "-Ywarn-value-discard", "-Wvalue-discard")
    ))
  )
  .jvmSettings(
    // Fork the JVM test to ensure that the custom flags are set
    Test / fork                        := true,
    Test / baseDirectory               := baseDirectory.value.getParentFile,
    // Use CLDR provider for locales
    // https://docs.oracle.com/javase/8/docs/technotes/guides/intl/enhancements.8.html#cldr
    Test / javaOptions ++= Seq("-Duser.language=en",
                               "-Duser.country=US",
                               "-Djava.locale.providers=CLDR"
    ),
    Test / classLoaderLayeringStrategy := ClassLoaderLayeringStrategy.Flat
  )
  .platformsSettings(JSPlatform, NativePlatform)(
    Test / parallelExecution := false,
    Test / sourceGenerators += Def.task {
      val srcDirs        = (Test / sourceDirectories).value
      val destinationDir = (Test / sourceManaged).value
      copyAndReplace(srcDirs, destinationDir)
    }.taskValue,
    libraryDependencies ++= Seq(
      "io.github.cquiroz" %%% "locales-full-db" % scalajavaLocalesVersion
    )
  )
  .jsSettings(
    // The tests assert JVM-compliant NullPointerExceptions; since Scala.js 1.21
    // null dereferences default to UndefinedBehaviorError, so opt the test linker
    // into compliant null-pointer semantics.
    Test / scalaJSLinkerConfig ~= {
      _.withSemantics(_.withNullPointers(CheckedBehavior.Compliant))
    }
  )
  .dependsOn(core, tzdb)

val zonesFilterFn = (x: String) => x == "Europe/Helsinki" || x == "America/Santiago"

lazy val demo = crossProject(JSPlatform, JVMPlatform, NativePlatform)
  .in(file("demo"))
  .dependsOn(core)
  .enablePlugins(TzdbPlugin, NoPublishPlugin)
  .settings(
    name           := "demo",
    Keys.`package` := file(""),
    zonesFilter    := zonesFilterFn,
    dbVersion      := TzdbPlugin.Version(tzdbVersion),
    // delegate test to run, so that it is invoked during test step in ci
    Test / test    := (Compile / run).toTask("").value
  )
  .jsSettings(
    scalaJSUseMainModuleInitializer := true
  )
  .jvmSettings(
    tzdbPlatform := TzdbPlugin.Platform.Jvm
  )
  .nativeSettings(
    tzdbPlatform := TzdbPlugin.Platform.Native
  )

def scalaJsGithubSourceMaps(projectDir: String) =
  // - Unfortunately we can only specify one `projectDir`.
  //   So, if our JS project has sources in both `core/js` and `core/shared`,
  //   we can only pick one of those, and all sources in the other one will have
  //   broken URLs in source maps.
  // - The root of the problem is that in `copyAndReplace` we copy the contents of
  //   multiple source directories into a single src_managed directory, and so we
  //   lose information about where our sources originally came from, and even if we
  //   could capture or recover this information, the syntax of `mapSourceURI` option
  //   doesn't allow more than one mapping, so we probably wouldn't be able to use it
  //   to create multiple mappings.
  // - Also, for the same reason, we are unable to map sources that are not copied
  //   to src_managed (stuff under java.util). Those will have invalid file: URLs.
  // - In the future, maybe we can somehow adjust the folder structure inside `src_managed`
  //   to introduce new top level directories matching project names (`core`).
  // - The CI env var is set by Github actions automatically.
  //   We only want this transformation to run when creating & publishing an artifact to Maven,
  //   as this lets us use the original local file paths for local dev / publishLocal.
  // ---
  // - How to test changes to this code locally:
  //   - Make sure the sys.env.get("CI") filter passes, one way or another
  //   - publishLocal the core project (press enter to skip passphrase, don't need signing)
  //   - find the resulting jar – see file path in sbt output. Open it (it's a zip archive).
  //   - find .sjsir files inside the jar, open some of them with plain text editor
  //   - in the first bytes of the binary, observe the raw.githubusercontent.com URL in plaintext
  //   - copy-paste that URL into the browser.
  //     - It should show the contents of this file on github (subject to caveats above)
  //     - If it doesn't, make sure the version / commit hash you have locally exists on github (or fake it).
  scalacOptions ++= sys.env.get("CI").map { _ =>
    val localCopiedSourcesPath = (Compile / sourceManaged).value.toURI
    val remoteSourcesPath      =
      s"https://raw.githubusercontent.com/cquiroz/scala-java-time/${git.gitHeadCommit.value.get}/${projectDir}/src/main/"
    val sourcesOptionName      =
      if (tlIsScala3.value) "-scalajs-mapSourceURI" else "-P:scalajs:mapSourceURI"
    s"${sourcesOptionName}:$localCopiedSourcesPath->$remoteSourcesPath"
  }
