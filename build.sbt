val dottyVersion = "3.9.0"
val supportedScalaVersions = Seq(dottyVersion, "3.8.4", "3.10.1")

import scala.scalanative.build._

ThisBuild / version := "1.4.3-SNAPSHOT"
ThisBuild / versionScheme := Some("semver-spec")
ThisBuild / publishTo := localStaging.value

val sharedSettings = Seq(
  organization := "io.github.dotty-cps-async",
  scalaVersion := dottyVersion,
  name := "dotty-cps-async",
  // Fail when the class tree contains a copy of itself (cps/cps/plugin/X.class next to cps/plugin/X.class):
  // a symlink loop in a classes directory, archived by the sbt 2 cache, shipped such a jar in 1.4.1
  // (dotty-cps-async-compiler-plugin_3.9.0). `clean` does not drop it: remove the entries from ~/Library/Caches/sbt/v2.
  Compile / packageBin / mappings := {
    val entries = (Compile / packageBin / mappings).value
    val paths = entries.map(_._2).toSet
    val nested = paths.filter { p =>
      val segments = p.split('/')
      p.endsWith(".class") && (1 until segments.length - 1).exists(i => paths(segments.drop(i).mkString("/")))
    }
    if (nested.nonEmpty)
      sys.error(s"${name.value}: ${nested.size} classes are nested copies of the class tree, e.g. ${nested.min}")
    entries
  }
)

lazy val root = project
  .in(file("."))
  .aggregate(cps.js, cps.jvm, cps.native, compilerPlugin, cpsLoomAddOn, logic.jvm, logic.js, logic.native)
  .settings(
    SiteScaladocPlugin.scaladocSettings(CpsJVM, cps.jvm / Compile / packageDoc / mappings, "api/jvm"),
    SiteScaladocPlugin.scaladocSettings(CpsJS, cps.js / Compile / packageDoc / mappings, "api/js"),
    SiteScaladocPlugin.scaladocSettings(CpsNative, cps.native / Compile / packageDoc / mappings, "api/native"),
    SiteScaladocPlugin.scaladocSettings(Root, logic.jvm / Compile / packageDoc / mappings, "api/logic/jvm"),
    siteDirectory := baseDirectory.value / "target" / "site",
    git.remoteRepo := "git@github.com:rssh/dotty-cps-async.git",
    publishArtifact := false,
    scalaVersion := dottyVersion,
    crossScalaVersions := Seq()
  )
  .enablePlugins(SphinxPlugin, SiteScaladocPlugin, GhpagesPlugin)
  .disablePlugins(MimaPlugin)

lazy val cps = crossProject(JSPlatform, JVMPlatform, NativePlatform)
  .in(file("."))
  .settings(sharedSettings)
  .disablePlugins(SitePreviewPlugin)
  .jvmSettings(
    scalacOptions ++= Seq( // "-Yexplicit-nulls",
      "-unchecked",
      "-Ydebug-trace",
      "-Ydebug-names",
      "-Xprint-types",
      "-Ydebug",
      "-uniqid",
      "-Xcheck-macros",
      "-Ycheck:macro",
      "-Yprint-syms"
    ),
    // -explain
    // -Ydebug-error
    // -Ydebug-tree-with-id -1
    Compile / doc / scalacOptions := Seq(
      "-groups",
      "-source-links:shared=github://rssh/dotty-cps-async/master#shared",
      "-source-links:jvm=github://rssh/dotty-cps-async/master#jvm"
    ),
    libraryDependencies += "com.github.sbt" % "junit-interface" % "0.13.3" % "test",
    crossScalaVersions := supportedScalaVersions,
    publish / skip := (scalaVersion.value != dottyVersion),
    mimaPreviousArtifacts := Set("com.github.rssh" %% "dotty-cps-async" % "1.0.3")
  )
  .jsSettings(
    scalaJSUseMainModuleInitializer := true,
    Compile / doc / scalacOptions := Seq(
      "-groups",
      "-source-links:shared=github://rssh/dotty-cps-async/master#shared",
      "-source-links:js=github://rssh/dotty-cps-async/master#js"
    ),
    libraryDependencies += "org.scala-js" % "scalajs-junit-test-runtime_2.13" % "1.23.0" % Test,
    crossScalaVersions := supportedScalaVersions,
    publish / skip := (scalaVersion.value != dottyVersion),
    mimaFailOnNoPrevious := false
  )
  .nativeSettings(
    libraryDependencies += "org.scala-native" %% "junit-runtime" % nativeVersion % Test,
    addCompilerPlugin(("org.scala-native" % "junit-plugin" % nativeVersion).cross(CrossVersion.full).platform(Platform.jvm))
    // nativeConfig ~= {
    //    _.withSourceLevelDebuggingConfig(_.enableAll) // enable generation of debug informations
    //    .withOptimize(false)  // disable Scala Native optimizer
    //    .withMode(scalanative.build.Mode.debug) // compile using LLVM without optimizations
    // }

  )

lazy val CpsJVM = config("cps.jvm")
lazy val CpsJS = config("cps.js")
lazy val CpsNative = config("cps.native")
lazy val Root = config("root")

lazy val cpsLoomAddOn = project
  .in(file("jvm-loom-addon"))
  .dependsOn(cps.jvm)
  .disablePlugins(SitePreviewPlugin)
  .settings(sharedSettings)
  .settings(
    name := "dotty-cps-async-loom",
    scalacOptions ++= Seq("-Xtarget:21", "-explain" /*, "-color:never"*/ ),
    libraryDependencies += "com.github.sbt" % "junit-interface" % "0.13.3" % "test",
    crossScalaVersions := supportedScalaVersions,
    publish / skip := (scalaVersion.value != dottyVersion)
  )

lazy val cpsLoomTest = project
  .in(file("jvm-loom-tests"))
  .dependsOn(cps.jvm, cpsLoomAddOn)
  .disablePlugins(SitePreviewPlugin)
  .settings(sharedSettings)
  .settings(name := "dotty-cps-async-loom-test")
  .settings(
    // TODO: remove sources, add dependency from java
    // Compile / unmanagedSourceDirectories ++= Seq(
    //     baseDirectory.value / ".." / "jvm" / "src" / "main" / "scala",
    //     baseDirectory.value / ".." / "shared" / "src" / "main" / "scala",
    // ),
    Compile / unmanagedSourceDirectories := Seq(),
    Test / unmanagedSourceDirectories ++= Seq(
      baseDirectory.value / ".." / "jvm" / "src" / "test" / "scala",
      baseDirectory.value / ".." / "shared" / "src" / "test" / "scala"
    ),
    libraryDependencies += "com.github.sbt" % "junit-interface" % "0.13.3" % "test",
    Test / fork := true,
    crossScalaVersions := supportedScalaVersions
    // for macos
    // Test/javaHome := Some(file("/Library/Java/JavaVirtualMachines/jdk-19.jdk/Contents/Home/")),
    // for linux:
    // Test/javaHome := Some(file("/usr/lib/jvm/jdk-19")),

    // now we have jdk
    // Test/javaOptions ++= Seq(
    //   "--enable-preview",
    //   "--add-modules", "jdk.incubator.concurrent"
    // )
  )

lazy val compilerPlugin = project
  .in(file("compiler-plugin"))
  .dependsOn(cps.jvm, cps.js % "test->compile")
  .settings(sharedSettings)
  .disablePlugins(SitePreviewPlugin)
  .settings(
    name := "dotty-cps-async-compiler-plugin",
    libraryDependencies ++= Seq(
      "org.scala-lang" %% "scala3-compiler" % scalaVersion.value % "provided",
      "com.github.sbt" % "junit-interface" % "0.13.3" % "test",
      ("org.scala-js" %% "scalajs-linker" % "1.23.0").cross(CrossVersion.for3Use2_13) % "test",
      ("org.scala-js" %% "scalajs-env-nodejs" % "1.7.0").cross(CrossVersion.for3Use2_13) % "test"
    ),
    crossVersion := CrossVersion.full,
    crossScalaVersions := supportedScalaVersions,
    // The javadoc jar, which Maven Central requires, contains only a README, without scaladoc: it is of no use for a compiler
    // plugin, and it took 1.5-3.4 MB for each Scala version of the monthly publishing limit of Maven Central.
    Compile / packageDoc / mappings := {
      val readme = target.value / "javadoc-stub" / "README.md"
      IO.write(
        readme,
        s"# ${name.value}\n\nThe compiler plugin of dotty-cps-async: https://dotty-cps-async.github.io/dotty-cps-async/\n"
      )
      Seq(fileConverter.value.toVirtualFile(readme.toPath) -> "README.md")
    },
    // TODO: split test into subdirectories.
    // Test/scalacOptions ++= {
    //   val jar = (Compile / packageBin).value
    //   Seq(s"-Xplugin:${jar.getAbsolutePath}", s"-Jdummy=${jar.lastModified}",
    //        "-color:never",
    //        "-explain"
    //      )
    // },
    Test / fork := true,
    // These tests compile fixtures from testdata outside sbt's tracked sources.
    // Always run them so fixture-only edits cannot reuse a successful test result.
    Test / test := (Test / testOnly).evaluated,
    // sbt 2 starts the forked test JVM with only its own test worker on java.class.path,
    // while the tests invoke dotc on the test classpath -- so hand it over explicitly.
    Test / javaOptions += {
      val conv = fileConverter.value
      val cp = (Test / fullClasspath).value.map(e => conv.toPath(e.data).toFile.getAbsolutePath)
      s"-Dcps.test.classpath=${cp.mkString(java.io.File.pathSeparator)}"
    }
  )

lazy val compilerPluginTests = crossProject(JSPlatform, JVMPlatform, NativePlatform)
  .in(file("compiler-plugin-tests"))
  .dependsOn(cps)
  .jvmConfigure(_.dependsOn(compilerPlugin))
  .jsConfigure(_.dependsOn(compilerPlugin))
  .nativeConfigure(_.dependsOn(compilerPlugin))
  .disablePlugins(SitePreviewPlugin)
  .settings(sharedSettings)
  .settings(
    name := "dotty-cps-compiler-plugin-tests",
    libraryDependencies ++= Seq(
      // the compiler itself is a jvm artifact, also on the js/native platforms
      ("org.scala-lang" %% "scala3-compiler" % scalaVersion.value % "provided").platform(Platform.jvm),
      "com.github.sbt" % "junit-interface" % "0.13.3" % "test"
    ),
    Compile / unmanagedSourceDirectories := Seq(),
    Test / unmanagedSourceDirectories ++= Seq(
      baseDirectory.value / ".." / ".." / "shared" / "src" / "test" / "scala"
    ),
    Test / scalacOptions ++= {
      // sbt 2 hands out virtual file refs, the compiler wants a real path
      val conv = fileConverter.value
      val jar = conv.toPath((compilerPlugin / Compile / packageBin).value).toFile
      Seq(s"-Xplugin:${jar.getAbsolutePath}", s"-Jdummy=${jar.lastModified}", "-color:never", "-explain")
    },
    crossScalaVersions := supportedScalaVersions
  )
  .jvmSettings(
    Test / parallelExecution := false,
    libraryDependencies += "com.github.sbt" % "junit-interface" % "0.13.3" % "test",
    Test / unmanagedSourceDirectories ++= Seq(
      baseDirectory.value / ".." / ".." / "jvm" / "src" / "test" / "scala"
    ),
    Test / unmanagedSources / excludeFilter := "TestSF1W1.scala" || "TestSL3.scala" || "TestSF4.scala"
  )
  .jsSettings(
    scalaJSUseMainModuleInitializer := true,
    libraryDependencies += "org.scala-js" % "scalajs-junit-test-runtime_2.13" % "1.23.0" % Test,
    mimaFailOnNoPrevious := false,
    Test / unmanagedSourceDirectories ++= Seq(
      baseDirectory.value / ".." / ".." / "js" / "src" / "test" / "scala"
    ),
    Test / unmanagedSources / excludeFilter := "TestSF1W1.scala" || "TestSL3.scala" || "TestSF4.scala"
  )
  .nativeSettings(
    libraryDependencies += "org.scala-native" %% "junit-runtime" % nativeVersion % Test,
    addCompilerPlugin(("org.scala-native" % "junit-plugin" % nativeVersion).cross(CrossVersion.full).platform(Platform.jvm)),
    Test / unmanagedSourceDirectories ++= Seq(
      baseDirectory.value / ".." / ".." / "native" / "src" / "test" / "scala"
    ),
    Test / unmanagedSources / excludeFilter := "TestSF1W1.scala" || "TestSL3.scala" || "TestSF4.scala"
  )

lazy val logic = crossProject(JSPlatform, JVMPlatform, NativePlatform)
  .in(file("logic"))
  .dependsOn(cps)
  .settings(sharedSettings)
  .disablePlugins(SitePreviewPlugin)
  .settings(
    name := "dotty-cps-async-logic",
    libraryDependencies += "com.github.sbt" % "junit-interface" % "0.13.3" % "test",
    crossScalaVersions := supportedScalaVersions,
    publish / skip := (scalaVersion.value != dottyVersion)
  )
  .jsSettings(
    scalaJSUseMainModuleInitializer := true,
    libraryDependencies += "org.scala-js" % "scalajs-junit-test-runtime_2.13" % "1.23.0" % Test
  )
  .nativeSettings(
    libraryDependencies += "org.scala-native" %% "junit-runtime" % nativeVersion % Test,
    addCompilerPlugin(("org.scala-native" % "junit-plugin" % nativeVersion).cross(CrossVersion.full).platform(Platform.jvm))
  )
