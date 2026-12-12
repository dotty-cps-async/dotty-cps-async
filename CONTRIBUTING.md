

Build:

```
sbt compile
```

The default Scala version is 3.9.0. The cross-build also covers Scala 3.8.4 and 3.10.1.
Library artifacts built with the default version require Scala 3.9 or later
in consuming projects.

Note: the build needs a large JVM heap (the Scala Native toolchain runs inside
the sbt JVM). `.sbtopts` sets `-Xmx8g`; with sbt's 1G default, `sbt test` ends
up spending all its time in GC and looks like it hangs.

Regenerate docs:

```
sbt makeSite
sbt previewSite
```
(Sphinx should be installed)


Publish new docs on github:
```
sbt ghpagesPushSite
```

Publish locally (for testing with dependent projects):
```
sbt publishLocal
```

Note: up to Scala 3.3.7, this needed a workaround
(`sbt 'set every (Compile / doc) := (Compile / doc / target).value' publishLocal`)
because of a thread-safety bug in scaladoc: when sbt generated docs for several
subprojects in parallel, a `NullPointerException` was thrown in
`SignatureBuilder.content()` inside `MemberRenderer`. This no longer reproduces
on 3.3.8, so plain `publishLocal` works.

Publish new release:

1. Set `ThisBuild / version` in `build.sbt` to the release version (`sonaRelease`
   refuses `-SNAPSHOT` versions), and the release date in
   `docs/changelogs/changelog-<version>.md`.

2. Publish:
   ```
   rm -rf target/sona-staging
   sbt +publishSigned
   sbt sonaRelease
   ```
   `sonaRelease` uploads everything in `target/sona-staging`, so remove old publishes
   first. `+publishSigned` publishes the library modules only for the default Scala
   version (`publish / skip` for the others), the compiler plugin for each of
   `supportedScalaVersions`. `sbt sonaUpload` instead of `sonaRelease` uploads without
   releasing: the deployment is then published from the Central Portal.

3. Commit the version, tag it, and create the GitHub release with the changelog:
   ```
   git commit -m "<version>" build.sbt docs/changelogs/changelog-<version>.md
   git tag -a <version> -m "Release <version>"
   git push origin master <version>
   gh release create <version> --title <version> --notes-file docs/changelogs/changelog-<version>.md
   ```

4. Set `ThisBuild / version` to the next `-SNAPSHOT` version, commit and push.
