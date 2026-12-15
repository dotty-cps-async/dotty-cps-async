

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

   Before `sonaRelease`, compare the staged jars with the previous release: sbt 2 may
   package outputs restored from its cache (`~/Library/Caches/sbt/v2`, not removed by
   `clean`), and a corrupted cached output went into the 1.4.1 compiler plugin for 3.9.0
   (41 MB instead of 1.2 MB). Jar sizes and entry counts should be close to the previous ones:
   ```
   find target/sona-staging -name '*.jar' ! -name '*-sources.jar' ! -name '*-javadoc.jar' \
     -exec sh -c 'printf "%10s %6s  %s\n" $(stat -f %z "$1") $(unzip -Z1 "$1" | wc -l) "${1##*/}"' _ {} \;
   ```

3. Copy the release to the Maven repository on GitHub Pages,
   https://dotty-cps-async.github.io/maven-repo/ (repository `dotty-cps-async/maven-repo`):
   the same files as on Maven Central.
   ```
   gh repo clone dotty-cps-async/maven-repo   # once
   cd maven-repo
   ./add-release.sh <dotty-cps-async>/target/sona-staging
   git add io && git commit -m "dotty-cps-async <version>" && git push
   ```
   `add-release.sh` copies the staged files, writes `maven-metadata.xml` for each artifact,
   never replaces a file already there and refuses `-SNAPSHOT` versions.

   When Maven Central can't take the release right away (its monthly publishing limit),
   this step can go first: keep `target/sona-staging` and run `sonaRelease` on the same
   files later, without rebuilding, with `sbt 'set ThisBuild / version := "<version>"; sonaRelease'`
   if `build.sbt` already has the next `-SNAPSHOT` version.

4. Commit the version, tag it, and create the GitHub release with the changelog:
   ```
   git commit -m "<version>" build.sbt docs/changelogs/changelog-<version>.md
   git tag -a <version> -m "Release <version>"
   git push origin master <version>
   gh release create <version> --title <version> --notes-file docs/changelogs/changelog-<version>.md
   ```

5. Set `ThisBuild / version` to the next `-SNAPSHOT` version, commit and push.
