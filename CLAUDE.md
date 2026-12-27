# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project overview

`scala-java-time` is a Scala implementation of the `java.time` API (JSR-310), derived from the BSD-licensed reference implementation before it was contributed to OpenJDK. It cross-builds for Scala 2.12, 2.13, and 3 on three platforms: JVM, Scala.js, and Scala Native.

## Build commands

Use the bundled `./sbt` launcher (the GitHub Actions CI uses it too).

- Compile everything: `./sbt compile`
- Run all tests on the JVM: `./sbt testsJVM/test`
- Run tests on Scala.js / Native: `./sbt testsJS/test` / `./sbt testsNative/test`
- Single test (ScalaTest): `./sbt "testsJVM/testOnly *TestLocalDate"` (use `-- -z "substring"` to filter by test name)
- Switch Scala version: `./sbt ++3.3.3 testsJVM/test` (or `++2.12.17`, `++2.13.14`)
- Demo project (also acts as a smoke test in CI): `./sbt demoJVM/run`
- Publish locally: `./sbt publishLocal`

The aggregate root projects are `rootJVM`, `rootJS`, `rootNative` (e.g. `./sbt rootJVM/test`).

## Architecture

### Source layout and the `org.threeten.bp` → `java.time` rewrite

All hand-written source lives under `core/shared/src/main/scala/org/threeten/bp/` (and the parallel `tests/` tree). At publish time, `build.sbt`'s `copyAndReplace` task copies these sources into `sourceManaged` and rewrites packages/imports so the published artifact exposes them as `java.time.*`:

- `package org.threeten` → `package java`
- `package object bp` → `package object time`
- `import org.threeten.bp.X` → `import java.time.X`
- `private[bp]` → `private[time]`

Implications when editing:

- **Always edit the `org.threeten.bp` sources** — the `java.time` versions are generated.
- The replacement is line-based. Per the warning in `build.sbt`, **avoid changes that shift line/column positions more than necessary** so Scala.js source maps stay aligned. Prefer in-place edits over reformatting.
- Files under a `util/` directory are excluded from the rewrite (these are JDK-style helpers that stay in their own namespace).
- The JVM build uses the sources directly (under `org.threeten.bp`); only JS and Native go through the rewrite step.

### Modules

- `core` — the `java.time` implementation (`Instant`, `Duration`, `LocalDate`, `ZonedDateTime`, …, plus `chrono`, `format`, `temporal`, `zone` subpackages).
- `tzdb` — packages the IANA Time Zone Database via the `TzdbPlugin` (`tzdbVersion` in `build.sbt`). Platform-specific: `Platform.Jvm` for JVM, `Platform.Native` for Native, generated sources for JS.
- `tests` — ScalaTest suites cross-published; depends on `core` and `tzdb`. JVM tests fork and force `-Duser.language=en -Duser.country=US -Djava.locale.providers=CLDR`; non-JVM platforms run sequentially.
- `demo` — small executable used as the CI "does it run" check (its `Test / test` is wired to `Compile / run`). Restricts tzdb to `Europe/Helsinki` and `America/Santiago` via `zonesFilter`.

### Output size

Small Scala.js output is a goal next to fidelity to the Java API. Measure it with:

    ./sbt ++3.9.0 sizes

The `sizes` command in `build.sbt` links three apps from `demo/shared/src/main/scala/demo/` with `fullLinkJS`, each on its own, and prints the raw and gzip size of `main.js`:

- `demo.SizeMinimal` — date and time arithmetic only; the floor every user pays.
- `demo.SizeFormat` — adds formatting and parsing.
- `demo.DemoApp` — adds zones by name and the tzdb.

To measure a change:

1. Run `sizes` on `main` and on the branch, with the same Scala and Scala.js versions. The compiler version alone moves the numbers by several percent.
2. Compare raw bytes. Gzip can move by a byte between a clean and an incremental build.
3. Check all three apps: the linker drops unreachable code, so a change can help one app and not the others.
4. When a change lands, update the baseline table in `demo/sizes.md`.

`demo/sizes.md` holds the baseline and the `source-map-explorer` steps that show which source files the bytes come from. Most of the output is the Scala standard library and the Scala.js javalib, pulled in by what this library calls, so removing a use of a heavy class (collections, `String.format`, regex) often saves more than shrinking this library's own code.

### Locales

Scala.js and Native builds depend on `scala-java-locales` (and `locales-full-db` in tests) for locale data, since the JDK's locale machinery isn't available off-JVM.

## Conventions

- Spaces, no tabs; no trailing whitespace.
- Don't push to remotes.
- Use `git mv` (not `mv`) when moving files.
- Keep comments sparse — only where the "why" isn't obvious. The codebase mirrors the original threeten-bp layout closely; large refactors of structure work against the source-map preservation goal above.
