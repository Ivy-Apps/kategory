# Android stack

| tool | purpose | standard item | Justfile recipe | CI step | traps |
|---|---|---|---|---|---|
| Gradle wrapper and `gradle/libs.versions.toml` | build, one source of versions | - | every recipe calls `./gradlew` | `actions/setup-java` (temurin 21) and `gradle/actions/setup-gradle` with `cache-provider: basic` | Pin every plugin and library in the catalog. The default cache provider is proprietary for private repos. |
| Nix dev shell with a JDK, just and the Android SDK, optional | toolchain | - | - | - | Set compileSdk to a platform the dev shell has: its SDK is read-only. On NixOS, override the Maven aapt2 with `android.aapt2FromMavenOverride`. Run one Gradle JVM with a 4g heap. |
| ktfmt via Spotless | format | `formatter` | `fmt` runs `spotlessApply`; `check` runs `spotlessCheck` | - | - |
| Android Lint | Android lint | `linter` | `lint` runs `lintDebug` | - | `lint-baseline.xml` is the baseline and only shrinks. Lint is memory-heavy: never run two at once. |
| detekt | Kotlin lint | `linter` | runs inside `lint` | - | 1.23.8 reports false positives on Kotlin 2.3+, and 2.0 (`dev.detekt`) is alpha. Pin one and keep its baseline file. |
| JUnit4, kotlin.test and Robolectric | unit tests | `unit-tests` | `test` runs `testDebugUnitTest` | - | JUnit5 or the kotest runner needs the mannodermaus plugin. |
| Paparazzi `2.0.0-alpha05.1` | UI snapshots | `snapshot-tests` | `snapshots-accept` runs `recordPaparazziDebug`; `check` runs `verifyPaparazziDebug` | Upload `build/paparazzi/failures` on failure | Alpha only: pin one version, and it needs Java 21. Robolectric in the same JVM breaks it (paparazzi#1979): keep it in its own module. Never auto-commit re-recorded goldens. |
| Paparazzi on Gradle 9 | UI snapshots | `snapshot-tests` | - | - | Its HTML reporter breaks (paparazzi#2111). Add `tasks.withType<Test>().configureEach { reports.html.required = false }` in each Paparazzi module. |
| kotest-property as a library | property tests | `property-tests` | runs inside `test` | - | Use it under JUnit4. Print the seed on failure. |
| Konsist | architecture | `architecture-checks` | `architecture` runs `./gradlew :konsist-test:test` | - | Konsist 1.0 is beta. |
| PIT via `pl.droidsonroids.pitest` | mutation | `mutation-testing` | `mutation` runs `pitestDebug` | Its own workflow, never in `just check` | Slow, and noisy on Kotlin without a commercial plugin. |
