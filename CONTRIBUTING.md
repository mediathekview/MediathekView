<!-- omit in toc -->
# Contributing to MediathekView

First off, thanks for taking the time to contribute! ❤️

All types of contributions are encouraged and valued. See the [Table of Contents](#table-of-contents) for different ways to help and details about how this project handles them. Please make sure to read the relevant section before making your contribution. It will make it a lot easier for us maintainers and smooth out the experience for all involved. The community looks forward to your contributions. 🎉

> And if you like the project, but just don't have time to contribute, that's fine. There are other easy ways to support the project and show your appreciation, which we would also be very happy about:
> - Star the project
> - Share it on social media
> - Link to it from your project's README
> - Mention the project at local meetups and tell your friends/colleagues

MediathekView covers public broadcasters in Germany, Austria, and Switzerland. The interface and many issues are in German. You're welcome to file issues or ask questions in English.
<!-- omit in toc -->
## Table of Contents

- [I Have a Question](#i-have-a-question)
- [I Want To Contribute](#i-want-to-contribute)
  - [Reporting Bugs](#reporting-bugs)
  - [Suggesting Enhancements](#suggesting-enhancements)
  - [Your First Code Contribution](#your-first-code-contribution)
  - [Improving The Documentation](#improving-the-documentation)
- [Code style and workflow](#code-style-and-workflow)
  - [Branch names and pull requests](#branch-names-and-pull-requests)
  - [Commit Messages](#commit-messages)
- [Join The Project Team](#join-the-project-team)


## I Have a Question

> If you want to ask a question, we assume that you have read the available [Documentation](https://mediathekview.de/anleitung/).

Please use the [forum](https://forum.mediathekview.de) to ask questions, give feedback, or report missing films.

## I Want To Contribute

> ### Legal Notice <!-- omit in toc -->
> When contributing to this project, you must agree that you have authored 100% of the content, that you have the necessary rights to the content and that the content you contribute may be provided under the project license.

### Reporting Bugs

<!-- omit in toc -->
#### Before Submitting a Bug Report

Check whether the issue still occurs in the latest release. Search the [issue tracker](https://github.com/mediathekview/MediathekView/issues) and the [forum](https://forum.mediathekview.de) for existing reports.

Use this repository for desktop client bugs. Report crawler bugs to [MServer](https://github.com/mediathekview/MServer) and web client bugs to [MediathekViewWeb](https://github.com/mediathekview/MediathekViewWeb).

<!-- omit in toc -->
#### How Do I Submit a Good Bug Report?

> You must never report security related issues, vulnerabilities or bugs to the issue tracker, or elsewhere in public. Instead sensitive bugs must be sent by email to <info@mediathekview.de>.

Open a [GitHub issue](https://github.com/mediathekview/MediathekView/issues/new) and include the following details.

- Exact MediathekView version, OS version, CPU architecture, and installation type (for example, installer, portable archive, or source build).
- Java version if you use a separate Java runtime.
- Steps to reproduce the issue, what you expected, and what happened. Mention whether the issue happens every time and, if known, the last version that worked.
- A relevant log excerpt or error message. See the [user manual](https://mediathekview.de/anleitung/#hilfe) for how to collect a log. Remove personal information such as usernames and home directory paths before posting it publicly.

<!-- Maintainers: Confirm the current triage labels and process before documenting them here. -->


### Suggesting Enhancements

This section guides you through submitting an enhancement suggestion for MediathekView, **including completely new features and minor improvements to existing functionality**. Following these guidelines will help maintainers and the community to understand your suggestion and find related suggestions.

<!-- omit in toc -->
#### Before Submitting an Enhancement

- Make sure that you are using the latest version.
- Read the [documentation](https://mediathekview.de/anleitung/) carefully and find out if the functionality is already covered, maybe by an individual configuration.
- Perform a search on [GitHub](https://github.com/mediathekview/MediathekView/issues) and in the [Forum](https://forum.mediathekview.de) to see if the enhancement has already been suggested. If it has, add a comment to the existing issue instead of opening a new one.
- Explain the problem you want to solve and who would benefit.

<!-- omit in toc -->
#### How Do I Submit a Good Enhancement Suggestion?

Enhancement suggestions are tracked as [GitHub issues](https://github.com/mediathekview/MediathekView/issues).

- Use a **clear and descriptive title** for the issue to identify the suggestion.
- Provide a **step-by-step description of the suggested enhancement** in as many details as possible.
- **Describe the current behavior** and **explain which behavior you expected to see instead** and why. At this point you can also tell which alternatives do not work for you.
- Include a screenshot or short recording if it helps show the workflow or the part of the interface you want to change.

### Your First Code Contribution
#### Dev Environment
**JDK**

Use JDK 25 to build MediathekView. The `jdk.language.version` property in [pom.xml](pom.xml) defines the Java version for this checkout.

> [SDKMAN!](https://sdkman.io/) can install and manage JDKs.

**Build tool**

The [Maven](https://maven.apache.org/) Wrapper downloads the project's Maven version on first use. A separate Maven installation is optional.

**IDE**

We recommend [JetBrains IntelliJ IDEA](https://www.jetbrains.com/idea/). Open the checkout as a Maven project.


#### First steps

1. Install JDK 25.
2. Clone the Git repository.
    ```sh
    git clone https://github.com/mediathekview/MediathekView.git
    ```
3. Use these commands on macOS or Linux. Check that the first command after `cd` reports Java 25 before starting the build.

    ```sh
    cd MediathekView
    ./mvnw -v
    ./mvnw clean package
    ```

    In Windows PowerShell, follow the same steps with the Windows wrapper.

    ```powershell
    cd MediathekView
    .\mvnw.cmd -v
    .\mvnw.cmd clean package
    ```

The build runs the tests and writes `target/MediathekView.jar` and its runtime dependencies in `target/dependency/`. Keep the dependency directory next to the JAR.

#### Launch the packaged app on macOS

From the repository root, use the same JDK 25 as the build. This command uses a separate settings directory for development.

```sh
java -XX:+UseShenandoahGC -XX:ShenandoahGCHeuristics=compact \
  -XX:+UseStringDeduplication -XX:MaxRAMPercentage=50.0 \
  --enable-native-access=ALL-UNNAMED --add-modules=jdk.incubator.vector \
  --add-opens=java.base/java.lang=ALL-UNNAMED \
  -jar target/MediathekView.jar "$HOME/.mediathekview-dev"
```

Omit the final path to use your usual MediathekView settings.

#### Launch the packaged app on Linux

From the repository root in a graphical desktop session, use a JDK 25 with Shenandoah support, such as Liberica JDK. This command uses a separate settings directory for development.

```sh
java -XX:+UseShenandoahGC -XX:ShenandoahGCHeuristics=compact \
  -XX:+UseStringDeduplication -XX:MaxRAMPercentage=50.0 \
  --enable-native-access=ALL-UNNAMED --add-modules=jdk.incubator.vector \
  --add-opens=java.base/java.lang=ALL-UNNAMED \
  --add-opens=java.desktop/sun.awt.X11=ALL-UNNAMED \
  -jar target/MediathekView.jar "$HOME/.mediathekview-dev"
```

Complete the first-run dialog when using a new settings directory. Omit the final path to use your usual MediathekView settings.

#### Launch the packaged app on Windows

From the repository root in PowerShell, use a JDK 25 with Shenandoah support, such as Liberica JDK. This command uses a separate settings directory for development.

```powershell
java.exe -XX:+UseShenandoahGC -XX:ShenandoahGCHeuristics=compact `
  -XX:+UseStringDeduplication -XX:MaxRAMPercentage=50.0 `
  --enable-native-access=ALL-UNNAMED --add-modules=jdk.incubator.vector `
  --add-opens=java.base/java.lang=ALL-UNNAMED `
  -jar target/MediathekView.jar "$HOME\.mediathekview-dev"
```

Omit the final path to use your usual MediathekView settings.

### Improving The Documentation
The [user manual source](https://github.com/mediathekview/MediathekViewDE/blob/master/content/anleitung.md) lives in the [MediathekViewDE website repository](https://github.com/mediathekview/MediathekViewDE). Update the manual when you add a user-facing feature or change documented behavior.

## Code style and workflow

The [build workflow](.github/workflows/build.yml) runs Maven verification and [SonarCloud analysis](https://sonarcloud.io/dashboard?id=mediathekview_MediathekView).

For Java formatting, follow the [Google Java Style Guide](https://google.github.io/styleguide/javaguide.html). You can format handwritten Java with [google-java-format](https://github.com/google/google-java-format). For Kotlin, follow the conventions in the surrounding code.

For Swing forms managed by JFormDesigner, make layout changes in the associated `.jfd` file and put behavior changes in handwritten setup code. Leave generated Java regions to JFormDesigner.

<!-- Maintainers: Confirm whether the project should name a specific Kotlin style guide or formatter. -->

### Branch names and pull requests

The project uses [Git Flow](https://nvie.com/posts/a-successful-git-branching-model/) branch names such as `hotfix/ticketNumber_branch_name` and `feature/ticketNumber_branch_name`. If you're unsure which base branch to select, ask a maintainer before opening the pull request.

<!-- Maintainers: Confirm the default pull request base branch and any exceptions for release branches or hotfixes. -->

In the pull request, summarize the change, link the relevant issue if there is one, and describe what you tested. Include screenshots when the change affects the interface.

### Commit Messages

See [How to Write a Git Commit Message](https://chris.beams.io/git-commit) by Chris Beams.

## Join The Project Team
If you're an active contributor and want to join the core MediathekView Team just [contact one of us](https://mediathekview.de/ueberuns/).

<!-- omit in toc -->
## Attribution
This guide is based on the **contributing-gen**. [Make your own](https://github.com/bttger/contributing-gen)!
