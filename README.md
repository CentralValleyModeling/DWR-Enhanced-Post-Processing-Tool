# DWR Enhanced Post Processing Tool (EPPT)

The DWR Enhanced Post Processor Tool (EPPT) is a Windows desktop user interface application that will allow experienced CalSim/ CalLite users to review, compare and report study results. The major features of the application include:
1.	Quick Results, model run comparison using pre-defined metrics and selection options for time, parameter, and location. 
2.	DTS Report, similar to Quick Results but introduces derived time series (DTS) that allows for comparison between model variables.
3.	Schematic View (*will be developed in a subsequent version), comparison and drill-down of model runs presented using a schematic view of the system.
4.	QA/QC Report, model run comparison presented as a PDF report that includes summary information and detailed graphs and tables.

# Module Dependency Graph

![Dependency Graph](https://github.com/CalSimCalLite/DWR-Enhanced-Post-Processing-Tool/blob/master/DependencyGraph.png)

## Required Maven Configuration
EPPT requires a GitHub personal access token (PAT) with the read:packages scope in your Maven settings.xml. 
This can typically be found at %USERPROFILE%\.m2\settings.xml on Windows or ~/.m2/settings.xml on macOS/Linux.

Example settings.xml entries:
```xml
<settings>
  <servers>
    <server>
      <id>github</id>
      <username>YOUR_GITHUB_USERNAME</username>
      <password>[github_pat]</password>
    </server>
  </servers>
</settings>
```
## Building, Testing, and Running

Prerequisites: JDK 21 (`JAVA_HOME` set) and the Maven `settings.xml` described above. Use the bundled Maven wrapper.
There is no root `pom.xml`, so all commands point at `eppt-parent/pom.xml` (the reactor for every module). Run them from
the repository root.

### Build

```./eppt-parent/mvnw.cmd -f eppt-parent/pom.xml -DskipTests install```

`install` is required (rather than `package`) so the `application` module can resolve the other modules from your
local Maven repository when running.

### Test

```./eppt-parent/mvnw.cmd -f eppt-parent/pom.xml test```

CI runs the full suite, including test groups excluded by default:

```./eppt-parent/mvnw.cmd -f eppt-parent/pom.xml -DexcludedTestGroups=none clean verify```

### Run
EPPT is a NetBeans Platform application, started with the `nbm-maven-plugin`. After the build above:

```./eppt-parent/mvnw.cmd -f application/pom.xml nbm:run-platform```

The `install` build above already assembles the module clusters (the `application` module's `nbm-application`
packaging runs `nbm:cluster-app` during `package`), so `nbm:run-platform` only needs to launch the result.
The JVM is configured in `application/pom.xml` to accept a debugger on port **5164**
(`-agentlib:jdwp=...suspend=n,address=5164`). It starts without waiting; attach a debugger at any time (see below).

### Running from VS Code
The repository provides `.vscode/tasks.json` and `.vscode/launch.json`:

- **Tasks** (`Terminal > Run Task`): `eppt: build (skip tests)`, `eppt: test`, `eppt: run (nbm:run-platform)`
  (builds first, then runs). These only run the Maven wrapper, so no extensions are required.
- **Run and Debug** (`F5`, requires the *Extension Pack for Java*, which includes Debugger for Java): choose **EPPT: Run (nbm:run-platform) + attach** to build, start the application, and
  attach the debugger automatically once the JVM is listening on 5164. Choose **EPPT: Attach to running instance** if
  you already started the application from a terminal.

With the Java extension installed, breakpoints work in any module's sources because it resolves them from the Maven
projects (it also provides code navigation and IntelliSense while editing). If VS Code
does not import the modules, open the folder and run `Java: Import Java Projects into Workspace`
(pointing at `eppt-parent/pom.xml`).

## Updating to a new Bundled Java Version
EPPT bundles an included OpenJDK release. Due to the use of JavaFX and Swing components, a JDK release must
be used, as the JRE does not include the necessary components for JavaFX + Swing interoperability.

The JDK that EPPT uses is stored on GitHub Packages to make it available as a Maven Dependency:
https://github.com/CentralValleyModeling/DWR-Enhanced-Post-Processing-Tool/packages/3226725

This is a direct re-upload of the Adoptium OpenJDK release with no modifications. To upload a new release, download the
appropriate Adoptium JDK release in zip format from https://adoptium.net/temurin/releases?version=21&os=windows&arch=x64 
and use the Maven deploy:deploy-file command to upload:
```cmd
mvn deploy:deploy-file -DrepositoryId=github -Durl=https://maven.pkg.github.com/CentralValleyModeling/DWR-Enhanced-Post-Processing-Tool/ -Dfile=OpenJDK21U-jdk_x64_windows_hotspot_[VERSIONHERE].zip -DgroupId=net.adoptium -DartifactId=jdk -Dversion=[VERSIONHERE]_win-x86_64 -Dpackaging=zip
```
Replace the file name and version as appropriate to match your updated JDK release. The updated JDK can be referenced in
the application/pom.xml.

## GitHub Actions Workflow Triggers

- **Java CI** (`.github/workflows/build_java.yml`) runs a Maven `verify` when a pull request is opened, reopened, or
  updated with new commits. It also runs on pushes to `main` and on all new tags that are pushed.
- **Installer Publish** (`.github/workflows/build_installer.yml`) runs when a GitHub release is published.
  It builds the installer, uploads the ZIP as a workflow artifact, and attaches it to the release. Important: A tag push
  alone does not trigger this workflow.