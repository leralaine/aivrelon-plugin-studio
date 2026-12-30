package vulnerabilities;

import java.io.IOException;
import java.nio.file.*;
import java.util.*;
import java.util.regex.*;

/** One build system in one folder: how its libraries are listed, changed and built. */
public abstract class Ecosystem {
    /** Runs a program and gives back all it wrote; `ok` says whether it ended well. */
    public interface Runner {
        Result run(Path folder, List<String> command) throws IOException, InterruptedException;
    }
    public record Result(boolean ok, String output) { }

    static final boolean WINDOWS = System.getProperty("os.name").startsWith("Windows");

    public final Path folder;

    Ecosystem(Path folder) { this.folder = folder; }

    /** For example "Maven". */
    public abstract String title();
    /** The name OSV uses. */
    public abstract String osv();
    /** The files that an update may change. Those that do not exist are remembered as absent. */
    public abstract List<Path> files();
    /** The whole tree, with what brought each library. */
    public abstract List<Model.Dep> dependencies(Runner runner) throws IOException, InterruptedException;
    /** Writes the new versions. Returns those it could not write, with the reason. */
    public abstract List<String> apply(List<Model.Change> changes, Runner runner) throws IOException, InterruptedException;
    /** The commands that show whether the project still builds. */
    public abstract List<List<String>> build() throws IOException;

    /** Removes what building left outside the project. */
    public void cleanup() { }

    static String read(Path file) throws IOException {
        return Files.isRegularFile(file) ? Files.readString(file) : "";
    }

    static Result must(Runner runner, Path folder, List<String> command) throws IOException, InterruptedException {
        Result result = runner.run(folder, command);
        if (!result.ok()) throw new IOException(String.join(" ", command) + " failed:\n" + tail(result.output(), 15));
        return result;
    }

    static String tail(String text, int lines) {
        List<String> all = text.lines().toList();
        return String.join("\n", all.subList(Math.max(0, all.size() - lines), all.size()));
    }

    /** The wrapper of the project is preferred to the program of the computer. */
    static String tool(Path folder, String wrapper, String program) {
        for (Path at = folder; at != null; at = at.getParent()) {
            Path found = at.resolve(WINDOWS ? wrapper + (wrapper.equals("mvnw") ? ".cmd" : ".bat") : wrapper);
            if (Files.isRegularFile(found)) return found.toAbsolutePath().toString();
        }
        return program;
    }

    /** Folders of the project that have a build file, at most three deep. */
    public static List<Ecosystem> find(Path root) throws IOException {
        List<Ecosystem> found = new ArrayList<>();
        visit(root, 0, found, false, false);
        return found;
    }

    private static void visit(Path folder, int depth, List<Ecosystem> found, boolean insideMaven, boolean insideGradle) throws IOException {
        boolean maven = Files.isRegularFile(folder.resolve("pom.xml"));
        boolean gradle = Files.isRegularFile(folder.resolve("build.gradle")) || Files.isRegularFile(folder.resolve("build.gradle.kts"))
                || Files.isRegularFile(folder.resolve("settings.gradle")) || Files.isRegularFile(folder.resolve("settings.gradle.kts"));
        if (maven && !insideMaven) found.add(new Maven(folder));
        if (gradle && !insideGradle) found.add(new Gradle(folder));
        if (Files.isRegularFile(folder.resolve("package.json"))) found.add(new Npm(folder));
        if (Files.isRegularFile(folder.resolve("requirements.txt")) || Files.isRegularFile(folder.resolve("pyproject.toml"))) found.add(new Python(folder));
        if (Files.isRegularFile(folder.resolve("go.mod"))) found.add(new Go(folder));
        if (Files.isRegularFile(folder.resolve("Cargo.lock"))) found.add(new Cargo(folder));
        try (DirectoryStream<Path> projects = Files.newDirectoryStream(folder, Dotnet::isProject)) {
            if (projects.iterator().hasNext()) found.add(new Dotnet(folder));
        }
        if (depth == 3) return;
        try (DirectoryStream<Path> inside = Files.newDirectoryStream(folder, p -> Files.isDirectory(p, LinkOption.NOFOLLOW_LINKS))) {
            for (Path child : inside) {
                String name = child.getFileName().toString();
                if (!name.startsWith(".") && !Set.of("node_modules", "target", "build", "out", "dist", "vendor", "venv", "__pycache__", "bin", "obj").contains(name))
                    visit(child, depth + 1, found, insideMaven || maven, insideGradle || gradle);
            }
        }
    }

    /** Keeps one of each library and version, the direct one first. */
    static List<Model.Dep> unique(List<Model.Dep> all) {
        Map<String, Model.Dep> kept = new LinkedHashMap<>();
        for (Model.Dep dep : all) {
            String key = dep.name() + "@" + dep.version();
            if (!kept.containsKey(key) || dep.direct()) kept.put(key, dep);
        }
        return new ArrayList<>(kept.values());
    }

    /** Replaces one group of every match that the test accepts, from the end, so that places stay. */
    static String replaced(String text, Matcher matcher, int group, java.util.function.Function<Matcher, String> instead) {
        StringBuilder out = new StringBuilder();
        int last = 0;
        while (matcher.find()) {
            String next = instead.apply(matcher);
            if (next == null) continue;
            out.append(text, last, matcher.start(group)).append(next);
            last = matcher.end(group);
        }
        return out.append(text.substring(last)).toString();
    }
}
