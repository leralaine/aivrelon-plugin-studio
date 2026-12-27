package vulnerabilities;

import java.io.IOException;
import java.nio.file.*;
import java.util.*;
import java.util.regex.*;

public final class Gradle extends Ecosystem {
    Gradle(Path folder) { super(folder); }

    public String title() { return "Gradle"; }
    public String osv() { return "Maven"; }

    private String gradle() { return tool(folder, "gradlew", WINDOWS ? "gradle.bat" : "gradle"); }

    /** ":app" for every project that settings include, and "" for the root. */
    private List<String> projects() throws IOException {
        List<String> found = new ArrayList<>(List.of(""));
        String settings = read(folder.resolve("settings.gradle")) + "\n" + read(folder.resolve("settings.gradle.kts"));
        Matcher include = Pattern.compile("(?m)^\\s*include\\b([^\\n]*)").matcher(settings);
        while (include.find()) {
            Matcher name = Pattern.compile("[\"']:?([\\w:.\\-]+)[\"']").matcher(include.group(1));
            while (name.find()) found.add(":" + name.group(1));
        }
        return found;
    }

    public List<Path> files() {
        List<Path> found = new ArrayList<>();
        try {
            for (String project : projects()) {
                Path at = folder.resolve(project.replaceFirst("^:", "").replace(':', '/'));
                for (String name : List.of("build.gradle", "build.gradle.kts")) if (Files.isRegularFile(at.resolve(name))) found.add(at.resolve(name));
            }
        } catch (IOException error) {
            throw new java.io.UncheckedIOException(error);
        }
        Path catalog = folder.resolve("gradle/libs.versions.toml");
        if (Files.isRegularFile(catalog)) found.add(catalog);
        if (found.stream().noneMatch(p -> p.startsWith(folder) && p.getFileName().toString().startsWith("build.gradle") && p.getParent().equals(folder)))
            found.add(folder.resolve("build.gradle"));
        return found;
    }

    public List<Model.Dep> dependencies(Runner runner) throws IOException, InterruptedException {
        List<Model.Dep> found = new ArrayList<>();
        for (String project : projects())
            for (String configuration : List.of("runtimeClasspath", "testRuntimeClasspath")) {
                Result result = runner.run(folder, List.of(gradle(), "-q", project + ":dependencies", "--configuration", configuration));
                if (result.ok()) found.addAll(tree(result.output()));
                // A root without the Java plugin has no classpath; the other projects do.
                else if (!project.isEmpty()) throw new IOException("Gradle cannot list " + project + ":\n" + tail(result.output(), 15));
                else if (projects().size() == 1) throw new IOException("Gradle cannot list the dependencies:\n" + tail(result.output(), 15));
            }
        return unique(found);
    }

    private static final Pattern LINE = Pattern.compile("^((?:[| ]    )*)[+\\\\]--- ([^\\s:]+):([^\\s:]+)(?::(\\{[^}]*\\}|[^\\s]+))?(?: -> (?:[^\\s:]+:[^\\s:]+:)?([^\\s]+))?");

    /** The output of `gradle dependencies`. */
    public static List<Model.Dep> tree(String output) {
        List<Model.Dep> found = new ArrayList<>();
        String direct = "";
        for (String line : output.lines().toList()) {
            // A project of the build brings libraries too.
            if (line.startsWith("+--- project ") || line.startsWith("\\--- project ")) direct = line.substring(5).replace(" (*)", "").trim();
            Matcher matcher = LINE.matcher(line);
            if (!matcher.find()) continue;
            String name = matcher.group(2) + ":" + matcher.group(3);
            boolean first = matcher.group(1).isEmpty();
            if (first) direct = name;
            String version = matcher.group(5) != null ? matcher.group(5) : matcher.group(4);
            if (version == null || matcher.group(2).equals("project") || !Character.isDigit(version.charAt(0))) continue;
            found.add(new Model.Dep("Maven", name, version, first ? "" : direct));
        }
        return unique(found);
    }

    /** New versions in a build script: "group:name:version" written as one text. */
    public static String changedScript(String script, Map<String, String> versions, Set<String> done) {
        Matcher matcher = Pattern.compile("([\"'])([\\w.\\-]+:[\\w.\\-]+):(\\d[\\w.\\-+]*)(?=(?::[\\w\\-]+)?(?:@\\w+)?\\1)").matcher(script);
        return replaced(script, matcher, 3, found -> {
            String to = versions.get(found.group(2));
            if (to != null) done.add(found.group(2));
            return to;
        });
    }

    /** New versions in a version catalog, written beside the library or under [versions]. */
    public static String changedCatalog(String toml, Map<String, String> versions, Set<String> done) {
        Map<String, String> references = new HashMap<>();
        Matcher library = Pattern.compile("(?m)^\\s*[\\w.\\-]+\\s*=\\s*\\{[^}\\n]*\\}").matcher(toml);
        List<int[]> places = new ArrayList<>();
        List<String> values = new ArrayList<>();
        while (library.find()) {
            String entry = library.group();
            Matcher module = Pattern.compile("module\\s*=\\s*\"([^\"]+)\"").matcher(entry);
            Matcher group = Pattern.compile("group\\s*=\\s*\"([^\"]+)\"\\s*,\\s*name\\s*=\\s*\"([^\"]+)\"").matcher(entry);
            String name = module.find() ? module.group(1) : group.find() ? group.group(1) + ":" + group.group(2) : null;
            String to = name == null ? null : versions.get(name);
            if (to == null) continue;
            Matcher reference = Pattern.compile("version\\.ref\\s*=\\s*\"([^\"]+)\"").matcher(entry);
            Matcher own = Pattern.compile("version\\s*=\\s*\"([^\"]+)\"").matcher(entry);
            if (reference.find()) {
                references.put(reference.group(1), to);
                done.add(name);
            } else if (own.find()) {
                places.add(new int[] {library.start() + own.start(1), library.start() + own.end(1)});
                values.add(to);
                done.add(name);
            }
        }
        StringBuilder out = new StringBuilder(toml);
        for (int i = places.size() - 1; i >= 0; i--) out.replace(places.get(i)[0], places.get(i)[1], values.get(i));
        String result = out.toString();
        for (Map.Entry<String, String> reference : references.entrySet()) {
            Matcher value = Pattern.compile("(?m)^\\s*" + Pattern.quote(reference.getKey()) + "\\s*=\\s*\"([^\"]+)\"").matcher(result);
            result = replaced(result, value, 1, found -> reference.getValue());
        }
        return result;
    }

    public List<String> apply(List<Model.Change> changes, Runner runner) throws IOException {
        Map<String, String> versions = new LinkedHashMap<>();
        changes.forEach(change -> versions.put(change.name(), change.to()));
        Set<String> done = new HashSet<>();
        for (Path file : files()) {
            if (!Files.isRegularFile(file)) continue;
            String before = read(file);
            String after = file.toString().endsWith(".toml") ? changedCatalog(before, versions, done) : changedScript(before, versions, done);
            if (!after.equals(before)) Files.writeString(file, after);
        }
        List<Model.Change> force = changes.stream().filter(change -> !done.contains(change.name()) && !change.direct()).toList();
        if (!force.isEmpty()) {
            boolean kotlin = Files.isRegularFile(folder.resolve("build.gradle.kts"));
            Path file = folder.resolve(kotlin ? "build.gradle.kts" : "build.gradle");
            StringBuilder added = new StringBuilder("\n// Versions without known vulnerabilities for libraries that others bring.\nallprojects {\n    configurations.configureEach {\n        resolutionStrategy {\n");
            for (Model.Change change : force) added.append("            force(\"").append(change.name()).append(':').append(change.to()).append("\")\n");
            Files.writeString(file, read(file) + added.append("        }\n    }\n}\n"));
        }
        return changes.stream().filter(change -> change.direct() && !done.contains(change.name()))
                .map(change -> change.name() + ": its version is not written in the build files").toList();
    }

    public List<List<String>> build() {
        return List.of(List.of(gradle(), "--console=plain", "testClasses"));
    }
}
