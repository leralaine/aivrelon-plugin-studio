package vulnerabilities;

import java.io.IOException;
import java.nio.file.*;
import java.util.*;
import java.util.regex.*;

public final class Python extends Ecosystem {
    private final List<Path> environments = new ArrayList<>();

    Python(Path folder) { super(folder); }

    @Override
    public void cleanup() {
        for (Path environment : environments) {
            try (var all = Files.walk(environment)) {
                all.sorted(Comparator.reverseOrder()).forEach(p -> p.toFile().delete());
            } catch (IOException ignored) {
                // It is in the temporary folder, which the system empties.
            }
        }
        environments.clear();
    }

    public String title() { return "Python"; }
    public String osv() { return "PyPI"; }

    public List<Path> files() {
        return List.of(folder.resolve("requirements.txt"));
    }

    private static final Pattern PINNED = Pattern.compile("(?m)^[ \\t]*([A-Za-z0-9][A-Za-z0-9._\\-]*)(\\[[^\\]]*\\])?[ \\t]*(==|>=|~=)[ \\t]*([0-9][A-Za-z0-9.+!\\-]*)");

    /** Names of Python libraries differ only in signs and case. */
    static String plain(String name) {
        return name.toLowerCase(Locale.ROOT).replaceAll("[-_.]+", "-");
    }

    public static List<Model.Dep> written(String requirements) {
        List<Model.Dep> found = new ArrayList<>();
        Matcher matcher = PINNED.matcher(requirements);
        while (matcher.find()) found.add(new Model.Dep("PyPI", plain(matcher.group(1)), matcher.group(4), ""));
        return found;
    }

    private String python() {
        for (String inside : List.of(".venv/bin/python", "venv/bin/python", ".venv/Scripts/python.exe", "venv/Scripts/python.exe"))
            if (Files.isRegularFile(folder.resolve(inside))) return folder.resolve(inside).toAbsolutePath().toString();
        return null;
    }

    /** What the environment of the project has is the whole tree; without one only the written lines are known. */
    public List<Model.Dep> dependencies(Runner runner) throws IOException, InterruptedException {
        List<Model.Dep> written = written(read(folder.resolve("requirements.txt")));
        String python = python();
        if (python == null) return written;
        Result result = runner.run(folder, List.of(python, "-m", "pip", "list", "--format=json", "--disable-pip-version-check"));
        int from = result.output().indexOf('[');
        if (!result.ok() || from < 0) return written;
        Set<String> direct = new HashSet<>();
        written.forEach(dep -> direct.add(dep.name()));
        List<Model.Dep> found = new ArrayList<>();
        for (Object each : Json.list(Json.parse(result.output().substring(from, result.output().lastIndexOf(']') + 1)))) {
            String name = plain(Json.text(Json.map(each).get("name")));
            if (name.equals("pip") || name.equals("setuptools") || name.equals("wheel")) continue;
            found.add(new Model.Dep("PyPI", name, Json.text(Json.map(each).get("version")), direct.contains(name) ? "" : "another library"));
        }
        return found;
    }

    public static String changed(String requirements, List<Model.Change> changes, Set<String> done) {
        Map<String, String> versions = new HashMap<>();
        changes.forEach(change -> versions.put(plain(change.name()), change.to()));
        String result = replaced(requirements, PINNED.matcher(requirements), 4, found -> {
            String to = versions.get(plain(found.group(1)));
            if (to != null) done.add(plain(found.group(1)));
            return to;
        });
        StringBuilder added = new StringBuilder(result);
        for (Model.Change change : changes)
            if (!change.direct() && !done.contains(plain(change.name()))) {
                if (!added.isEmpty() && added.charAt(added.length() - 1) != '\n') added.append('\n');
                added.append(change.name()).append("==").append(change.to()).append('\n');
                done.add(plain(change.name()));
            }
        return added.toString();
    }

    public List<String> apply(List<Model.Change> changes, Runner runner) throws IOException {
        Path file = folder.resolve("requirements.txt");
        Set<String> done = new HashSet<>();
        Files.writeString(file, changed(read(file), changes, done));
        return changes.stream().filter(change -> !done.contains(plain(change.name()))).map(change -> change.name() + ": no version in requirements.txt").toList();
    }

    /** Installs into an environment of its own, so that the one of the project is not touched. */
    public List<List<String>> build() throws IOException {
        Path own = Files.createTempDirectory("aivrelon-venv-");
        environments.add(own);
        String python = python() != null ? python() : WINDOWS ? "python" : "python3";
        String inside = own.resolve(WINDOWS ? "Scripts/python.exe" : "bin/python").toString();
        return List.of(
                List.of(python, "-m", "venv", own.toString()),
                List.of(inside, "-m", "pip", "install", "--disable-pip-version-check", "-r", "requirements.txt"),
                List.of(inside, "-m", "pip", "check"),
                List.of(inside, "-c", "import compileall,re,sys; sys.exit(0 if compileall.compile_dir('.', quiet=1, rx=re.compile(r'[/\\\\]([.]?venv|node_modules)[/\\\\]')) else 1)"));
    }
}
