package vulnerabilities;

import java.io.IOException;
import java.nio.file.*;
import java.util.*;
import java.util.function.Consumer;
import java.util.regex.Pattern;

/** The work of the two buttons, without a window. */
public final class Engine {
    public record Module(Ecosystem ecosystem, List<Model.Dep> dependencies, List<Model.Finding> findings, String failure) { }

    /** What an update did. `broke` lists the changes without which the project builds. */
    public record Outcome(Ecosystem ecosystem, List<Model.Change> changes, List<String> skipped, boolean built, String errors, boolean brokenBefore, List<String> broke) { }

    private final Sources sources;
    private final Ecosystem.Runner runner;
    private final Consumer<String> progress;

    public Engine(Sources sources, Ecosystem.Runner runner, Consumer<String> progress) {
        this.sources = sources;
        this.runner = runner;
        this.progress = progress;
    }

    public List<Module> check(Path root) throws IOException, InterruptedException {
        List<Module> modules = new ArrayList<>();
        for (Ecosystem ecosystem : Ecosystem.find(root)) {
            String where = label(root, ecosystem);
            try {
                progress.accept(where + ": reading the dependency tree…");
                List<Model.Dep> dependencies = ecosystem.dependencies(runner);
                progress.accept(where + ": looking up " + dependencies.size() + " libraries in osv.dev…");
                modules.add(new Module(ecosystem, dependencies, sources.vulnerabilities(dependencies), null));
            } catch (IOException | RuntimeException error) {
                modules.add(new Module(ecosystem, List.of(), List.of(), String.valueOf(error.getMessage())));
            }
        }
        return modules;
    }

    static String label(Path root, Ecosystem ecosystem) {
        String inside = root.relativize(ecosystem.folder).toString();
        return ecosystem.title() + (inside.isEmpty() ? "" : " in " + inside);
    }

    /** Every direct library goes to its newest version; a vulnerable one that others bring is forced to the repaired one. */
    public List<Model.Change> plan(Module module) throws IOException, InterruptedException {
        List<Model.Change> changes = new ArrayList<>();
        Map<String, String> newest = new HashMap<>();
        for (Model.Dep dep : module.dependencies()) {
            if (!dep.direct()) continue;
            progress.accept("Newest version of " + dep.name() + "…");
            String latest = sources.latest(dep.ecosystem(), dep.name(), dep.version());
            if (latest == null || Versions.compare(latest, dep.version()) <= 0) continue;
            newest.put(dep.name(), latest);
            changes.add(new Model.Change(dep.name(), dep.version(), latest, true));
        }
        Set<String> forced = new HashSet<>();
        for (Model.Finding finding : module.findings()) {
            Model.Dep dep = finding.dependency();
            if (!dep.direct() && finding.fixed() != null && forced.add(dep.name()))
                changes.add(new Model.Change(dep.name(), dep.version(), finding.fixed(), false));
        }
        return changes;
    }

    private static Map<Path, String> snapshot(Ecosystem ecosystem) throws IOException {
        Map<Path, String> files = new LinkedHashMap<>();
        for (Path file : ecosystem.files()) files.put(file, Files.isRegularFile(file) ? Files.readString(file) : null);
        return files;
    }

    public static void restore(Map<Path, String> files) throws IOException {
        for (Map.Entry<Path, String> file : files.entrySet()) {
            if (file.getValue() == null) Files.deleteIfExists(file.getKey());
            else Files.writeString(file.getKey(), file.getValue());
        }
    }

    private static final Pattern ERROR = Pattern.compile("(?i)\\berror\\b|\\[ERROR\\]|FAILED|FAILURE|Exception|npm ERR|^error(\\[|:)|cannot find|does not exist");

    /** The lines that say what is wrong, or the end of the output. */
    public static String errors(String output) {
        List<String> found = output.lines().filter(line -> ERROR.matcher(line).find()).limit(25).toList();
        return found.isEmpty() ? Ecosystem.tail(output, 25) : String.join("\n", found);
    }

    /** null when everything builds, else what went wrong. */
    private String build(Ecosystem ecosystem) throws IOException, InterruptedException {
        for (List<String> command : ecosystem.build()) {
            Ecosystem.Result result = runner.run(ecosystem.folder, command);
            if (!result.ok()) return errors(result.output());
        }
        return null;
    }

    /** Updates everything and builds. When the build fails, finds which changes it does not stand.
      * `undo` receives the files as they were.
      */
    public Outcome update(Module module, Map<Path, String> undo) throws IOException, InterruptedException {
        try {
            return updated(module, undo);
        } finally {
            module.ecosystem().cleanup();
        }
    }

    private Outcome updated(Module module, Map<Path, String> undo) throws IOException, InterruptedException {
        Ecosystem ecosystem = module.ecosystem();
        List<Model.Change> changes = plan(module);
        if (changes.isEmpty() && !(ecosystem instanceof Cargo)) return new Outcome(ecosystem, changes, List.of(), true, "", false, List.of());
        Map<Path, String> before = snapshot(ecosystem);
        before.forEach(undo::putIfAbsent);
        List<String> skipped;
        try {
            progress.accept("Writing " + changes.size() + " new versions…");
            skipped = ecosystem.apply(changes, runner);
        } catch (IOException | InterruptedException error) {
            restore(before);
            throw error;
        }
        progress.accept("Building after the update…");
        String errors = build(ecosystem);
        if (errors == null) return new Outcome(ecosystem, changes, skipped, true, "", false, List.of());
        Map<Path, String> updated = snapshot(ecosystem);
        List<String> broke = new ArrayList<>();
        try {
            progress.accept("The build failed. Checking whether it built before the update…");
            restore(before);
            if (build(ecosystem) != null) return new Outcome(ecosystem, changes, skipped, false, errors, true, broke);
            // One change after another, keeping those that build: what fails is what broke it.
            List<Model.Change> good = new ArrayList<>();
            for (int i = 0; i < changes.size() && i < 40; i++) {
                Model.Change change = changes.get(i);
                progress.accept("Looking for what broke the build: " + (i + 1) + " of " + changes.size() + " — " + change.name());
                restore(before);
                List<Model.Change> tried = new ArrayList<>(good);
                tried.add(change);
                ecosystem.apply(tried, runner);
                String failed = build(ecosystem);
                if (failed == null) good.add(change);
                else broke.add(change + "\n" + Ecosystem.tail(failed, 6));
            }
        } finally {
            // The person asked for everything to be updated, so that is what stays.
            restore(updated);
        }
        return new Outcome(ecosystem, changes, skipped, false, errors, false, broke);
    }
}
