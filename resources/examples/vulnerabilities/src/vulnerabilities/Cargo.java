package vulnerabilities;

import java.io.IOException;
import java.nio.file.*;
import java.util.*;
import java.util.regex.*;

public final class Cargo extends Ecosystem {
    Cargo(Path folder) { super(folder); }

    public String title() { return "Cargo"; }
    public String osv() { return "crates.io"; }

    public List<Path> files() {
        return List.of(folder.resolve("Cargo.toml"), folder.resolve("Cargo.lock"));
    }

    public List<Model.Dep> dependencies(Runner runner) throws IOException {
        return tree(read(folder.resolve("Cargo.toml")), read(folder.resolve("Cargo.lock")));
    }

    private static final Pattern DECLARED = Pattern.compile("(?m)^\\s*([\\w\\-]+)\\s*=\\s*(?:\\{[^}\\n]*?version\\s*=\\s*)?\"[\\^~=]?\\s*(\\d[^\",]*)\"");

    /** Cargo.lock keeps the whole tree; Cargo.toml tells which of it was asked for. */
    public static List<Model.Dep> tree(String manifest, String lock) {
        Set<String> direct = new HashSet<>();
        boolean inside = false;
        for (String line : manifest.lines().toList()) {
            if (line.startsWith("[")) inside = line.contains("dependencies");
            Matcher matcher = DECLARED.matcher(line);
            if (inside && matcher.find()) direct.add(matcher.group(1));
        }
        List<Model.Dep> found = new ArrayList<>();
        Matcher matcher = Pattern.compile("\\[\\[package\\]\\]\\s*name = \"([^\"]+)\"\\s*version = \"([^\"]+)\"\\s*source = \"registry").matcher(lock);
        while (matcher.find())
            found.add(new Model.Dep("crates.io", matcher.group(1), matcher.group(2), direct.contains(matcher.group(1)) ? "" : "another crate"));
        return found;
    }

    public static String changed(String manifest, List<Model.Change> changes, Set<String> done) {
        Map<String, String> versions = new HashMap<>();
        changes.stream().filter(Model.Change::direct).forEach(change -> versions.put(change.name(), change.to()));
        StringBuilder out = new StringBuilder();
        boolean inside = false;
        for (String line : manifest.split("(?<=\n)")) {
            if (line.startsWith("[")) inside = line.contains("dependencies");
            Matcher matcher = DECLARED.matcher(line);
            if (inside && matcher.find() && versions.containsKey(matcher.group(1))) {
                line = line.substring(0, matcher.start(2)) + versions.get(matcher.group(1)) + line.substring(matcher.end(2));
                done.add(matcher.group(1));
            }
            out.append(line);
        }
        return out.toString();
    }

    public List<String> apply(List<Model.Change> changes, Runner runner) throws IOException, InterruptedException {
        Path manifest = folder.resolve("Cargo.toml");
        Set<String> done = new HashSet<>();
        Files.writeString(manifest, changed(read(manifest), changes, done));
        // Everything else moves to the newest version that the manifest allows.
        must(runner, folder, List.of("cargo", "update"));
        return changes.stream().filter(change -> change.direct() && !done.contains(change.name())).map(change -> change.name() + ": no version in Cargo.toml").toList();
    }

    public List<List<String>> build() {
        return List.of(List.of("cargo", "build", "--all-targets"));
    }
}
