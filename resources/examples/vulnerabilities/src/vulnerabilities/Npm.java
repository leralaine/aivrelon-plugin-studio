package vulnerabilities;

import java.io.IOException;
import java.nio.file.*;
import java.util.*;
import java.util.regex.*;

public final class Npm extends Ecosystem {
    Npm(Path folder) { super(folder); }

    public String title() { return "npm"; }
    public String osv() { return "npm"; }

    private static String npm() { return WINDOWS ? "npm.cmd" : "npm"; }

    public List<Path> files() {
        return List.of(folder.resolve("package.json"), folder.resolve("package-lock.json"));
    }

    public List<Model.Dep> dependencies(Runner runner) throws IOException, InterruptedException {
        Path lock = folder.resolve("package-lock.json");
        if (!Files.isRegularFile(lock)) throw new IOException("There is no package-lock.json here. Run npm install first (yarn and pnpm locks are not read).");
        return tree(read(folder.resolve("package.json")), read(lock));
    }

    private static Set<String> direct(Map<String, Object> manifest) {
        Set<String> names = new LinkedHashSet<>();
        for (String section : List.of("dependencies", "devDependencies", "optionalDependencies")) names.addAll(Json.map(manifest.get(section)).keySet());
        return names;
    }

    /** The tree as package-lock.json (version 2 or 3) keeps it. */
    public static List<Model.Dep> tree(String manifest, String lock) {
        Set<String> direct = direct(Json.map(Json.parse(manifest)));
        Map<String, Object> packages = Json.map(Json.map(Json.parse(lock)).get("packages"));
        // Which direct library leads to each one.
        Map<String, String> through = new HashMap<>();
        Deque<String> open = new ArrayDeque<>();
        for (String name : direct) {
            through.put("node_modules/" + name, "");
            open.add("node_modules/" + name);
        }
        while (!open.isEmpty()) {
            String path = open.poll();
            Map<String, Object> one = Json.map(packages.get(path));
            String root = through.get(path).isEmpty() ? path.substring(path.lastIndexOf("node_modules/") + 13) : through.get(path);
            for (String section : List.of("dependencies", "optionalDependencies", "peerDependencies"))
                for (String name : Json.map(one.get(section)).keySet()) {
                    String at = path;
                    String target = null;
                    while (target == null) {
                        String candidate = at + (at.isEmpty() ? "" : "/") + "node_modules/" + name;
                        if (packages.containsKey(candidate)) target = candidate;
                        else if (at.isEmpty()) break;
                        else at = at.contains("/node_modules/") ? at.substring(0, at.lastIndexOf("/node_modules/")) : "";
                    }
                    if (target != null && !through.containsKey(target)) {
                        through.put(target, root);
                        open.add(target);
                    }
                }
        }
        List<Model.Dep> found = new ArrayList<>();
        packages.forEach((path, value) -> {
            int at = path.lastIndexOf("node_modules/");
            String version = Json.text(Json.map(value).get("version"));
            if (at < 0 || version.isEmpty() || Boolean.TRUE.equals(Json.map(value).get("link"))) return;
            String name = Json.text(Json.map(value).get("name"));
            if (name.isEmpty()) name = path.substring(at + 13);
            found.add(new Model.Dep("npm", name, version, through.getOrDefault(path, name)));
        });
        return unique(found);
    }

    /** New versions in package.json; `^` and `~` stay as they were written. Others' libraries go to "overrides". */
    public static String changed(String manifest, List<Model.Change> changes, Set<String> done) {
        String result = manifest;
        for (Model.Change change : changes) {
            if (!change.direct()) continue;
            Matcher matcher = Pattern.compile("\"" + Pattern.quote(change.name()) + "\"\\s*:\\s*\"(\\^|~|>=)?\\s*v?\\d[^\"\\s|<>]*\"").matcher(result);
            if (matcher.find()) {
                String prefix = matcher.group(1) == null ? "" : matcher.group(1);
                int from = matcher.start() + matcher.group().lastIndexOf('"', matcher.group().length() - 2) + 1;
                result = result.substring(0, from) + prefix + change.to() + result.substring(matcher.end() - 1);
                done.add(change.name());
            }
        }
        List<Model.Change> force = changes.stream().filter(change -> !change.direct()).toList();
        if (force.isEmpty()) return result;
        StringBuilder added = new StringBuilder();
        for (Model.Change change : force) {
            added.append(added.isEmpty() ? "" : ",").append("\n    ").append(Json.quote(change.name())).append(": ").append(Json.quote(change.to()));
            done.add(change.name());
        }
        Matcher overrides = Pattern.compile("\"overrides\"\\s*:\\s*\\{").matcher(result);
        if (overrides.find()) {
            boolean empty = result.substring(overrides.end()).stripLeading().startsWith("}");
            return result.substring(0, overrides.end()) + added + (empty ? "\n  " : ",") + result.substring(overrides.end());
        }
        int end = result.lastIndexOf('}');
        String before = result.substring(0, end).stripTrailing();
        return before + (before.endsWith("{") ? "" : ",") + "\n  \"overrides\": {" + added + "\n  }\n" + result.substring(end);
    }

    public List<String> apply(List<Model.Change> changes, Runner runner) throws IOException, InterruptedException {
        Path manifest = folder.resolve("package.json");
        Set<String> done = new HashSet<>();
        String before = read(manifest);
        Files.writeString(manifest, changed(before, changes, done));
        return changes.stream().filter(change -> !done.contains(change.name())).map(change -> change.name() + ": its version is not a number in package.json").toList();
    }

    public List<List<String>> build() throws IOException {
        List<List<String>> commands = new ArrayList<>();
        commands.add(List.of(npm(), "install", "--no-audit", "--no-fund"));
        if (Json.map(Json.map(Json.parse(read(folder.resolve("package.json")))).get("scripts")).containsKey("build"))
            commands.add(List.of(npm(), "run", "build"));
        return commands;
    }
}
