package vulnerabilities;

import java.io.IOException;
import java.nio.file.*;
import java.util.*;
import java.util.regex.*;

/** A package.json with the lock file of npm, yarn (classic and berry) or pnpm. */
public final class Npm extends Ecosystem {
    Npm(Path folder) { super(folder); }

    public String title() { return manager().equals("npm") ? "npm" : "npm (" + manager() + ")"; }
    public String osv() { return "npm"; }

    /** The program whose lock file is here: npm when there is none yet. */
    String manager() {
        if (Files.isRegularFile(folder.resolve("package-lock.json"))) return "npm";
        if (Files.isRegularFile(folder.resolve("yarn.lock"))) return "yarn";
        if (Files.isRegularFile(folder.resolve("pnpm-lock.yaml"))) return "pnpm";
        return "npm";
    }

    private String program() { return WINDOWS ? manager() + ".cmd" : manager(); }

    private Path lock() {
        return folder.resolve(switch (manager()) {
            case "yarn" -> "yarn.lock";
            case "pnpm" -> "pnpm-lock.yaml";
            default -> "package-lock.json";
        });
    }

    public List<Path> files() {
        return List.of(folder.resolve("package.json"), lock());
    }

    public List<Model.Dep> dependencies(Runner runner) throws IOException, InterruptedException {
        if (!Files.isRegularFile(lock())) throw new IOException("There is no lock file here. Run npm install (or yarn, or pnpm install) first.");
        String manifest = read(folder.resolve("package.json"));
        return switch (manager()) {
            case "yarn" -> yarnTree(manifest, read(lock()));
            case "pnpm" -> pnpmTree(manifest, read(lock()));
            default -> tree(manifest, read(lock()));
        };
    }

    private static final List<String> SECTIONS = List.of("dependencies", "devDependencies", "optionalDependencies");

    private static Set<String> direct(Map<String, Object> manifest) {
        Set<String> names = new LinkedHashSet<>();
        for (String section : SECTIONS) names.addAll(Json.map(manifest.get(section)).keySet());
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

    /** One library of a lock file of yarn or pnpm, and the keys of the libraries it needs. */
    private record Locked(String name, String version, List<String> needs) { }

    /** Who brought each library: a walk from the direct ones, as for package-lock.json. */
    private static List<Model.Dep> walk(Map<String, Locked> all, Map<String, String> direct) {
        Map<String, String> through = new HashMap<>();
        Deque<String> open = new ArrayDeque<>();
        direct.forEach((key, name) -> {
            if (all.containsKey(key) && !through.containsKey(key)) {
                through.put(key, "");
                open.add(key);
            }
        });
        while (!open.isEmpty()) {
            String key = open.poll();
            String root = through.get(key).isEmpty() ? all.get(key).name() : through.get(key);
            for (String need : all.get(key).needs())
                if (all.containsKey(need) && !through.containsKey(need)) {
                    through.put(need, root);
                    open.add(need);
                }
        }
        List<Model.Dep> found = new ArrayList<>();
        all.forEach((key, one) -> found.add(new Model.Dep("npm", one.name(), one.version(), through.getOrDefault(key, "another library"))));
        return unique(found);
    }

    private static String unquoted(String text) {
        String trimmed = text.strip();
        return trimmed.length() >= 2 && (trimmed.startsWith("\"") && trimmed.endsWith("\"") || trimmed.startsWith("'") && trimmed.endsWith("'"))
                ? trimmed.substring(1, trimmed.length() - 1) : trimmed;
    }

    /** "@scope/name@^1.0" → "@scope/name". */
    private static String nameOf(String spec) {
        int at = spec.lastIndexOf('@');
        return at > 0 ? spec.substring(0, at) : spec;
    }

    private static int indent(String line) {
        int i = 0;
        while (i < line.length() && line.charAt(i) == ' ') i++;
        return i;
    }

    /**
     * yarn.lock of yarn 1 ({@code "a@^1.0", a@~1.2:} with {@code version "1.2.3"}) and of yarn 2 and later
     * ({@code "a@npm:^1.0":} with {@code version: 1.2.3}). A library of this workspace is not counted.
     */
    public static List<Model.Dep> yarnTree(String manifest, String lock) {
        Map<String, Locked> all = new LinkedHashMap<>();
        Map<String, String> bySpec = new HashMap<>();
        List<String> specs = List.of();
        String version = null;
        List<String> needs = new ArrayList<>();
        boolean inNeeds = false;
        List<String> lines = new ArrayList<>(lock.lines().toList());
        lines.add("end:");
        for (String line : lines) {
            if (line.isBlank() || line.stripLeading().startsWith("#")) continue;
            int depth = indent(line);
            if (depth == 0) {
                if (!specs.isEmpty() && version != null && !version.endsWith("-use.local")) {
                    String key = nameOf(specs.get(0)) + "@" + version;
                    all.putIfAbsent(key, new Locked(nameOf(specs.get(0)), version, new ArrayList<>(needs)));
                    for (String spec : specs) bySpec.put(spec, key);
                }
                String header = line.strip();
                header = header.endsWith(":") ? header.substring(0, header.length() - 1) : header;
                specs = header.equals("__metadata") || header.equals("end") ? List.of()
                        : Arrays.stream(header.replace("\"", "").split(",")).map(String::strip).filter(s -> !s.isEmpty()).toList();
                version = null;
                needs = new ArrayList<>();
                inNeeds = false;
            } else if (depth == 2) {
                String text = line.strip();
                inNeeds = text.equals("dependencies:") || text.equals("optionalDependencies:");
                if (text.startsWith("version ") || text.startsWith("version:")) version = unquoted(text.substring(text.startsWith("version:") ? 8 : 7));
            } else if (inNeeds && depth >= 4) {
                String text = line.strip();
                // "name" "range" in yarn 1, "name": "npm:range" in yarn 2.
                Matcher pair = Pattern.compile("^(\"[^\"]+\"|[^\\s:\"]+):?\\s+(.+)$").matcher(text);
                if (pair.find()) needs.add(unquoted(pair.group(1)) + "@" + unquoted(pair.group(2)));
            }
        }
        // The keys of the needs are specs; they become the keys of the libraries.
        Map<String, Locked> resolved = new LinkedHashMap<>();
        all.forEach((key, one) -> resolved.put(key, new Locked(one.name(), one.version(),
                one.needs().stream().map(spec -> bySpec.getOrDefault(spec, bySpec.getOrDefault(nameOf(spec) + "@npm:" + spec.substring(nameOf(spec).length() + 1), spec))).toList())));
        Map<String, String> direct = new LinkedHashMap<>();
        Map<String, Object> written = Json.map(Json.parse(manifest));
        for (String section : SECTIONS)
            Json.map(written.get(section)).forEach((name, range) -> {
                String spec = name + "@" + Json.text(range);
                String key = bySpec.getOrDefault(spec, bySpec.get(name + "@npm:" + Json.text(range)));
                if (key != null) direct.put(key, name);
            });
        return walk(resolved, direct);
    }

    /** "/@scope/a@1.0.0(peer@2)" and "/@scope/a/1.0.0" (older locks) → the name and the version. */
    private static String[] pnpmKey(String raw) {
        String key = unquoted(raw.strip());
        if (key.endsWith(":")) key = key.substring(0, key.length() - 1);
        key = unquoted(key);
        if (key.startsWith("/")) key = key.substring(1);
        int peers = key.indexOf('(');
        if (peers > 0) key = key.substring(0, peers);
        int at = key.lastIndexOf('@');
        if (at > 0) return new String[] {key.substring(0, at), key.substring(at + 1)};
        int slash = key.lastIndexOf('/');
        return slash > 0 ? new String[] {key.substring(0, slash), key.substring(slash + 1)} : new String[] {key, ""};
    }

    private static String version(String text) {
        String value = unquoted(text);
        int peers = value.indexOf('(');
        return peers > 0 ? value.substring(0, peers) : value;
    }

    /**
     * pnpm-lock.yaml of pnpm 6 to 9: the direct libraries under importers "." (or at the top in older files), every
     * library under packages and, from pnpm 9, what each needs under snapshots.
     */
    public static List<Model.Dep> pnpmTree(String manifest, String lock) {
        Map<String, Locked> all = new LinkedHashMap<>();
        Map<String, List<String>> needs = new HashMap<>();
        Map<String, String> direct = new LinkedHashMap<>();
        String top = "";
        String importer = null;
        String section = "";
        String current = null;
        String directName = null;
        boolean inNeeds = false;
        for (String line : lock.lines().toList()) {
            if (line.isBlank() || line.stripLeading().startsWith("#")) continue;
            int depth = indent(line);
            String text = line.strip();
            if (depth == 0) {
                top = text.endsWith(":") ? text.substring(0, text.length() - 1) : text.split(":")[0];
                importer = null;
                section = SECTIONS.contains(top) ? top : "";
                current = null;
                continue;
            }
            // The direct libraries: importers: . : dependencies: name: version: 1.0 (or name: 1.0 in older files).
            boolean importers = top.equals("importers");
            if (importers && depth == 2) {
                importer = unquoted(text.substring(0, text.length() - 1));
                continue;
            }
            int sectionDepth = importers ? 4 : 0;
            if (importers && depth == sectionDepth) {
                String name = text.endsWith(":") ? text.substring(0, text.length() - 1) : "";
                section = ".".equals(importer) && SECTIONS.contains(name) ? name : "";
                continue;
            }
            if (!section.isEmpty() && (importers || SECTIONS.contains(top))) {
                int nameDepth = sectionDepth + 2;
                if (depth == nameDepth) {
                    int colon = text.indexOf(':', text.startsWith("'") || text.startsWith("\"") ? text.indexOf(text.charAt(0), 1) : 0);
                    directName = unquoted(text.substring(0, colon));
                    String rest = text.substring(colon + 1).strip();
                    if (!rest.isEmpty()) direct.put(directName + "@" + version(rest), directName);
                } else if (depth == nameDepth + 2 && text.startsWith("version:") && directName != null) {
                    String value = version(text.substring(8));
                    if (!value.startsWith("link:")) direct.put(directName + "@" + value, directName);
                }
                continue;
            }
            // Every library, and what it needs.
            if ((top.equals("packages") || top.equals("snapshots")) && depth == 2) {
                String[] key = pnpmKey(text);
                current = key[0] + "@" + key[1];
                if (top.equals("packages") && !key[1].isEmpty()) all.putIfAbsent(current, new Locked(key[0], key[1], List.of()));
                inNeeds = false;
            } else if (current != null && depth == 4) {
                inNeeds = text.equals("dependencies:") || text.equals("optionalDependencies:");
            } else if (current != null && inNeeds && depth == 6) {
                // A name has no colon of its own; the value may have one (npm:, link:).
                int colon = text.startsWith("'") || text.startsWith("\"") ? text.indexOf(':', text.indexOf(text.charAt(0), 1)) : text.indexOf(':');
                if (colon > 0) {
                    String name = unquoted(text.substring(0, colon));
                    String value = version(text.substring(colon + 1));
                    // An alias "npm:other@1.0" points at another library.
                    if (value.startsWith("npm:")) {
                        String[] alias = pnpmKey(value.substring(4));
                        needs.computeIfAbsent(current, k -> new ArrayList<>()).add(alias[0] + "@" + alias[1]);
                    } else needs.computeIfAbsent(current, k -> new ArrayList<>()).add(name + "@" + value);
                }
            }
        }
        Map<String, Locked> joined = new LinkedHashMap<>();
        all.forEach((key, one) -> joined.put(key, new Locked(one.name(), one.version(), needs.getOrDefault(key, List.of()))));
        // Names that the manifest asks for but the lock gives under an older key are still direct.
        Set<String> wanted = direct(Json.map(Json.parse(manifest)));
        direct.values().removeIf(name -> !wanted.isEmpty() && !wanted.contains(name));
        return walk(joined, direct);
    }

    /** Where a version is forced on a library that another one brought: each program has its own field. */
    private static String forcedField(String manager) {
        return switch (manager) {
            case "yarn" -> "resolutions";
            case "pnpm" -> "pnpm.overrides";
            default -> "overrides";
        };
    }

    public static String changed(String manifest, List<Model.Change> changes, Set<String> done) {
        return changed(manifest, changes, done, "npm");
    }

    /** New versions in package.json; `^` and `~` stay as they were written. Others' libraries are forced. */
    public static String changed(String manifest, List<Model.Change> changes, Set<String> done, String manager) {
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
        String field = forcedField(manager);
        boolean nested = field.contains(".");
        String outer = nested ? field.substring(0, field.indexOf('.')) : null;
        String inner = nested ? field.substring(field.indexOf('.') + 1) : field;
        String pad = nested ? "      " : "    ";
        StringBuilder added = new StringBuilder();
        for (Model.Change change : force) {
            added.append(added.isEmpty() ? "" : ",").append("\n").append(pad).append(Json.quote(change.name())).append(": ").append(Json.quote(change.to()));
            done.add(change.name());
        }
        int from = 0;
        if (nested) {
            Matcher parent = Pattern.compile("\"" + outer + "\"\\s*:\\s*\\{").matcher(result);
            if (!parent.find()) {
                int end = result.lastIndexOf('}');
                String before = result.substring(0, end).stripTrailing();
                return before + (before.endsWith("{") ? "" : ",") + "\n  \"" + outer + "\": {\n    \"" + inner + "\": {" + added + "\n    }\n  }\n" + result.substring(end);
            }
            from = parent.end();
        }
        Matcher existing = Pattern.compile("\"" + inner + "\"\\s*:\\s*\\{").matcher(result);
        if (existing.find(from)) {
            boolean empty = result.substring(existing.end()).stripLeading().startsWith("}");
            return result.substring(0, existing.end()) + added + (empty ? "\n" + pad.substring(2) : ",") + result.substring(existing.end());
        }
        if (nested) {
            boolean empty = result.substring(from).stripLeading().startsWith("}");
            return result.substring(0, from) + "\n    \"" + inner + "\": {" + added + "\n    }" + (empty ? "\n  " : ",") + result.substring(from);
        }
        int end = result.lastIndexOf('}');
        String before = result.substring(0, end).stripTrailing();
        return before + (before.endsWith("{") ? "" : ",") + "\n  \"" + inner + "\": {" + added + "\n  }\n" + result.substring(end);
    }

    public List<String> apply(List<Model.Change> changes, Runner runner) throws IOException, InterruptedException {
        Path manifest = folder.resolve("package.json");
        Set<String> done = new HashSet<>();
        String before = read(manifest);
        Files.writeString(manifest, changed(before, changes, done, manager()));
        return changes.stream().filter(change -> !done.contains(change.name())).map(change -> change.name() + ": its version is not a number in package.json").toList();
    }

    public List<List<String>> build() throws IOException {
        List<List<String>> commands = new ArrayList<>();
        commands.add(manager().equals("npm") ? List.of(program(), "install", "--no-audit", "--no-fund") : List.of(program(), "install"));
        if (Json.map(Json.map(Json.parse(read(folder.resolve("package.json")))).get("scripts")).containsKey("build"))
            commands.add(List.of(program(), "run", "build"));
        return commands;
    }
}
