package vulnerabilities;

import java.io.IOException;
import java.nio.file.*;
import java.util.*;
import java.util.regex.*;

/**
 * .NET projects (.csproj, .fsproj, .vbproj) with PackageReference, and central versions in Directory.Packages.props.
 * The whole tree comes from packages.lock.json when the project keeps one, otherwise from `dotnet list package`.
 */
public final class Dotnet extends Ecosystem {
    Dotnet(Path folder) { super(folder); }

    public String title() { return ".NET"; }
    public String osv() { return "NuGet"; }

    static boolean isProject(Path file) {
        String name = file.getFileName().toString();
        return Files.isRegularFile(file) && (name.endsWith(".csproj") || name.endsWith(".fsproj") || name.endsWith(".vbproj"));
    }

    private List<Path> projects() throws IOException {
        try (DirectoryStream<Path> inside = Files.newDirectoryStream(folder, Dotnet::isProject)) {
            List<Path> found = new ArrayList<>();
            inside.forEach(found::add);
            Collections.sort(found);
            return found;
        }
    }

    /** Directory.Packages.props of this folder or of a folder above it, as MSBuild looks for it. */
    private Path central() {
        for (Path at = folder.toAbsolutePath(); at != null; at = at.getParent()) {
            Path props = at.resolve("Directory.Packages.props");
            if (Files.isRegularFile(props)) return props;
        }
        return null;
    }

    public List<Path> files() {
        List<Path> files = new ArrayList<>();
        try {
            files.addAll(projects());
        } catch (IOException ignored) {
            // A folder that cannot be listed has nothing to change.
        }
        Path central = central();
        if (central != null) files.add(central);
        files.add(folder.resolve("packages.lock.json"));
        return files;
    }

    private static final Pattern REFERENCE = Pattern.compile("(?s)<Package(Reference|Version)\\s+(?:Include|Update)\\s*=\\s*\"([^\"]+)\"([^>]*?)(/>|>(.*?)</Package\\1>)");
    private static final Pattern VERSION_ATTRIBUTE = Pattern.compile("\\bVersion\\s*=\\s*\"\\[?\\s*([0-9][^\",\\]\\s)]*)");
    private static final Pattern VERSION_ELEMENT = Pattern.compile("<Version>\\s*\\[?\\s*([0-9][^<,\\]\\s)]*)");

    /** The packages a project file or Directory.Packages.props names with a version. */
    public static List<Model.Dep> declared(String xml) {
        List<Model.Dep> found = new ArrayList<>();
        Matcher matcher = REFERENCE.matcher(xml.replaceAll("(?s)<!--.*?-->", ""));
        while (matcher.find()) {
            Matcher attribute = VERSION_ATTRIBUTE.matcher(matcher.group(3));
            Matcher element = VERSION_ELEMENT.matcher(matcher.group(5) == null ? "" : matcher.group(5));
            String version = attribute.find() ? attribute.group(1) : element.find() ? element.group(1) : null;
            if (version != null) found.add(new Model.Dep("NuGet", matcher.group(2), version, ""));
        }
        return found;
    }

    /** packages.lock.json: every framework lists Direct and Transitive packages with what each needs. */
    public static List<Model.Dep> locked(String lock) {
        // A project for several frameworks may resolve a package to another version in each: every version is kept.
        Map<String, String> names = new LinkedHashMap<>();
        Map<String, Set<String>> versions = new LinkedHashMap<>();
        Map<String, Set<String>> needs = new HashMap<>();
        Set<String> direct = new LinkedHashSet<>();
        Json.map(Json.map(Json.parse(lock)).get("dependencies")).forEach((framework, packages) ->
                Json.map(packages).forEach((name, value) -> {
                    Map<String, Object> one = Json.map(value);
                    String type = Json.text(one.get("type"));
                    // Other projects of the solution are not packages.
                    if (type.equals("Project")) return;
                    String key = name.toLowerCase(Locale.ROOT);
                    names.putIfAbsent(key, name);
                    versions.computeIfAbsent(key, k -> new LinkedHashSet<>()).add(Json.text(one.get("resolved")));
                    if (type.equals("Direct")) direct.add(key);
                    needs.computeIfAbsent(key, k -> new LinkedHashSet<>()).addAll(Json.map(one.get("dependencies")).keySet().stream().map(n -> n.toLowerCase(Locale.ROOT)).toList());
                }));
        Map<String, String> through = new HashMap<>();
        Deque<String> open = new ArrayDeque<>();
        for (String key : direct) {
            through.put(key, "");
            open.add(key);
        }
        while (!open.isEmpty()) {
            String key = open.poll();
            String root = through.get(key).isEmpty() ? names.get(key) : through.get(key);
            for (String need : needs.getOrDefault(key, Set.of()))
                if (names.containsKey(need) && !through.containsKey(need)) {
                    through.put(need, root);
                    open.add(need);
                }
        }
        List<Model.Dep> found = new ArrayList<>();
        versions.forEach((key, all) -> all.forEach(version -> {
            if (!version.isEmpty()) found.add(new Model.Dep("NuGet", names.get(key), version, through.getOrDefault(key, "another package")));
        }));
        return unique(found);
    }

    /** The answer of `dotnet list package --include-transitive --format json`. */
    public static List<Model.Dep> listed(String json) {
        List<Model.Dep> found = new ArrayList<>();
        for (Object project : Json.list(Json.map(Json.parse(json)).get("projects")))
            for (Object framework : Json.list(Json.map(project).get("frameworks"))) {
                for (Object one : Json.list(Json.map(framework).get("topLevelPackages")))
                    found.add(new Model.Dep("NuGet", Json.text(Json.map(one).get("id")), Json.text(Json.map(one).get("resolvedVersion")), ""));
                for (Object one : Json.list(Json.map(framework).get("transitivePackages")))
                    found.add(new Model.Dep("NuGet", Json.text(Json.map(one).get("id")), Json.text(Json.map(one).get("resolvedVersion")), "another package"));
            }
        return unique(found.stream().filter(dep -> !dep.version().isEmpty()).toList());
    }

    public List<Model.Dep> dependencies(Runner runner) throws IOException, InterruptedException {
        String lock = read(folder.resolve("packages.lock.json"));
        if (!lock.isBlank()) return locked(lock);
        List<Model.Dep> written = new ArrayList<>();
        for (Path project : projects()) written.addAll(declared(read(project)));
        Path central = central();
        if (central != null) written.addAll(declared(read(central)));
        Result result = runner.run(folder, List.of("dotnet", "list", "package", "--include-transitive", "--format", "json"));
        int from = result.output().indexOf('{');
        if (result.ok() && from >= 0) {
            List<Model.Dep> listed = listed(result.output().substring(from, result.output().lastIndexOf('}') + 1));
            if (!listed.isEmpty()) return listed;
        }
        return unique(written);
    }

    /** New versions in a project file or Directory.Packages.props; a range like [1.0] keeps its brackets. */
    public static String changed(String xml, Map<String, String> versions, Set<String> done) {
        Map<String, String> lower = new HashMap<>();
        versions.forEach((name, to) -> lower.put(name.toLowerCase(Locale.ROOT), to));
        StringBuilder out = new StringBuilder();
        Matcher matcher = REFERENCE.matcher(xml);
        int last = 0;
        while (matcher.find()) {
            String to = lower.get(matcher.group(2).toLowerCase(Locale.ROOT));
            if (to == null || xml.lastIndexOf("<!--", matcher.start()) > xml.lastIndexOf("-->", matcher.start())) continue;
            String whole = matcher.group();
            Matcher attribute = VERSION_ATTRIBUTE.matcher(whole);
            Matcher element = VERSION_ELEMENT.matcher(whole);
            String next = attribute.find() ? whole.substring(0, attribute.start(1)) + to + whole.substring(attribute.end(1))
                    : element.find() ? whole.substring(0, element.start(1)) + to + whole.substring(element.end(1)) : null;
            if (next == null) continue;
            out.append(xml, last, matcher.start()).append(next);
            last = matcher.end();
            done.add(matcher.group(2).toLowerCase(Locale.ROOT));
        }
        return out.append(xml.substring(last)).toString();
    }

    /**
     * A version forced on a package that another one brought. A project gets a PackageReference of its own; with
     * central versions, Directory.Packages.props gets a PackageVersion and transitive pinning, which makes it count.
     */
    public static String forced(String xml, Map<String, String> versions, boolean central) {
        if (versions.isEmpty()) return xml;
        String element = central ? "PackageVersion" : "PackageReference";
        StringBuilder lines = new StringBuilder();
        new TreeMap<>(versions).forEach((name, to) -> lines.append("    <").append(element).append(" Include=\"").append(name).append("\" Version=\"").append(to).append("\" />\n"));
        String result = xml;
        if (central && !result.contains("CentralPackageTransitivePinningEnabled")) {
            int group = result.indexOf("<PropertyGroup>");
            result = group >= 0
                    ? result.substring(0, group + 15) + "\n    <CentralPackageTransitivePinningEnabled>true</CentralPackageTransitivePinningEnabled>" + result.substring(group + 15)
                    : result.replaceFirst("(<Project[^>]*>)", "$1\n  <PropertyGroup>\n    <CentralPackageTransitivePinningEnabled>true</CentralPackageTransitivePinningEnabled>\n  </PropertyGroup>");
        }
        Matcher group = Pattern.compile("(?s)<ItemGroup[^>]*>(?=(?:(?!</ItemGroup>).)*<" + element + "\\b)").matcher(result);
        if (group.find()) {
            int end = result.indexOf("</ItemGroup>", group.end());
            String before = result.substring(0, end);
            int lineStart = before.lastIndexOf('\n') + 1;
            // Only blanks before the closing tag are its indentation; anything else on its line stays where it is.
            if (before.substring(lineStart).isBlank())
                return before.substring(0, lineStart) + lines + before.substring(lineStart) + result.substring(end);
            return before + "\n" + lines + "  " + result.substring(end);
        }
        int end = result.lastIndexOf("</Project>");
        return result.substring(0, end) + "  <ItemGroup>\n" + lines + "  </ItemGroup>\n" + result.substring(end);
    }

    public List<String> apply(List<Model.Change> changes, Runner runner) throws IOException, InterruptedException {
        Map<String, String> direct = new LinkedHashMap<>();
        Map<String, String> transitive = new LinkedHashMap<>();
        for (Model.Change change : changes) (change.direct() ? direct : transitive).put(change.name(), change.to());
        Set<String> done = new HashSet<>();
        Path central = central();
        List<Path> files = new ArrayList<>(projects());
        if (central != null) files.add(central);
        for (Path file : files) {
            String before = read(file);
            String after = changed(before, direct, done);
            if (!after.equals(before)) Files.writeString(file, after);
        }
        Map<String, String> rest = new LinkedHashMap<>();
        transitive.forEach((name, to) -> { if (!done.contains(name.toLowerCase(Locale.ROOT))) rest.put(name, to); });
        if (!rest.isEmpty()) {
            Path target = central != null ? central : projects().isEmpty() ? null : projects().get(0);
            if (target != null) {
                Files.writeString(target, forced(read(target), rest, central != null));
                rest.keySet().forEach(name -> done.add(name.toLowerCase(Locale.ROOT)));
            }
        }
        // The lock file follows the new versions.
        if (Files.isRegularFile(folder.resolve("packages.lock.json"))) must(runner, folder, List.of("dotnet", "restore", "--force-evaluate"));
        return changes.stream().filter(change -> !done.contains(change.name().toLowerCase(Locale.ROOT)))
                .map(change -> change.name() + ": no version in the project files").toList();
    }

    public List<List<String>> build() {
        return List.of(List.of("dotnet", "build", "--nologo"));
    }
}
