package vulnerabilities;

import java.io.IOException;
import java.nio.file.*;
import java.util.*;
import java.util.regex.*;

public final class Maven extends Ecosystem {
    Maven(Path folder) { super(folder); }

    public String title() { return "Maven"; }
    public String osv() { return "Maven"; }

    private String mvn() { return tool(folder, "mvnw", WINDOWS ? "mvn.cmd" : "mvn"); }

    /** The pom of the folder and of its modules. */
    public List<Path> files() {
        List<Path> found = new ArrayList<>();
        try {
            modules(folder, found);
        } catch (IOException error) {
            throw new java.io.UncheckedIOException(error);
        }
        return found;
    }

    private static void modules(Path at, List<Path> found) throws IOException {
        Path pom = at.resolve("pom.xml");
        if (!Files.isRegularFile(pom) || found.contains(pom) || found.size() > 200) return;
        found.add(pom);
        Matcher matcher = Pattern.compile("<module>\\s*([^<]+?)\\s*</module>").matcher(masked(read(pom)));
        while (matcher.find()) modules(at.resolve(matcher.group(1)).normalize(), found);
    }

    public List<Model.Dep> dependencies(Runner runner) throws IOException, InterruptedException {
        return tree(must(runner, folder, List.of(mvn(), "-B", "org.apache.maven.plugins:maven-dependency-plugin:3.8.1:tree", "-DoutputType=text")).output());
    }

    private static final Pattern LINE = Pattern.compile("^\\[INFO\\] ((?:[| ]  )*[+\\\\]- )?([^\\s:]+):([^\\s:]+):[^\\s:]+(?::[^\\s:]+)?:([^\\s:]+):(?:compile|runtime|test|provided|system)\\b");

    /** The output of `mvn dependency:tree`. */
    public static List<Model.Dep> tree(String output) {
        List<Model.Dep> found = new ArrayList<>();
        String direct = "";
        for (String line : output.lines().toList()) {
            Matcher matcher = LINE.matcher(line);
            if (!matcher.find() || matcher.group(1) == null) continue;
            String name = matcher.group(2) + ":" + matcher.group(3);
            boolean first = matcher.group(1).length() == 3;
            if (first) direct = name;
            found.add(new Model.Dep("Maven", name, matcher.group(4), first ? "" : direct));
        }
        return unique(found);
    }

    /** Comments are blanked, so that nothing inside them is changed; places stay the same. */
    static String masked(String pom) {
        Matcher matcher = Pattern.compile("(?s)<!--.*?-->").matcher(pom);
        StringBuilder out = new StringBuilder(pom);
        while (matcher.find())
            for (int i = matcher.start(); i < matcher.end(); i++) if (out.charAt(i) != '\n') out.setCharAt(i, ' ');
        return out.toString();
    }

    private static String tag(String block, String name) {
        Matcher matcher = Pattern.compile("<" + name + ">\\s*([^<]*?)\\s*</" + name + ">").matcher(block);
        return matcher.find() ? matcher.group(1) : "";
    }

    private record Edit(int from, int to, String text) { }

    /** Writes new versions into one pom: into the version itself or into the property it names.
      * Names that were written are added to `done`.
      */
    public static String changed(String pom, Map<String, String> versions, Set<String> done) {
        String clean = masked(pom);
        List<Edit> edits = new ArrayList<>();
        Matcher blocks = Pattern.compile("(?s)<(dependency|parent|plugin)>.*?</\\1>").matcher(clean);
        while (blocks.find()) {
            String block = blocks.group().replaceAll("(?s)<(exclusions|configuration|dependencies)>.*?</\\1>", "");
            String group = tag(block, "groupId");
            String name = (group.isEmpty() && blocks.group(1).equals("plugin") ? "org.apache.maven.plugins" : group) + ":" + tag(block, "artifactId");
            String to = versions.get(name);
            if (to == null) continue;
            Matcher version = Pattern.compile("<version>\\s*([^<]*?)\\s*</version>").matcher(blocks.group());
            if (!version.find()) continue;
            String written = version.group(1);
            if (written.startsWith("${") && written.endsWith("}")) {
                String property = written.substring(2, written.length() - 1);
                Matcher value = Pattern.compile("<" + Pattern.quote(property) + ">\\s*([^<]*?)\\s*</" + Pattern.quote(property) + ">").matcher(clean);
                if (value.find()) {
                    edits.add(new Edit(value.start(1), value.end(1), to));
                    done.add(name);
                }
            } else {
                edits.add(new Edit(blocks.start() + version.start(1), blocks.start() + version.end(1), to));
                done.add(name);
            }
        }
        edits.sort(Comparator.comparingInt(Edit::from).reversed());
        StringBuilder out = new StringBuilder(pom);
        int last = Integer.MAX_VALUE;
        for (Edit edit : edits) {
            if (edit.from() >= last) continue;
            out.replace(edit.from(), edit.to(), edit.text());
            last = edit.from();
        }
        return out.toString();
    }

    /** Puts versions into dependencyManagement, which decides also for libraries that others bring. */
    public static String forced(String pom, Map<String, String> versions) {
        StringBuilder added = new StringBuilder();
        versions.forEach((name, version) -> {
            String[] parts = name.split(":");
            added.append("\n      <dependency>\n        <groupId>").append(parts[0]).append("</groupId>\n        <artifactId>").append(parts[1])
                    .append("</artifactId>\n        <version>").append(version).append("</version>\n      </dependency>");
        });
        if (added.isEmpty()) return pom;
        String clean = masked(pom);
        // Profiles have sections of their own, which are not the place.
        String outside = clean;
        Matcher profiles = Pattern.compile("(?s)<profiles>.*</profiles>").matcher(clean);
        if (profiles.find()) outside = clean.substring(0, profiles.start()) + " ".repeat(profiles.end() - profiles.start()) + clean.substring(profiles.end());
        Matcher management = Pattern.compile("(?s)<dependencyManagement>\\s*<dependencies>").matcher(outside);
        if (management.find()) return pom.substring(0, management.end()) + added + pom.substring(management.end());
        int end = outside.lastIndexOf("</project>");
        if (end < 0) return pom;
        return pom.substring(0, end) + "  <dependencyManagement>\n    <dependencies>" + added + "\n    </dependencies>\n  </dependencyManagement>\n" + pom.substring(end);
    }

    public List<String> apply(List<Model.Change> changes, Runner runner) throws IOException {
        Map<String, String> versions = new LinkedHashMap<>();
        changes.forEach(change -> versions.put(change.name(), change.to()));
        Set<String> done = new HashSet<>();
        for (Path pom : files()) {
            String before = read(pom);
            String after = changed(before, versions, done);
            if (!after.equals(before)) Files.writeString(pom, after);
        }
        Map<String, String> force = new LinkedHashMap<>();
        for (Model.Change change : changes) if (!done.contains(change.name()) && !change.direct()) force.put(change.name(), change.to());
        if (!force.isEmpty()) Files.writeString(folder.resolve("pom.xml"), forced(read(folder.resolve("pom.xml")), force));
        return changes.stream().filter(change -> change.direct() && !done.contains(change.name()))
                .map(change -> change.name() + ": its version is not written in the pom (it comes from the parent)").toList();
    }

    public List<List<String>> build() {
        return List.of(List.of(mvn(), "-B", "test-compile"));
    }
}
