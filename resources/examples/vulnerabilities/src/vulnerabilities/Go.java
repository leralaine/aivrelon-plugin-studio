package vulnerabilities;

import java.io.IOException;
import java.nio.file.*;
import java.util.*;

public final class Go extends Ecosystem {
    Go(Path folder) { super(folder); }

    public String title() { return "Go"; }
    public String osv() { return "Go"; }

    public List<Path> files() {
        return List.of(folder.resolve("go.mod"), folder.resolve("go.sum"));
    }

    public List<Model.Dep> dependencies(Runner runner) throws IOException, InterruptedException {
        return tree(must(runner, folder, List.of("go", "list", "-m", "-f", "{{if not .Main}}{{.Path}} {{.Version}} {{.Indirect}}{{end}}", "all")).output());
    }

    public static List<Model.Dep> tree(String output) {
        List<Model.Dep> found = new ArrayList<>();
        for (String line : output.lines().toList()) {
            String[] parts = line.trim().split(" ");
            if (parts.length == 3 && parts[1].startsWith("v")) found.add(new Model.Dep("Go", parts[0], parts[1].substring(1), parts[2].equals("true") ? "another module" : ""));
        }
        return found;
    }

    public List<String> apply(List<Model.Change> changes, Runner runner) throws IOException, InterruptedException {
        List<String> command = new ArrayList<>(List.of("go", "get"));
        changes.forEach(change -> command.add(change.name() + "@v" + change.to()));
        if (!changes.isEmpty()) must(runner, folder, command);
        must(runner, folder, List.of("go", "mod", "tidy"));
        return List.of();
    }

    public List<List<String>> build() {
        return List.of(List.of("go", "build", "./..."), List.of("go", "vet", "./..."));
    }
}
