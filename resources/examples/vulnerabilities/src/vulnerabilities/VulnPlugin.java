package vulnerabilities;

import aivrelon.plugin.Plugin;
import aivrelon.plugin.PluginContext;
import javafx.application.Platform;
import javafx.scene.control.*;
import javafx.scene.layout.*;

import java.io.*;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.util.*;
import java.util.concurrent.TimeUnit;

public class VulnPlugin implements Plugin {
    private PluginContext context;
    private final VBox results = new VBox(8);
    private final Label status = new Label("Press Check.");
    private final Button check = new Button("Check");
    private final Button update = new Button("Update all dependencies");
    private final Button undo = new Button("Undo update");
    private final Button cancel = new Button("Cancel");
    private final Map<Path, String> before = new LinkedHashMap<>();
    private List<Engine.Module> modules = List.of();
    private Path checked;
    private volatile Thread worker;
    private volatile Process running;

    @Override
    public void start(PluginContext context) {
        this.context = context;
        Label note = new Label("Names and versions of your libraries are sent to osv.dev and to the package repositories. Update and Check run the build tools of the project.");
        note.setWrapText(true);
        note.getStyleClass().add("muted");
        status.setWrapText(true);
        // In a short window the lists give way, not the words.
        note.setMinHeight(Region.USE_PREF_SIZE);
        status.setMinHeight(Region.USE_PREF_SIZE);
        update.getStyleClass().add("primary-button");
        for (Button button : new Button[] {check, update, undo, cancel}) button.setMaxWidth(Double.MAX_VALUE);
        check.setOnAction(e -> check());
        update.setOnAction(e -> update());
        undo.setOnAction(e -> undo());
        cancel.setOnAction(e -> stopWork());
        ScrollPane scroll = new ScrollPane(results);
        scroll.setFitToWidth(true);
        VBox.setVgrow(scroll, Priority.ALWAYS);
        VBox panel = new VBox(8, note, check, update, undo, cancel, status, scroll);
        panel.getStyleClass().add("side-view");
        VBox.setVgrow(panel, Priority.ALWAYS);
        buttons(false);
        context.addPanel("vulnerabilities", "Dependencies", panel);
        context.onCommand("check", () -> {
            context.showPanel("vulnerabilities");
            if (worker == null) check();
        });
    }

    @Override
    public void stop() {
        stopWork();
    }

    private void buttons(boolean busy) {
        check.setDisable(busy);
        update.setDisable(busy || modules.stream().allMatch(m -> m.dependencies().isEmpty()));
        undo.setDisable(busy || before.isEmpty());
        cancel.setVisible(busy);
        cancel.setManaged(busy);
    }

    private void stopWork() {
        Thread thread = worker;
        if (thread != null) thread.interrupt();
        Process process = running;
        if (process != null) {
            process.descendants().forEach(ProcessHandle::destroy);
            process.destroy();
        }
    }

    private interface Work {
        void run(Engine engine) throws IOException, InterruptedException;
    }

    private void inBackground(Work work) {
        buttons(true);
        Engine engine = new Engine(new Sources(), this::run, text -> Platform.runLater(() -> status.setText(text)));
        Thread thread = new Thread(() -> {
            String failure = null;
            try {
                work.run(engine);
            } catch (InterruptedException stopped) {
                failure = "Cancelled.";
            } catch (IOException | RuntimeException error) {
                failure = "Failed: " + error.getMessage();
            }
            String said = failure;
            Platform.runLater(() -> {
                worker = null;
                if (said != null) status.setText(said);
                buttons(false);
            });
        }, "vulnerabilities");
        thread.setDaemon(true);
        worker = thread;
        thread.start();
    }

    private Ecosystem.Result run(Path folder, List<String> command) throws IOException, InterruptedException {
        ProcessBuilder builder = new ProcessBuilder(command).directory(folder.toFile()).redirectErrorStream(true);
        // A program started from the Dock does not see the folders that a terminal adds.
        String path = builder.environment().getOrDefault("PATH", "");
        if (!Ecosystem.WINDOWS)
            builder.environment().put("PATH", path + ":/opt/homebrew/bin:/usr/local/bin:/usr/local/go/bin:" + System.getProperty("user.home") + "/.cargo/bin");
        builder.environment().putIfAbsent("JAVA_HOME", System.getProperty("java.home"));
        if (!Ecosystem.WINDOWS && !command.get(0).contains("/")) {
            for (String place : builder.environment().get("PATH").split(":")) {
                Path found = Path.of(place, command.get(0));
                if (Files.isExecutable(found)) {
                    command = new ArrayList<>(command);
                    command.set(0, found.toString());
                    break;
                }
            }
        }
        builder.command(command);
        Process process;
        try {
            process = builder.start();
        } catch (IOException missing) {
            throw new IOException(command.get(0) + " was not found. Install it first.");
        }
        running = process;
        try {
            process.getOutputStream().close();
            StringBuilder output = new StringBuilder();
            try (Reader reader = new InputStreamReader(process.getInputStream(), StandardCharsets.UTF_8)) {
                char[] part = new char[8192];
                for (int read = reader.read(part); read >= 0; read = reader.read(part)) {
                    output.append(part, 0, read);
                    // Only the last part of a very long output is of use.
                    if (output.length() > 4_000_000) output.delete(0, output.length() - 2_000_000);
                }
            }
            if (!process.waitFor(30, TimeUnit.MINUTES)) throw new IOException(command.get(0) + " did not end in 30 minutes");
            if (Thread.interrupted()) throw new InterruptedException();
            return new Ecosystem.Result(process.exitValue() == 0, output.toString());
        } finally {
            if (process.isAlive()) process.destroyForcibly();
            running = null;
        }
    }

    private void line(String text, String style) {
        Label label = new Label(text);
        label.setWrapText(true);
        label.setMaxWidth(Double.MAX_VALUE);
        if (style != null) label.getStyleClass().add(style);
        results.getChildren().add(label);
    }

    private void check() {
        Path root = context.current().project();
        if (root == null) {
            status.setText("Open a project folder first.");
            return;
        }
        if (!context.saveAll()) return;
        if (!root.equals(checked)) before.clear();
        checked = root;
        results.getChildren().clear();
        modules = List.of();
        inBackground(engine -> {
            List<Engine.Module> found = engine.check(root);
            Platform.runLater(() -> show(root, found));
        });
    }

    private void show(Path root, List<Engine.Module> found) {
        modules = found;
        int holes = 0;
        for (Engine.Module module : found) {
            line(Engine.label(root, module.ecosystem()) + " · " + module.dependencies().size() + " libraries", "row-title");
            if (module.failure() != null) line(module.failure(), "danger-text");
            else if (module.findings().isEmpty()) line("No known vulnerabilities.", "muted");
            for (Model.Finding finding : module.findings()) {
                holes++;
                Model.Dep dep = finding.dependency();
                line((finding.severity().isEmpty() ? "" : finding.severity() + " · ") + dep.name() + " " + dep.version()
                        + (finding.fixed() == null ? " · no repaired version yet" : " → " + finding.fixed())
                        + (dep.direct() ? "" : "\nbrought by " + dep.through())
                        + "\n" + String.join(", ", finding.ids().subList(0, Math.min(4, finding.ids().size()))) + "\n" + finding.summary(), "card");
            }
        }
        status.setText(found.isEmpty() ? "No build files here. Known: Maven, Gradle, npm, yarn, pnpm, requirements.txt, pyproject.toml, Go, Cargo, .NET."
                : holes == 0 ? "Checked. Nothing vulnerable is known." : holes + " vulnerable libraries.");
    }

    private void update() {
        Path root = checked;
        if (root == null || !root.equals(context.current().project())) {
            status.setText("Check this project first.");
            return;
        }
        if (!context.saveAll()) return;
        List<Engine.Module> all = modules;
        before.clear();
        results.getChildren().clear();
        inBackground(engine -> {
            try {
                for (Engine.Module module : all) {
                    if (module.failure() != null) continue;
                    Engine.Outcome outcome = engine.update(module, before);
                    Platform.runLater(() -> report(root, outcome));
                }
            } finally {
                // Also after a cancelled or failed update the editor shows what is on the disk.
                Platform.runLater(context::filesChanged);
            }
            Platform.runLater(() -> status.setText("Done. Check again to see what is left."));
        });
    }

    private void report(Path root, Engine.Outcome outcome) {
        line(Engine.label(root, outcome.ecosystem()) + " · " + (outcome.changes().isEmpty() ? "already the newest" : outcome.built() ? "updated, the build passed" : "updated, the BUILD FAILED"),
                outcome.built() ? "row-title" : "danger-text");
        for (Model.Change change : outcome.changes()) line(change.toString(), "muted");
        for (String skipped : outcome.skipped()) line("Not changed — " + skipped, null);
        if (outcome.built()) return;
        line(outcome.errors(), "card");
        if (outcome.brokenBefore()) line("The build fails without the update too, so it is not the cause alone.", null);
        else if (outcome.broke().isEmpty()) line("Each change builds alone with the ones before it; together they do not.", null);
        else {
            line("These updates break the build:", "danger-text");
            for (String broke : outcome.broke()) line(broke, "card");
        }
    }

    private void undo() {
        try {
            Engine.restore(before);
            before.clear();
            context.filesChanged();
            results.getChildren().clear();
            status.setText("The files are as they were before the update.");
        } catch (IOException error) {
            status.setText("Cannot undo: " + error.getMessage());
        }
        buttons(false);
    }
}
