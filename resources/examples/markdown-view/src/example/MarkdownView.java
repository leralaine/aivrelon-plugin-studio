package example;

import aivrelon.plugin.EditorState;
import aivrelon.plugin.Plugin;
import aivrelon.plugin.PluginContext;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import javafx.scene.Node;
import javafx.scene.control.Label;
import javafx.scene.control.ScrollPane;
import javafx.scene.layout.VBox;

/**
 * A panel that draws Markdown while it is being typed, and colours for .md files. It runs on a thread of its own
 * ("thread": "background"): the text is read there, and only the finished page goes to the window.
 */
public class MarkdownView implements Plugin {
    private final VBox page = new VBox(8);
    private PluginContext context;

    @Override
    public void start(PluginContext context) {
        this.context = context;
        page.getStyleClass().add("side-view");
        ScrollPane scroll = new ScrollPane(page);
        scroll.setFitToWidth(true);
        scroll.getStyleClass().add("plain-scroll");
        context.addPanel("view", "Markdown", scroll);

        // The names starting with -forge belong to the theme, so the panel changes together with it.
        context.addStyle("""
            .md-h1 { -fx-font-size: 1.6em; -fx-font-weight: bold; }
            .md-h2 { -fx-font-size: 1.3em; -fx-font-weight: bold; }
            .md-h3 { -fx-font-size: 1.1em; -fx-font-weight: bold; }
            .md-quote { -fx-text-fill: -forge-muted; -fx-border-color: transparent transparent transparent -forge-accent; -fx-border-width: 3; -fx-padding: 0 0 0 10; }
            .md-code { -fx-font-family: "monospace"; -fx-background-color: -forge-control; -fx-background-radius: 8; -fx-padding: 8; }
            """);

        LinkedHashMap<String, String> colours = new LinkedHashMap<>();
        colours.put("^```[\\s\\S]*?^```", "string");
        colours.put("^#{1,6} .*$", "keyword");
        colours.put("^\\s*([-*+]|\\d+\\.) ", "number");
        colours.put("^>.*$", "comment");
        colours.put("`[^`\\n]+`", "string");
        colours.put("\\*\\*[^*\\n]+\\*\\*", "type-name");
        colours.put("\\[[^\\]\\n]+\\]\\([^)\\n]+\\)", "call");
        context.addSyntax("md", colours);

        context.onCommand("show", () -> context.showPanel("view"));
        context.onEvent("opened", this::draw);
        context.onEvent("changed", this::draw);
        draw(context.current());
    }

    private void draw(EditorState state) {
        List<Node> shown = state.file().toLowerCase().endsWith(".md") ? blocks(state.text())
                : List.of(label("Open a file that ends with .md", "muted"));
        context.ui(() -> page.getChildren().setAll(shown));
    }

    /** One node for every heading, paragraph, list item, quote and piece of code. */
    private static List<Node> blocks(String text) {
        List<Node> result = new ArrayList<>();
        StringBuilder paragraph = new StringBuilder();
        StringBuilder code = null;
        for (String line : (text + "\n").split("\n", -1)) {
            boolean fence = line.startsWith("```");
            if (code != null) {
                if (fence) {
                    result.add(label(code.toString().stripTrailing(), "md-code"));
                    code = null;
                } else code.append(line).append('\n');
                continue;
            }
            int level = 0;
            while (level < line.length() && line.charAt(level) == '#') level++;
            boolean heading = level > 0 && level < 7 && line.startsWith(" ", level);
            boolean item = line.strip().matches("([-*+]|\\d+\\.) .*");
            boolean quote = line.startsWith(">");
            if ((fence || heading || item || quote || line.isBlank()) && !paragraph.isEmpty()) {
                result.add(label(plain(paragraph.toString().strip()), "soft"));
                paragraph.setLength(0);
            }
            if (fence) code = new StringBuilder();
            else if (heading) result.add(label(plain(line.substring(level + 1)), "md-h" + Math.min(level, 3)));
            else if (item) result.add(label(plain(line.strip().replaceFirst("^[-*+] ", "•  ")), "soft"));
            else if (quote) result.add(label(plain(line.substring(1).strip()), "md-quote"));
            else if (!line.isBlank()) paragraph.append(line.strip()).append(' ');
        }
        if (code != null) result.add(label(code.toString().stripTrailing(), "md-code"));
        return result;
    }

    /** Leaves the words of bold text, code and links. */
    private static String plain(String text) {
        return text.replaceAll("\\[([^\\]]+)\\]\\([^)]+\\)", "$1").replaceAll("\\*\\*([^*]+)\\*\\*", "$1").replaceAll("`([^`]+)`", "$1");
    }

    private static Label label(String text, String style) {
        Label label = new Label(text);
        label.setWrapText(true);
        label.setMaxWidth(Double.MAX_VALUE);
        label.setMinHeight(Label.USE_PREF_SIZE);
        label.getStyleClass().add(style);
        return label;
    }
}
