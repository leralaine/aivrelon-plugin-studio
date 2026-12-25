package example;

import aivrelon.plugin.Plugin;
import aivrelon.plugin.PluginContext;
import java.util.ArrayList;
import java.util.List;
import javafx.scene.Node;
import javafx.scene.control.ToggleButton;

/** Changes parts of the window that belong to aivrelon, and puts them back. */
public class FocusMode implements Plugin {
    /** The panels at the left, at the right and at the bottom, by the names they have in the style sheet. */
    private static final List<String> PANELS = List.of(".workspace-navigation", ".ai-panel", ".bottom-tabs");

    private PluginContext context;
    private final ToggleButton button = new ToggleButton("Focus");
    private final List<Node> hidden = new ArrayList<>();
    private Runnable larger;

    @Override
    public void start(PluginContext context) {
        this.context = context;
        button.getStyleClass().setAll("button", "chip-button");
        button.setOnAction(event -> set(hidden.isEmpty()));
        context.addToolbarItem(button);
        context.onCommand("toggle", () -> set(hidden.isEmpty()));
    }

    private void set(boolean focus) {
        if (focus) {
            for (String name : PANELS) {
                Node panel = context.root().lookup(name);
                if (panel != null && panel.isVisible() && !panel.visibleProperty().isBound()) {
                    show(panel, false);
                    hidden.add(panel);
                }
            }
            larger = context.addStyle(".code-area .paragraph-box .text { -fx-font-size: 1.25em; }");
            context.message("press Focus again to bring everything back");
        } else {
            for (Node panel : hidden) show(panel, true);
            hidden.clear();
            if (larger != null) larger.run();
        }
        button.setSelected(!hidden.isEmpty());
        context.editor().requestFocus();
    }

    /** A bound property is moved by aivrelon itself and may not be set. */
    private static void show(Node panel, boolean visible) {
        panel.setVisible(visible);
        if (!panel.managedProperty().isBound()) panel.setManaged(visible);
    }

    /** The panels are not ours, so aivrelon cannot bring them back for us. */
    @Override
    public void stop() {
        if (!hidden.isEmpty()) set(false);
    }
}
