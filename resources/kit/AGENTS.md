# Rules for making an aivrelon plugin

You are helping a person make a plugin for aivrelon, a desktop code editor. The person may not be a programmer. The plugin is this folder; `plugin.json` describes it.

## How to work

1. Ask what the plugin should do only if you cannot tell from the request. Otherwise start.
2. Choose the simplest level that solves the task:
   - **Simple** — only `plugin.json`: commands with `ask`, `insert` or `run`, snippets, themes. Most ideas need nothing more.
   - **Script** — add `main`, a script. Only when the plugin must react to events, compute something, change text by rules or show a panel.
   - **Full access** — add `jar` and `class`, written in Java. Only when the plugin must change the window itself, draw something that panel items cannot show, or colour a new language. A mistake here can disturb the whole editor, so say why a script was not enough.
3. Change `id` and `name` in `plugin.json`. Keep `"api": 1` and the `$schema` line. Raise `version` with every later change that the person installs.
4. Write files only inside this folder. Do not change `AGENTS.md`, `CLAUDE.md` or `plugin.schema.json`.
5. Check the plugin (see "Check") and fix every problem before you say that it is ready.
6. Tell the person in plain words what the plugin does, where its button is, which permissions it asks for and why, and how to install it: **Settings → Plugins → Install folder…**.

When the person gives you the source code of a JetBrains plugin to port, read `PORTING.md` too, if it is in this folder.

## Never

- Never ask for a permission that the plugin does not use.
- Never put passwords, keys or tokens in the files, and never ask the person for them.
- Never send code or other data of the person to the internet, delete files or install software, unless the person asked for exactly that. Say clearly in `description` when a plugin does.
- Never add a library when the standard library is enough. Everything the script needs must be in this folder.
- Never read or change project files directly from a script. Use `read` and `edit`: then unsaved text is seen and Undo works.
- The exception: a file that is not text, such as a database or a picture, cannot come through `read`. A script may read such a file itself, only for reading (SQLite: `file:...?mode=ro`), only inside `project`, with `files.read` in `permissions`. Say so to the person.

## Simple plugins

`${...}` in `ask`, `insert` and the arguments of `run` is replaced when the command starts. With `ask` and `run`, a command that uses `${selection}` asks the person to select something first. `run` has no shell: no pipes, no `&&`, no `*`. On Windows it starts only `.exe` programs, so `npm` does not work there.

```json
{
  "$schema": "./plugin.schema.json",
  "id": "explain-simply",
  "name": "Explain simply",
  "version": "1.0.0",
  "api": 1,
  "commands": [
    {
      "id": "explain",
      "title": "Explain simply",
      "show": ["editor-menu", "ai-panel"],
      "shortcut": "Shortcut+Shift+E",
      "ask": "Explain this code in simple words:\n${selection}"
    }
  ]
}
```

These shortcuts belong to aivrelon: Shortcut with K, O, S, C, V, X, Z, A, Y, Q, W, H or M, Shortcut+Shift+Z and Ctrl+Space.

## Script plugins

aivrelon starts the script and writes events to its standard input, one JSON object per line. The script prints actions to its standard output, one JSON object per line.

- **After every event print `{"do":"done"}`**, also after `start`, `answer` and events you ignore. The next event comes only then. Without it the script is stopped after 10 seconds.
- Flush the output after every line.
- Keep reading until the input closes. Do not exit by yourself.
- Print only JSON actions. Other lines go to the log, which is fine for debugging.
- Do not wait inside an event for an `answer`: finish the event with `done`, the answer comes as an event of its own.
- For `edit` with `text`, send back `version` from the same event. If the person typed something since, the edit is refused and nothing is lost.
- `ask` works only after the person did something: chose a command, used the panel or saved the file.
- Send the whole panel every time. What the person typed in a field stays as long as you send the same `value`.
- After two failures within ten minutes the plugin is switched off.

Prefer Python 3 for scripts, standard library only. A complete script, with `"main": "main.py"`, `"permissions": ["files.read"]` and a command without `ask`, `insert` or `run`:

```python
import json
import sys


def send(**action):
    print(json.dumps(action), flush=True)


for line in sys.stdin:
    event = json.loads(line)
    if event["event"] in ("start", "command"):
        words = len(event["text"].split())
        send(do="panel", title="Words", show=event["event"] == "command", items=[
            {"type": "text", "text": f"{words} words in this file"},
        ])
    send(do="done")
```

## Full access plugins

`plugin.json` has `"jar": "plugin.jar"`, `"class": "example.MyPlugin"` and `"thread": "background"`. Put the sources in `src`, in folders that follow the package: `src/example/MyPlugin.java`. Do not make the jar: aivrelon builds it with Java 25 when the plugin is installed. Only the Java standard library, JavaFX (base, graphics, controls), RichTextFX and `aivrelon.plugin` are there; other libraries cannot be used.

- The class is public, has a public constructor without parameters and implements `aivrelon.plugin.Plugin`: `void start(PluginContext context)` and, if needed, `void stop()`.
- Always write `"thread": "background"`: `start`, `stop`, events and buttons then run on the plugin's own thread, one after another, and the window never waits. The methods of `context` go to the window thread by themselves; change your own parts of the window (labels of your panel, `root()`, `editor()`) only inside `context.ui(() -> ...)`. The answer of `ask` comes on the plugin's thread.
- Add everything through `context`: then aivrelon removes it by itself. Undo in `stop()` whatever you changed directly through `root()`, `stage()` or `editor()`, exactly to what it was before.
- Never set a property that is bound (`isBound()`), never remove parts of aivrelon from the window: hide them with `setVisible` and `setManaged`. A `lookup` may find nothing.
- Use colours of the theme in styles: `-forge-text`, `-forge-text-soft`, `-forge-muted`, `-forge-accent`, `-forge-control`, `-forge-border`, `-forge-danger`. Useful style classes: `side-view`, `card`, `row-title`, `muted`, `primary-button`, `chip-button`.
- A plugin that fails to start is switched off at once, otherwise the second error within ten minutes does it.
- `permissions` are not needed: `full` comes with `jar`.

```java
public interface PluginContext {
    void ui(Runnable work);                         // your own changes of the window, on its thread; waits for them
    // Each of these returns a Runnable that removes it again.
    Runnable addPanel(String id, String title, Node content);
    Runnable showInEditor(Node content);            // covers the code editor
    Runnable addToolbarItem(Node item);
    Runnable addStatusItem(Node item);
    Runnable addMenuItem(MenuItem item);            // menu of the code editor
    Runnable addStyle(String css);                  // JavaFX CSS
    // regular expression -> keyword, string, comment, number, type-name or call; the first match wins
    Runnable addSyntax(String extension, LinkedHashMap<String, String> rules);
    Runnable onCommand(String id, Runnable action); // a command of plugin.json without ask, insert and run
    Runnable onEvent(String name, Consumer<EditorState> action); // opened, changed, saved, selection

    void onStop(Runnable action);
    void showPanel(String id);
    EditorState current();   // file(), language(), text(), selection(), line(), project() - project may be null, file ""
    List<String> files();
    String read(String file);                       // these four throw IllegalStateException with a reason
    void open(String file, int line);
    void replaceText(String text);
    void replaceSelection(String text);
    boolean saveAll();                              // saves changed files after asking; false if refused
    void filesChanged();                            // you wrote files yourself: open ones are read again
    void run(List<String> command);
    CompletableFuture<String> ask(String text);     // the user's AI
    void message(String text);
    void log(String text);
    Path folder();
    Stage stage();
    BorderPane root();
    CodeArea editor();                              // RichTextFX
}
```

A complete plugin:

```java
package example;

import aivrelon.plugin.EditorState;
import aivrelon.plugin.Plugin;
import aivrelon.plugin.PluginContext;
import javafx.scene.control.Label;

public class MyPlugin implements Plugin {
    private final Label words = new Label();

    @Override
    public void start(PluginContext context) {
        context.addStatusItem(words);
        context.onEvent("opened", this::count);
        context.onEvent("changed", this::count);
        count(context.current());
    }

    private void count(EditorState state) {
        String text = state.text().strip();
        words.setText((text.isEmpty() ? 0 : text.split("\\s+").length) + " words");
    }
}
```

## Check

Run the check after every change. It reads `plugin.json`, starts the script with a sample file, runs every script command, sends every event from `events` and uses every control of the panel once. For full access it compiles the sources and looks at the class, but cannot open the window: say that the person has to try it. It starts no programs from `run`, asks no AI and changes no files itself.

Mac:

```bash
/Applications/aivrelon.app/Contents/MacOS/aivrelon --check-plugin .
```

Windows, with the folder that was chosen during setup; the result is in `check.txt`:

```powershell
Start-Process -Wait "C:\path\to\aivrelon\aivrelon.exe" -ArgumentList "--check-plugin", ".", "check.txt"; Get-Content check.txt; Remove-Item check.txt
```

The last line is `OK` when everything works. `PROBLEM` lines say what to fix. If aivrelon is not there, or it opens a window instead (then it is older than this option), compare `plugin.json` with `plugin.schema.json`, tell the person that the plugin was not checked, and let them install it: mistakes are shown before anything changes.

## Format

<!-- format:start -->
### plugin.json

| Field | Value | Required | Meaning |
|---|---|---|---|
| `$schema` | text |  | Lets editors check the file while you type: "./plugin.schema.json". |
| `id` | text | yes | Unique name. Lowercase Latin letters, digits and hyphens, up to 64. |
| `name` | text up to 60 | yes | What the user sees. |
| `version` | text | yes | Three numbers: "1.0.0". |
| `api` | number | yes | Always 1. |
| `description` | text up to 300 |  | One sentence about what the plugin does. |
| `author` | text up to 80 |  | Who made it. |
| `commands` | list, up to 200 |  | Buttons, menu items and shortcuts. |
| `snippets` | list, up to 200 |  | Pieces of code. |
| `themes` | list, up to 200 |  | Colour themes. |
| `main` | text |  | Script file in the plugin folder. |
| `runtime` | list of texts |  | Program that runs "main". Needed for files other than .py, .js, .mjs, .cjs, .rb and .sh. |
| `events` | list of `opened`, `changed`, `saved`, `selection` |  | What the script wants to hear about. |
| `permissions` | list of `files.read`, `files.write`, `run`, `ai`, `full` |  | What the script may do through aivrelon. Simple commands need none. |
| `icon` | text |  | Picture for the buttons, PNG or JPG in the plugin folder. |
| `jar` | text |  | Full access: the jar with the plugin. With Java files in "src" aivrelon builds it by itself. |
| `class` | text |  | Full access: the class that implements aivrelon.plugin.Plugin, for example "example.MyPlugin". |
| `thread` | one of `window`, `background` |  | Full access: "background" runs the code of the plugin on a thread of its own, so the window never waits for it; what it asks of the window runs on the window's thread. "window", as before, runs it on the thread of the window. |
| `source` | object |  | Where the plugin comes from, to install it from a repository. |

### Commands

A command. It has exactly one of ask, insert and run; with "main" or "jar" it may have none, then the script receives the event "command" and the class its onCommand.

| Field | Value | Required | Meaning |
|---|---|---|---|
| `id` | text | yes | Unique in this plugin. Lowercase Latin letters, digits and hyphens. |
| `title` | text up to 60 | yes | What the user sees. |
| `show` | list of `editor-menu`, `toolbar`, `sidebar`, `ai-panel`, `search` |  | Where the command appears. Without it, only in search. |
| `shortcut` | text |  | Keys joined with +, including Shortcut, Ctrl or Alt: "Shortcut+Shift+E". Shortcut is Command on Mac and Ctrl on Windows. |
| `ask` | text up to 20000 |  | Text to send to the user's AI. Placeholders work. |
| `insert` | text up to 20000 |  | Text that replaces the selection. Placeholders work. |
| `run` | list of texts |  | A program and its arguments, one per item, without a shell. Placeholders work in arguments only. |

### Placeholders

| Write | Becomes |
|---|---|
| `${selection}` | the selected text |
| `${file}` | the open file; a full path in "run", a path inside the project elsewhere |
| `${fileName}` | the name of the open file |
| `${language}` | the language of the open file |
| `${project}` | the project folder; a full path in "run", its name elsewhere |
| `${input:Question}` | asks the user this question first |

### Snippets

A piece of code inserted by typing the start of its name and pressing Ctrl+Space.

| Field | Value | Required | Meaning |
|---|---|---|---|
| `name` | text up to 60 | yes | The name to type. Use letters and digits only. |
| `languages` | list of `Swift`, `C++`, `Java`, `Kotlin`, `Scala`, `Go`, `Rust`, `Python`, `C#`, `JavaScript`, `TypeScript`, `HTML`, `CSS`, `JSON`, `Text` |  | Languages where it is offered. Without it, all. |
| `text` | text up to 20000 | yes | The code. Placeholders do not work here. With fields, $NAME$ marks the place of a field and $END$ the last place of the cursor. |
| `fields` | list, up to 30 |  | Places to fill in. Tab goes to the next one, the same name is filled in everywhere at once. |
| `description` | text up to 300 |  | Shown in the list beside the name. |

### Themes

A colour theme. Contrast of text to background must be at least 4.5, of accent to codeBackground at least 3.

| Field | Value | Required | Meaning |
|---|---|---|---|
| `id` | text | yes | Unique in this plugin. |
| `name` | text | yes | What the user sees. |
| `base` | one of `dark`, `light` | yes | The kind of theme. |
| `background` | text | yes | Window background, #RRGGBB. |
| `panel` | text | yes | Panels. |
| `text` | text | yes | Main text. |
| `muted` | text | yes | Secondary text. |
| `accent` | text | yes | Buttons and highlights. |
| `codeBackground` | text | yes | Editor background. |
| `codeText` | text |  | Ordinary code. The colours of the code are chosen by aivrelon when they are missing. |
| `keyword` | text |  | Keywords. |
| `string` | text |  | Strings. |
| `number` | text |  | Numbers. |
| `comment` | text |  | Comments. |
| `type` | text |  | Names of types. |
| `call` | text |  | Calls of functions. |

### Permissions

| Permission | Allows |
|---|---|
| `files.read` | text, selection, line and project in events; actions `files`, `read`, `open` |
| `files.write` | actions `edit` |
| `run` | actions `run` |
| `ai` | actions `ask` |
| `full` | comes with `jar`, do not list it |

### Events

The script reads them from its input.

| Event | When | List it in events |
|---|---|---|
| `start` | The script has started. |  |
| `command` | A command of the plugin was chosen: "command" is its id. |  |
| `panel` | A control was used: "control" is its id, "value" its value, "values" the values of all controls. |  |
| `answer` | The result of an action with an id: "id", "ok", then "value" or "error". |  |
| `opened` | Another file was opened. | yes |
| `changed` | The text changed and typing paused. | yes |
| `saved` | The file was saved. | yes |
| `selection` | Another part is selected. | yes |

Every event also has the state of the editor:

| Field | Meaning | Needs files.read |
|---|---|---|
| `event` | What happened. |  |
| `api` | 1. |  |
| `file` | The open file, path inside the project. Missing when nothing is open. |  |
| `language` | Its language. |  |
| `version` | Grows with every change of the text. |  |
| `text` | The whole text. | yes |
| `selection` | The selected text or "". | yes |
| `line` | Line of the cursor, from 1. | yes |
| `column` | Place of the cursor in its line, from 1. With "line" it says which word the cursor is on. | yes |
| `project` | Full path of the project folder. Missing without a project. | yes |

### Actions

The script prints them. Each has the field `do`.

**`done`** — Ends every event. The next event comes only after it.

**`message`** — Shows a line at the bottom of the window.

| Field | Value | Required | Meaning |
|---|---|---|---|
| `text` | text up to 300 | yes | The text. |
| `id` | text or number |  | Any id. The result comes back in the event "answer" with the same id. |

**`panel`** — Shows or replaces the plugin's panel. An empty "items" removes it.

| Field | Value | Required | Meaning |
|---|---|---|---|
| `title` | text up to 60 |  | Needed when there are items. |
| `items` | list | yes | What the panel is made of, see below. |
| `show` | `true` / `false` |  | Brings the panel forward; works only as an answer to the user. |
| `id` | text or number |  | Any id. The result comes back in the event "answer" with the same id. |

**`files`** — Answers with the files of the project. Needs `files.read`.

| Field | Value | Required | Meaning |
|---|---|---|---|
| `id` | text or number |  | Any id. The result comes back in the event "answer" with the same id. |

**`read`** — Answers with the text of a project file. Needs `files.read`.

| Field | Value | Required | Meaning |
|---|---|---|---|
| `file` | text | yes | Path inside the project. |
| `id` | text or number |  | Any id. The result comes back in the event "answer" with the same id. |

**`open`** — Opens a file in the editor. Needs `files.read`.

| Field | Value | Required | Meaning |
|---|---|---|---|
| `file` | text | yes | Path inside the project. |
| `line` | number |  | Line to go to, from 1. |
| `id` | text or number |  | Any id. The result comes back in the event "answer" with the same id. |

**`edit`** — Changes the open file. Give either text with version, or selection. The user can undo it. Needs `files.write`.

| Field | Value | Required | Meaning |
|---|---|---|---|
| `text` | text up to 1048576 |  | New text of the whole file. |
| `version` | number |  | The version from the event that the text was made from. |
| `selection` | text up to 1048576 |  | Text instead of the selected part. |
| `file` | text |  | Refuses the edit when another file is open. |
| `id` | text or number |  | Any id. The result comes back in the event "answer" with the same id. |

**`run`** — Starts a program in the project folder and shows its output to the person in Services. The answer only says that it started: the output never comes back to the script. A script that needs the output starts the program itself. Needs `run`.

| Field | Value | Required | Meaning |
|---|---|---|---|
| `command` | list of texts | yes | The program and its arguments. |
| `id` | text or number |  | Any id. The result comes back in the event "answer" with the same id. |

**`ask`** — Asks the user's AI. One question at a time, up to five after each action of the user. Needs `ai`.

| Field | Value | Required | Meaning |
|---|---|---|---|
| `text` | text up to 200000 | yes | The question. |
| `id` | text or number | yes | The answer comes back with it. |

### Panel items

Each has the field `type`.

**`text`** — Text.

| Field | Value | Required | Meaning |
|---|---|---|---|
| `text` | text up to 10000 | yes | The text. |
| `style` | one of `normal`, `title`, `muted`, `code`, `warning` |  | How it looks. |

**`button`** — A button. Its event has no value.

| Field | Value | Required | Meaning |
|---|---|---|---|
| `id` | text up to 100 | yes | Unique in the panel. |
| `text` | text up to 100 | yes | Its title. |
| `primary` | `true` / `false` |  | The main button of the panel. |

**`field`** — A line of text. Its value comes after Enter, and in "values" with every other event.

| Field | Value | Required | Meaning |
|---|---|---|---|
| `id` | text up to 100 | yes | Unique in the panel. |
| `label` | text up to 100 | yes | Text beside it. |
| `value` | text up to 10000 |  | Starting text. |

**`list`** — Rows to choose from. The value is the id of the row.

| Field | Value | Required | Meaning |
|---|---|---|---|
| `id` | text up to 100 | yes | Unique in the panel. |
| `rows` | list, up to 500 | yes | Rows: {"id", "text"}. |

**`table`** — A table to read.

| Field | Value | Required | Meaning |
|---|---|---|---|
| `columns` | list of texts | yes | Column titles. |
| `rows` | list | yes | Rows, each a list of texts. Up to 500. |

**`switch`** — An on/off switch. The value is true or false.

| Field | Value | Required | Meaning |
|---|---|---|---|
| `id` | text up to 100 | yes | Unique in the panel. |
| `label` | text up to 100 | yes | Text beside it. |
| `on` | `true` / `false` |  | Starting state. |

**`slider`** — A number. The value comes when the user lets it go.

| Field | Value | Required | Meaning |
|---|---|---|---|
| `id` | text up to 100 | yes | Unique in the panel. |
| `label` | text up to 100 | yes | Text beside it. |
| `min` | number |  | 0 by default. |
| `max` | number |  | 100 by default. |
| `value` | number |  | Starting number. |
<!-- format:end -->
