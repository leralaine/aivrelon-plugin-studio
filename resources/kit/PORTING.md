# Rules for porting a JetBrains plugin

You get the source code of a plugin for IntelliJ IDEA or another JetBrains IDE. Make an aivrelon plugin that does the same for the person. Rewrite it by the rules for aivrelon plugins: nothing from `com.intellij` or the Kotlin library exists here, and the old code cannot be called.

## How to work

1. Read `plugin.xml` first: it lists the actions, tool windows and other parts. Then read the classes it names.
2. Decide for every part whether it can be done here. Port what can be done completely. Leave out the rest: no empty commands, no buttons that say "not supported".
3. Choose the simplest level for the whole plugin: Simple, then Script, then Full access. Text that is changed by a rule needs a script. A question to an AI or fixed text needs only `plugin.json`. An action that reads and changes text is never a reason for full access, even when the original works with offsets: if it needs whole lines around the selection, find the selection in `text`, and when it is there more than once, change only the selected part.
4. Keep the behaviour: what happens without a selection, with several lines, with empty text, with letters outside Latin. Keep the names of the actions in English as the original has them.
5. In your answer say in plain words what was ported and list by name what was left out and why.
6. If nothing useful can be ported, write no files at all and explain why.

## What becomes what

| JetBrains | aivrelon |
|---|---|
| `AnAction`, `EditorAction`, `actionPerformed` | a command in `plugin.json`; the script receives the event `command` with its id |
| `EditorPopupMenu`, `EditorPopupMenu1` and other groups of the editor menu | `"show": ["editor-menu"]` |
| `MainToolBar`, `NavBarToolBar` | `"show": ["toolbar"]` |
| other groups, Search Everywhere | `"show": ["search"]`, which is also the default |
| `keyboard-shortcut first-keystroke="control alt T"` | `"shortcut": "Shortcut+Alt+T"`; leave it out if aivrelon uses these keys or there are two strokes |
| `update`, `setEnabledAndVisible` | nothing: check in the command and explain with `message` when it cannot work |
| `Document.getText` | `text` of the event |
| `SelectionModel.getSelectedText` | `selection` of the event, `""` when nothing is selected |
| `Document.setText`, `replaceString`, `insertString` in `WriteCommandAction` | the action `edit`: `selection` for the selected part, or the whole `text` with `version` |
| `CaretModel`, `LogicalPosition.line` | `line` of the event, from 1 instead of 0; there is no column and only one cursor |
| `VirtualFile`, `FileEditorManager.openFile`, `OpenFileDescriptor` | `file` of the event, the actions `files`, `read`, `open` |
| `Notification`, `HintManager`, `Messages.showInfoMessage` | the action `message` |
| `Messages.showInputDialog` | `${input:Question}` in a simple command, a `field` in a panel for a script |
| `ToolWindowFactory` with labels, buttons, fields, lists, tables, sliders | the action `panel` |
| a tool window that draws or edits by itself, `StatusBarWidgetFactory` | full access: `addPanel`, `addStatusItem`; Swing is rewritten in JavaFX |
| `DocumentListener`, `FileDocumentManagerListener`, `SelectionListener` | the events `changed`, `saved`, `selection` |
| `GeneralCommandLine`, `ProcessHandler` | `run` in a simple command, or the action `run` |
| `PersistentStateComponent`, `PropertiesComponent` | settings are not kept: use the default values, or fields in the panel |
| messages in a `.properties` bundle | the text itself |

## What cannot be ported

Everything that asks IntelliJ to understand the code: `PsiFile`, `PsiElement`, `ProjectFileIndex`, inspections, intentions, annotators, completion, references, refactorings, parsers and lexers, stub indexes; run configurations, debuggers, facets and project wizards. Do not imitate them with regular expressions: a wrong change of code is worse than no command.

One exception: when an action uses `PsiFile` only to get the text, the file name or the language, the event has them already.

## Rights

Write new code by behaviour, do not translate line by line when it is not needed. Never remove a notice about the author or the licence that the person has to keep: put the name of the original and its licence in a comment at the top of the script or class. JSON has no comments, so with a simple plugin mention the original in `description`.

Never copy a licence key check, a trial period or statistics about the user.
