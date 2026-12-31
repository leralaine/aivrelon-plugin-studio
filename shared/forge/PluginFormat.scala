package forge

/** What a value in plugin.json, an action or a panel may be. */
enum FieldKind:
  case Text(
    max: Int = 4000,
    pattern: Option[String] = None,
    values: Vector[String] = Vector.empty,
    empty: Boolean = false
  )
  case Number, Flag, AnyId
  case Texts(values: Vector[String] = Vector.empty, max: Int = PluginFormat.maxItems)
  case Objects(shape: PluginShape, max: Int = PluginFormat.maxItems)

  /** One object in curly brackets, not a list of them. */
  case Single(shape: PluginShape)
  case Rows

case class PluginField(name: String, kind: FieldKind, required: Boolean, en: String, ru: String)
case class PluginShape(name: String, en: String, ru: String, fields: Vector[PluginField]):
  val keys: Vector[String] = fields.map(_.name)

/** The one description of the plugin format. The checks take their field names from here; the schema, the rules for AI
  * and the reference are written from it, and tests compare them, so they cannot drift apart.
  */
object PluginFormat:
  import FieldKind.*

  /** The number of the rules in this file. */
  val api: Int = aivrelon.plugin.Api.major

  /** The longest list in plugin.json: commands, snippets, themes. */
  val maxItems: Int = 200
  private def need(name: String, kind: FieldKind, en: String, ru: String) = PluginField(name, kind, true, en, ru)
  private def may(name: String, kind: FieldKind, en: String, ru: String) = PluginField(name, kind, false, en, ru)
  val idPattern = "[a-z0-9]([a-z0-9-]{0,62}[a-z0-9])?"
  val versionPattern = "\\d{1,6}\\.\\d{1,6}\\.\\d{1,6}"
  private val id = Text(pattern = Some(idPattern))
  private val colour = Text(pattern = Some("#[0-9a-fA-F]{6}"))

  val places: Vector[String] = Vector("editor-menu", "toolbar", "sidebar", "ai-panel", "search")
  val passive: Vector[String] = Vector("opened", "changed", "saved", "selection")
  val placeholders: Vector[(String, String, String)] = Vector(
    ("selection", "the selected text", "выделенный текст"),
    (
      "file",
      "the open file; a full path in \"run\", a path inside the project elsewhere",
      "открытый файл: полный путь в `run`, путь внутри проекта в остальных случаях"
    ),
    ("fileName", "the name of the open file", "имя открытого файла"),
    ("language", "the language of the open file", "язык открытого файла"),
    (
      "project",
      "the project folder; a full path in \"run\", its name elsewhere",
      "папка проекта: полный путь в `run`, имя в остальных случаях"
    ),
    ("input:Question", "asks the user this question first", "сначала задаёт пользователю этот вопрос")
  )

  val command: PluginShape = PluginShape(
    "commands",
    "A command. It has exactly one of ask, insert and run; with \"main\" or \"jar\" it may have none, then the script receives the event \"command\" and the class its onCommand.",
    "Команда. В ней ровно одно из `ask`, `insert` и `run`. Если у плагина есть `main` или `jar`, можно не писать ни одного: тогда скрипт получит событие `command`, а класс — вызов `onCommand`.",
    Vector(
      need(
        "id",
        id,
        "Unique in this plugin. Lowercase Latin letters, digits and hyphens.",
        "Имя команды внутри плагина: строчные латинские буквы, цифры и дефис."
      ),
      need("title", Text(60), "What the user sees.", "Название, которое видит пользователь."),
      may(
        "show",
        Texts(places),
        "Where the command appears. Without it, only in search.",
        "Где показать команду. Если не указано, она видна только в поиске."
      ),
      may(
        "shortcut",
        Text(),
        "Keys joined with +, including Shortcut, Ctrl or Alt: \"Shortcut+Shift+E\". Shortcut is Command on Mac and Ctrl on Windows.",
        "Клавиши через +, среди них Shortcut, Ctrl или Alt: `Shortcut+Shift+E`. Shortcut — это Command на Mac и Ctrl на Windows."
      ),
      may(
        "ask",
        Text(20000),
        "Text to send to the user's AI. Placeholders work.",
        "Запрос к ИИ пользователя. Работают подстановки."
      ),
      may(
        "insert",
        Text(20000),
        "Text that replaces the selection. Placeholders work.",
        "Текст, который встанет на место выделенного. Работают подстановки."
      ),
      may(
        "run",
        Texts(),
        "A program and its arguments, one per item, without a shell. Placeholders work in arguments only.",
        "Программа и её аргументы, каждый отдельно. Подстановки работают только в аргументах."
      )
    )
  )

  val snippetField: PluginShape = PluginShape(
    "fields",
    "A place to fill in.",
    "Место для ввода.",
    Vector(
      need("name", Text(60, Some("[A-Za-z_][A-Za-z0-9_]*")), "The name between the $ signs.", "Имя между знаками $."),
      may("value", Text(1000, empty = true), "Text that stands there first.", "Что стоит там сначала.")
    )
  )

  val snippet: PluginShape = PluginShape(
    "snippets",
    "A piece of code inserted by typing the start of its name and pressing Ctrl+Space.",
    "Шаблон кода. Вставляется, если набрать начало его имени и нажать Ctrl+Space.",
    Vector(
      need(
        "name",
        Text(60),
        "The name to type. Use letters and digits only.",
        "Имя, которое набирают. Лучше только буквы и цифры."
      ),
      may(
        "languages",
        Texts(Language.values.map(_.title).toVector),
        "Languages where it is offered. Without it, all.",
        "Для каких языков предлагать. Если не указано, для всех."
      ),
      need(
        "text",
        Text(20000),
        "The code. Placeholders do not work here. With fields, $NAME$ marks the place of a field and $END$ the last place of the cursor.",
        "Сам код. Подстановки здесь не работают. Если есть `fields`, `$NAME$` отмечает место для ввода, а `$END$` — где в конце встанет курсор."
      ),
      may(
        "fields",
        Objects(snippetField, 30),
        "Places to fill in. Tab goes to the next one, the same name is filled in everywhere at once.",
        "Места для ввода. Tab переходит к следующему, одинаковые имена заполняются вместе."
      ),
      may("description", Text(300), "Shown in the list beside the name.", "Пояснение в списке рядом с именем.")
    )
  )

  val theme: PluginShape = PluginShape(
    "themes",
    "A colour theme. Contrast of text to background must be at least 4.5, of accent to codeBackground at least 3.",
    "Цветовая тема. Контраст текста с фоном не меньше 4.5, акцента с фоном кода не меньше 3.",
    Vector(
      need("id", Text(), "Unique in this plugin.", "Имя темы внутри плагина."),
      need("name", Text(), "What the user sees.", "Название, которое видит пользователь."),
      need("base", Text(values = Vector("dark", "light")), "The kind of theme.", "Тёмная или светлая."),
      need("background", colour, "Window background, #RRGGBB.", "Фон окна, `#RRGGBB`."),
      need("panel", colour, "Panels.", "Фон панелей."),
      need("text", colour, "Main text.", "Основной текст."),
      need("muted", colour, "Secondary text.", "Второстепенный текст."),
      need("accent", colour, "Buttons and highlights.", "Кнопки и выделение."),
      need("codeBackground", colour, "Editor background.", "Фон редактора."),
      may(
        "codeText",
        colour,
        "Ordinary code. The colours of the code are chosen by aivrelon when they are missing.",
        "Обычный код. Если цвета кода не указать, aivrelon подберёт их сама."
      ),
      may("keyword", colour, "Keywords.", "Ключевые слова."),
      may("string", colour, "Strings.", "Строки."),
      may("number", colour, "Numbers.", "Числа."),
      may("comment", colour, "Comments.", "Комментарии."),
      may("type", colour, "Names of types.", "Имена типов."),
      may("call", colour, "Calls of functions.", "Вызовы функций.")
    )
  )

  /** Where the plugin comes from and how aivrelon builds it. See specs/aivrelon-24. */
  val source: PluginShape = PluginShape(
    "source",
    "Where the plugin comes from and how it is built.",
    "Откуда берётся плагин и как его собрать.",
    Vector(
      need(
        "repository",
        Text(200, pattern = Some("https://github\\.com/[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+/?")),
        "GitHub address of the repository, for example \"https://github.com/owner/aivrelon-plugin-name\".",
        "Адрес репозитория на GitHub, например `https://github.com/владелец/aivrelon-plugin-имя`."
      ),
      need(
        "ref",
        Text(200),
        "A tag, a branch or a commit. Use a tag for releases, for example \"v1.2.0\".",
        "Тег, ветка или коммит. Для релиза используйте тег, например `v1.2.0`."
      ),
      need(
        "build",
        Text(20, values = Vector("none", "javac")),
        "\"none\": nothing to build. \"javac\": the Java files in \"src\" are built into the jar named by \"jar\".",
        "`none`: ничего не собирать. `javac`: Java-файлы из `src` собираются в jar, название которого указано в `jar`."
      ),
      may(
        "platforms",
        Texts(Vector("mac", "windows", "linux"), 3),
        "Systems the plugin works on. Left out means all of them.",
        "Системы, на которых работает плагин. Если не указано, подходят все."
      )
    )
  )

  val manifest: PluginShape = PluginShape(
    "plugin.json",
    "The plugin itself.",
    "Сам плагин.",
    Vector(
      may(
        "$schema",
        Text(),
        "Lets editors check the file while you type: \"./plugin.schema.json\".",
        "Помогает редакторам проверять файл при наборе: `./plugin.schema.json`."
      ),
      need(
        "id",
        id,
        "Unique name. Lowercase Latin letters, digits and hyphens, up to 64.",
        "Уникальное имя: строчные латинские буквы, цифры и дефис, до 64 знаков."
      ),
      need("name", Text(60), "What the user sees.", "Название, которое видит пользователь."),
      need("version", Text(pattern = Some(versionPattern)), "Three numbers: \"1.0.0\".", "Три числа: `1.0.0`."),
      need("api", Number, s"Always ${api}.", s"Всегда `${api}`."),
      may(
        "description",
        Text(300),
        "One sentence about what the plugin does.",
        "Одно предложение о том, что делает плагин."
      ),
      may("author", Text(80), "Who made it.", "Кто его сделал."),
      may("commands", Objects(command), "Buttons, menu items and shortcuts.", "Кнопки, пункты меню и клавиши."),
      may("snippets", Objects(snippet), "Pieces of code.", "Шаблоны кода."),
      may("themes", Objects(theme), "Colour themes.", "Цветовые темы."),
      may("main", Text(), "Script file in the plugin folder.", "Файл скрипта в папке плагина."),
      may(
        "runtime",
        Texts(),
        "Program that runs \"main\". Needed for files other than .py, .js, .mjs, .cjs, .rb and .sh.",
        "Программа, которая запускает `main`. Нужна для файлов, кроме `.py`, `.js`, `.mjs`, `.cjs`, `.rb` и `.sh`."
      ),
      may("events", Texts(passive), "What the script wants to hear about.", "О чём сообщать скрипту."),
      may(
        "permissions",
        Texts(PluginPermission.values.map(_.key).toVector),
        "What the script may do through aivrelon. Simple commands need none.",
        "Что скрипт может делать через aivrelon. Простым командам указывать не нужно."
      ),
      may(
        "icon",
        Text(),
        "Picture for the buttons, PNG or JPG in the plugin folder.",
        "Картинка для кнопок, PNG или JPG в папке плагина."
      ),
      may(
        "jar",
        Text(pattern =
          Some(
            "(?![sS][rR][cC]/)(?!(.*/)?\\.\\.?/)[^/\\\\:*?\"<>|\\x00-\\x1f]([^\\\\:*?\"<>|\\x00-\\x1f]*[^/\\\\:*?\"<>|\\x00-\\x1f])?\\.[jJ][aA][rR]"
          )
        ),
        "Full access: the jar with the plugin. With Java files in \"src\" aivrelon builds it by itself.",
        "Полный доступ: jar с плагином. Если в папке `src` есть файлы Java, aivrelon соберёт его сама."
      ),
      may(
        "class",
        Text(),
        "Full access: the class that implements aivrelon.plugin.Plugin, for example \"example.MyPlugin\".",
        "Полный доступ: класс, который реализует `aivrelon.plugin.Plugin`, например `example.MyPlugin`."
      ),
      may(
        "thread",
        Text(20, values = Vector("window", "background")),
        "Full access: \"background\" runs the code of the plugin on a thread of its own, so the window never waits for it; what it asks of the window runs on the window's thread. \"window\", as before, runs it on the thread of the window.",
        "Полный доступ: `background` запускает код плагина в его собственном потоке, и окно никогда его не ждёт; то, что он просит у окна, выполняется в потоке окна. `window`, как раньше, запускает его в потоке окна."
      ),
      may(
        "source",
        Single(source),
        "Where the plugin comes from, to install it from a repository.",
        "Откуда берётся плагин, чтобы ставить его из репозитория."
      )
    )
  )

  private val listRow = PluginShape(
    "rows",
    "A row.",
    "Строка списка.",
    Vector(
      need(
        "id",
        Text(1000),
        "Comes back as the value when the row is chosen.",
        "Придёт скрипту, когда строку выберут."
      ),
      need("text", Text(1000), "What the user sees.", "Что видит пользователь.")
    )
  )
  private val control = need("id", Text(100), "Unique in the panel.", "Имя внутри панели, без повторов.")
  private val caption = need("label", Text(100), "Text beside it.", "Подпись.")
  private def item(name: String, en: String, ru: String)(fields: PluginField*) =
    PluginShape(name, en, ru, need("type", Text(values = Vector(name)), s"\"$name\"", s"`$name`") +: fields.toVector)

  /** What a panel is made of. */
  val items: Vector[PluginShape] = Vector(
    item("text", "Text.", "Текст.")(
      need("text", Text(10000), "The text.", "Сам текст."),
      may(
        "style",
        Text(values = Vector("normal", "title", "muted", "code", "warning")),
        "How it looks.",
        "Как он выглядит."
      )
    ),
    item("button", "A button. Its event has no value.", "Кнопка. Приходит без `value`.")(
      control,
      need("text", Text(100), "Its title.", "Надпись."),
      may("primary", Flag, "The main button of the panel.", "Главная кнопка панели.")
    ),
    item(
      "field",
      "A line of text. Its value comes after Enter, and in \"values\" with every other event.",
      "Поле ввода. Значение приходит после Enter, а в `values` — с любым событием панели."
    )(control, caption, may("value", Text(10000), "Starting text.", "Начальный текст.")),
    item(
      "list",
      "Rows to choose from. The value is the id of the row.",
      "Список. В `value` придёт `id` выбранной строки."
    )(control, need("rows", Objects(listRow, 500), "Rows: {\"id\", \"text\"}.", "Строки: `{\"id\", \"text\"}`.")),
    item("table", "A table to read.", "Таблица для чтения.")(
      need("columns", Texts(max = 20), "Column titles.", "Названия столбцов."),
      need("rows", Rows, "Rows, each a list of texts. Up to 500.", "Строки, каждая — список текстов. До 500.")
    ),
    item(
      "switch",
      "An on/off switch. The value is true or false.",
      "Переключатель. В `value` придёт `true` или `false`."
    )(control, caption, may("on", Flag, "Starting state.", "Начальное состояние.")),
    item(
      "slider",
      "A number. The value comes when the user lets it go.",
      "Ползунок. Значение приходит, когда его отпустят."
    )(
      control,
      caption,
      may("min", Number, "0 by default.", "По умолчанию 0."),
      may("max", Number, "100 by default.", "По умолчанию 100."),
      may("value", Number, "Starting number.", "Начальное число.")
    )
  )

  private val reply = may(
    "id",
    AnyId,
    "Any id. The result comes back in the event \"answer\" with the same id.",
    "Любое имя. Результат придёт в событии `answer` с этим же `id`."
  )
  private def action(name: String, permission: Option[PluginPermission], en: String, ru: String)(fields: PluginField*) =
    (
      PluginShape(name, en, ru, need("do", Text(values = Vector(name)), s"\"$name\"", s"`$name`") +: fields.toVector),
      permission
    )

  /** What a script may print, with the permission it needs. */
  val actions: Vector[(PluginShape, Option[PluginPermission])] = Vector(
    action(
      "done",
      None,
      "Ends every event. The next event comes only after it.",
      "Заканчивает каждое событие. Следующее придёт только после него."
    )(),
    action("message", None, "Shows a line at the bottom of the window.", "Показывает строку внизу окна.")(
      need("text", Text(300), "The text.", "Текст."),
      reply
    ),
    action(
      "panel",
      None,
      "Shows or replaces the plugin's panel. An empty \"items\" removes it.",
      "Показывает или обновляет панель плагина. Пустой `items` убирает её."
    )(
      may("title", Text(60), "Needed when there are items.", "Нужно, если `items` не пустой."),
      need("items", Rows, "What the panel is made of, see below.", "Из чего состоит панель, см. ниже."),
      may(
        "show",
        Flag,
        "Brings the panel forward; works only as an answer to the user.",
        "Открывает панель. Работает только в ответ на действие пользователя."
      ),
      reply
    ),
    action(
      "files",
      Some(PluginPermission.ReadFiles),
      "Answers with the files of the project.",
      "Возвращает список файлов проекта."
    )(reply),
    action(
      "read",
      Some(PluginPermission.ReadFiles),
      "Answers with the text of a project file.",
      "Возвращает текст файла проекта."
    )(need("file", Text(), "Path inside the project.", "Путь внутри проекта."), reply),
    action("open", Some(PluginPermission.ReadFiles), "Opens a file in the editor.", "Открывает файл в редакторе.")(
      need("file", Text(), "Path inside the project.", "Путь внутри проекта."),
      may("line", Number, "Line to go to, from 1.", "К какой строке перейти, считая с 1."),
      reply
    ),
    action(
      "edit",
      Some(PluginPermission.WriteFiles),
      "Changes the open file. Give either text with version, or selection. The user can undo it.",
      "Меняет открытый файл. Нужно либо `text` вместе с `version`, либо `selection`. Правку можно отменить."
    )(
      may("text", Text(1024 * 1024), "New text of the whole file.", "Новый текст всего файла."),
      may(
        "version",
        Number,
        "The version from the event that the text was made from.",
        "`version` из события, по которому сделан текст."
      ),
      may("selection", Text(1024 * 1024), "Text instead of the selected part.", "Текст вместо выделенного."),
      may("file", Text(), "Refuses the edit when another file is open.", "Не менять, если открыт другой файл."),
      reply
    ),
    action(
      "run",
      Some(PluginPermission.Run),
      "Starts a program in the project folder and shows its output to the person in Services. The answer only says that it started: the output never comes back to the script. A script that needs the output starts the program itself.",
      "Запускает программу в папке проекта и показывает её вывод человеку в Services. Ответ говорит только, что она запущена: вывод в скрипт не возвращается. Если вывод нужен скрипту, он запускает программу сам."
    )(need("command", Texts(), "The program and its arguments.", "Программа и её аргументы."), reply),
    action(
      "ask",
      Some(PluginPermission.Ai),
      "Asks the user's AI. One question at a time, up to five after each action of the user.",
      "Спрашивает ИИ пользователя. По одному вопросу, до пяти после каждого действия пользователя."
    )(
      need("text", Text(200000), "The question.", "Вопрос."),
      need("id", AnyId, "The answer comes back with it.", "С ним вернётся ответ.")
    )
  )

  /** Events and the fields that only they have. */
  val events: Vector[(String, String, String)] = Vector(
    ("start", "The script has started.", "Скрипт запущен."),
    (
      "command",
      "A command of the plugin was chosen: \"command\" is its id.",
      "Выбрана команда плагина: в `command` её `id`."
    ),
    (
      "panel",
      "A control was used: \"control\" is its id, \"value\" its value, \"values\" the values of all controls.",
      "Использован элемент панели: в `control` его `id`, в `value` значение, в `values` значения всех элементов."
    ),
    (
      "answer",
      "The result of an action with an id: \"id\", \"ok\", then \"value\" or \"error\".",
      "Результат действия с `id`: поля `id`, `ok` и `value` либо `error`."
    ),
    ("opened", "Another file was opened.", "Открыт другой файл."),
    ("changed", "The text changed and typing paused.", "Текст изменился, и набор остановился."),
    ("saved", "The file was saved.", "Файл сохранён."),
    ("selection", "Another part is selected.", "Выделено другое место.")
  )
  val state: Vector[(String, Boolean, String, String)] = Vector(
    ("event", false, "What happened.", "Что произошло."),
    ("api", false, s"${api}.", s"Номер правил, сейчас ${api}."),
    (
      "file",
      false,
      "The open file, path inside the project. Missing when nothing is open.",
      "Открытый файл, путь внутри проекта. Нет поля, если ничего не открыто."
    ),
    ("language", false, "Its language.", "Его язык."),
    ("version", false, "Grows with every change of the text.", "Растёт с каждым изменением текста."),
    ("text", true, "The whole text.", "Весь текст."),
    ("selection", true, "The selected text or \"\".", "Выделенный текст или пустая строка."),
    ("line", true, "Line of the cursor, from 1.", "Строка курсора, считая с 1."),
    (
      "column",
      true,
      "Place of the cursor in its line, from 1. With \"line\" it says which word the cursor is on.",
      "Место курсора в строке, считая с 1. Вместе с `line` показывает, на каком слове стоит курсор."
    ),
    (
      "project",
      true,
      "Full path of the project folder. Missing without a project.",
      "Полный путь папки проекта. Нет поля, если проект не открыт."
    )
  )

  def item(name: String): PluginShape = items.find(_.name == name).get
