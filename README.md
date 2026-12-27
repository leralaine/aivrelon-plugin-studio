# aivrelon Plugin Studio

Программа, в которой можно сделать плагин для aivrelon: описать идею словами, взять готовый пример или начать почти с нуля. Программировать не обязательно.

## Установка

**Mac** (Apple silicon): откройте `plugin-studio-mac.dmg` и перетащите программу в Applications.
При первом запуске macOS может сказать, что не знает разработчика: откройте **System Settings → Privacy & Security** и нажмите **Open Anyway**.

**Windows**: запустите `plugin-studio-setup.exe` и выберите папку.

**Arch Linux**: `sudo pacman -U aivrelon-plugin-studio-*.pkg.tar.zst`. На других Linux распакуйте архив и запустите `aivrelon-plugin-studio/bin/aivrelon-plugin-studio`. Ключ своего ИИ хранится, если установлен `libsecret`.

Чтобы попробовать плагин, нужна aivrelon с поддержкой плагинов. Чтобы ИИ писал плагины, нужна одна из программ: Codex (ChatGPT), Kimi или Claude Code, в которой вы уже вошли в свой аккаунт. Или свой ИИ: нажмите **+** рядом со списком и укажите адрес сервера с протоколом OpenAI — модель на этом компьютере (Ollama, LM Studio) или сервис в интернете с вашим ключом. Ключ хранится в защищённом хранилище системы.

## Как пользоваться

1. **Опишите плагин** и нажмите **Create with AI**. Программа покажет, что ИИ хочет записать. Без вашего согласия ничего не сохраняется.
2. **Check** проверяет плагин: запускает его скрипт на этом компьютере с пробным файлом и по разу нажимает все кнопки панели. Если что-то сломано, нажмите **Fix with AI**.
3. **Try in aivrelon** открывает плагин в aivrelon. Первый раз она спросит согласие, дальше обновляет плагин после каждого сохранения.
4. **Pack…** собирает один файл `.aivplugin`, который можно отправить другому человеку.

**Port a JetBrains plugin** на первой странице переносит плагин IntelliJ IDEA из его исходного кода. Сначала видно, что перенесётся и какие файлы получит ИИ. Подробно — в `aivrelon-mac`, глава `docs/plugins/5-from-jetbrains.md`.

Плагины лежат в папке `aivrelon-plugins` в вашей домашней папке. Правка от ИИ отменяется кнопкой **Undo AI change**.

**Что уходит ИИ:** ваш запрос, файлы этого плагина (без скрытых) и результат последней проверки. При переносе плагина JetBrains — ещё файлы его исходного кода, они названы в списке перед отправкой. Другие файлы Studio не отправляет, писать вне папки плагина ИИ не может.

## Для разработки

- Mac: `./build.sh` собирает программу и установщик, `./build.sh run` запускает без сборки.
- Windows: `build.cmd` и `build.cmd run`.
- Linux: `./build-linux.sh` и `./build-linux.sh run`.
- Формат плагинов, проверка, оформление и примеры копируются из репозитория `aivrelon-mac`: `./sync.sh`. Папки `shared`, `resources/kit` и `resources/examples` здесь не правят. `./sync.sh --check` показывает расхождения.
- Проверка с настоящим ИИ, тратит один запрос: `AIVRELON_REAL_AI=ChatGPT` перед запуском тестов.

Ветки и коммиты названы как в aivrelon: ветка `aivrelon-<номер фичи>`, коммит `aivrelon-1: What was done`, только на английском. Спецификация плагинов лежит в `aivrelon-mac`, папка `specs/aivrelon-1`, а сделанное здесь — в [specs/aivrelon-1/done.md](specs/aivrelon-1/done.md).

## License and contributing

aivrelon Plugin Studio is licensed under the [Apache License 2.0](LICENSE). How to report a problem or send a change:
[CONTRIBUTING.md](CONTRIBUTING.md). Files in `shared/` come from [aivrelon](https://github.com/leralaine/aivrelon): propose changes to them there.
