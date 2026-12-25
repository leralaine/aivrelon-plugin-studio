# aivrelon-10 в Plugin Studio: что сделано

В списке всегда видны ChatGPT, Kimi и Claude, а кнопкой **+** добавляется любой сервер с протоколом OpenAI. Спецификация и подробный список — в `aivrelon-mac`, папка `specs/aivrelon-10`.

- `Ai.scala`: кто отвечает, адреса известных серверов, хранение ключей в системе.
- `AiDialog.scala`: окно «Your own AI».

Проверка настоящего хранилища ключей: `AIVRELON_REAL_KEYS=1`, набор `studio.AiTest`. На GitHub она идёт в Windows при каждой сборке.
