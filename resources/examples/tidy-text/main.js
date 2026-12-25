// Tidy text: aivrelon sends events as lines of JSON, this script answers with actions.
const send = action => console.log(JSON.stringify(action));

let blank = 1;
let trim = true;
let names = "";
let result = [["Lines", "-"], ["Changed", "-"]];

function panel(show) {
  send({ do: "panel", title: "Tidy text", show, items: [
    { type: "switch", id: "trim", label: "Remove spaces at line ends", on: trim },
    { type: "slider", id: "blank", label: "Empty lines in a row", min: 0, max: 5, value: blank },
    { type: "button", id: "tidy", text: "Tidy this file", primary: true },
    { type: "table", columns: ["Last run", ""], rows: result },
    { type: "text", style: "title", text: "Better name" },
    { type: "field", id: "hint", label: "What is it for? (optional)", value: "" },
    { type: "button", id: "name", text: "Ask AI about the selection" },
    ...(names ? [{ type: "text", style: "code", text: names }] : []),
  ] });
}

function tidy(event) {
  const before = event.text.split("\n");
  const after = [];
  let empty = 0;
  for (const line of before) {
    const clean = trim ? line.trimEnd() : line;
    empty = clean.trim() === "" ? empty + 1 : 0;
    if (empty <= blank) after.push(clean);
  }
  // The last line stays a real line end.
  if (event.text.endsWith("\n") && after.at(-1) !== "") after.push("");
  const text = after.join("\n");
  // The version protects what was typed after this event.
  if (text !== event.text) send({ do: "edit", id: "edit", version: event.version, text });
  result = [["Lines", String(after.length)], ["Changed", text === event.text ? "nothing" : "yes"]];
  send({ do: "message", text: text === event.text ? "already tidy" : "file tidied, Undo brings it back" });
}

function handle(event) {
  if (event.event === "panel") {
    trim = event.values.trim;
    blank = event.values.blank;
  }
  const action = event.command ?? event.control;
  if (action === "tidy") tidy(event);
  if (action === "name") {
    if (!event.selection) names = "Select some code first.";
    else {
      names = "Asking…";
      send({ do: "ask", id: "name", text: `Suggest three short names for this ${event.language} code. ${event.values.hint}\n\n${event.selection}` });
    }
  }
  if (event.event === "answer") {
    if (event.id === "name") names = event.ok ? event.value : event.error;
    if (event.id === "edit" && !event.ok) result = [["Lines", "-"], ["Changed", event.error]];
  }
  panel(action === "options");
}

require("node:readline").createInterface({ input: process.stdin }).on("line", line => {
  handle(JSON.parse(line));
  // Every event ends with "done", then aivrelon sends the next one.
  send({ do: "done" });
});
