package vulnerabilities;

import java.util.*;

/** A small reader and writer of JSON: a plugin has no libraries beside Java's own. */
public final class Json {
    private final String text;
    private int at;

    private Json(String text) { this.text = text; }

    /** Objects become maps, arrays lists, numbers doubles. */
    public static Object parse(String text) {
        Json reader = new Json(text);
        Object found = reader.value(0);
        reader.space();
        if (reader.at != text.length()) throw new IllegalArgumentException("Not JSON");
        return found;
    }

    private void space() {
        while (at < text.length() && Character.isWhitespace(text.charAt(at))) at++;
    }

    private char next() {
        space();
        if (at >= text.length()) throw new IllegalArgumentException("JSON ends too early");
        return text.charAt(at);
    }

    private void expect(char wanted) {
        if (next() != wanted) throw new IllegalArgumentException("Not JSON at " + at);
        at++;
    }

    private Object value(int depth) {
        if (depth > 200) throw new IllegalArgumentException("JSON is nested too deeply");
        char first = next();
        if (first == '{') {
            at++;
            Map<String, Object> map = new LinkedHashMap<>();
            while (next() != '}') {
                String key = string();
                expect(':');
                map.put(key, value(depth + 1));
                if (next() == ',') at++;
            }
            at++;
            return map;
        }
        if (first == '[') {
            at++;
            List<Object> list = new ArrayList<>();
            while (next() != ']') {
                list.add(value(depth + 1));
                if (next() == ',') at++;
            }
            at++;
            return list;
        }
        if (first == '"') return string();
        for (String word : new String[] {"true", "false", "null"}) {
            if (text.startsWith(word, at)) {
                at += word.length();
                return word.equals("null") ? null : Boolean.valueOf(word);
            }
        }
        int from = at;
        while (at < text.length() && "+-.eE0123456789".indexOf(text.charAt(at)) >= 0) at++;
        return Double.valueOf(text.substring(from, at));
    }

    private String string() {
        expect('"');
        StringBuilder found = new StringBuilder();
        while (true) {
            char c = text.charAt(at++);
            if (c == '"') return found.toString();
            if (c != '\\') {
                found.append(c);
                continue;
            }
            char escaped = text.charAt(at++);
            switch (escaped) {
                case 'n' -> found.append('\n');
                case 't' -> found.append('\t');
                case 'r' -> found.append('\r');
                case 'b' -> found.append('\b');
                case 'f' -> found.append('\f');
                case 'u' -> {
                    found.append((char) Integer.parseInt(text.substring(at, at + 4), 16));
                    at += 4;
                }
                default -> found.append(escaped);
            }
        }
    }

    public static String quote(String text) {
        StringBuilder out = new StringBuilder("\"");
        for (char c : text.toCharArray()) {
            if (c == '"' || c == '\\') out.append('\\').append(c);
            else if (c < ' ') out.append(String.format("\\u%04x", (int) c));
            else out.append(c);
        }
        return out.append('"').toString();
    }

    @SuppressWarnings("unchecked")
    public static Map<String, Object> map(Object value) {
        return value instanceof Map ? (Map<String, Object>) value : Map.of();
    }

    public static List<?> list(Object value) {
        return value instanceof List<?> list ? list : List.of();
    }

    public static String text(Object value) {
        return value instanceof String string ? string : "";
    }
}
