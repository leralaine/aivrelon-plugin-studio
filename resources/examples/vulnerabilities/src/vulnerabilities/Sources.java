package vulnerabilities;

import java.io.IOException;
import java.net.URI;
import java.net.URLEncoder;
import java.net.http.*;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.*;
import java.util.regex.*;

/** The open databases: OSV.dev for vulnerabilities, the repositories of each language for new versions.
  * Only names and versions of libraries are sent.
  */
public final class Sources {
    private final HttpClient client = HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(20)).followRedirects(HttpClient.Redirect.NORMAL).build();
    private final Map<String, Map<String, Object>> details = new HashMap<>();

    private static String address(String key, String usual) {
        return System.getProperty("aivrelon.vulnerabilities." + key, usual);
    }

    private String fetch(HttpRequest.Builder request) throws IOException, InterruptedException {
        HttpResponse<String> answer = client.send(request.timeout(Duration.ofSeconds(60))
                .header("User-Agent", "aivrelon-vulnerabilities/1.0").build(), HttpResponse.BodyHandlers.ofString());
        if (answer.statusCode() == 404) return null;
        if (answer.statusCode() != 200) throw new IOException(answer.uri().getHost() + " answered " + answer.statusCode());
        return answer.body();
    }

    private String get(String url) throws IOException, InterruptedException {
        return fetch(HttpRequest.newBuilder(URI.create(url)));
    }

    private Map<String, Object> vulnerability(String id) throws IOException, InterruptedException {
        Map<String, Object> known = details.get(id);
        if (known == null) {
            String body = get(address("osv", "https://api.osv.dev") + "/v1/vulns/" + URLEncoder.encode(id, StandardCharsets.UTF_8));
            known = body == null ? Map.of() : Json.map(Json.parse(body));
            details.put(id, known);
        }
        return known;
    }

    /** What OSV knows against these libraries. */
    public List<Model.Finding> vulnerabilities(List<Model.Dep> dependencies) throws IOException, InterruptedException {
        List<Model.Finding> found = new ArrayList<>();
        for (int from = 0; from < dependencies.size(); from += 500) {
            List<Model.Dep> part = dependencies.subList(from, Math.min(from + 500, dependencies.size()));
            StringBuilder body = new StringBuilder("{\"queries\":[");
            for (int i = 0; i < part.size(); i++) {
                Model.Dep dep = part.get(i);
                if (i > 0) body.append(',');
                body.append("{\"package\":{\"ecosystem\":").append(Json.quote(dep.ecosystem())).append(",\"name\":").append(Json.quote(dep.name()))
                        .append("},\"version\":").append(Json.quote(dep.version().replaceFirst("^v", ""))).append('}');
            }
            String answer = fetch(HttpRequest.newBuilder(URI.create(address("osv", "https://api.osv.dev") + "/v1/querybatch"))
                    .header("Content-Type", "application/json").POST(HttpRequest.BodyPublishers.ofString(body.append("]}").toString())));
            if (answer == null) throw new IOException("osv.dev has no answer");
            List<?> results = Json.list(Json.map(Json.parse(answer)).get("results"));
            for (int i = 0; i < part.size() && i < results.size(); i++) {
                Model.Dep dep = part.get(i);
                List<String> ids = new ArrayList<>();
                List<String> words = new ArrayList<>();
                String fixed = null, worst = "";
                for (Object each : Json.list(Json.map(results.get(i)).get("vulns"))) {
                    Map<String, Object> full = vulnerability(Json.text(Json.map(each).get("id")));
                    if (full.containsKey("withdrawn")) continue;
                    String id = Json.text(full.get("id"));
                    for (Object alias : Json.list(full.get("aliases")))
                        if (Json.text(alias).startsWith("CVE-")) id = Json.text(alias);
                    ids.add(id);
                    words.add(Json.text(full.get("summary")));
                    String severity = Json.text(Json.map(full.get("database_specific")).get("severity"));
                    if (weight(severity) > weight(worst)) worst = severity;
                    String repair = fixedIn(full, dep);
                    if (repair != null && (fixed == null || Versions.compare(repair, fixed) > 0)) fixed = repair;
                }
                if (!ids.isEmpty()) found.add(new Model.Finding(dep, ids, words.stream().filter(w -> !w.isEmpty()).findFirst().orElse(""), worst, fixed));
            }
        }
        found.sort(Comparator.<Model.Finding>comparingInt(f -> -weight(f.severity())).thenComparing(f -> f.dependency().name()));
        return found;
    }

    private static int weight(String severity) {
        return switch (severity) {
            case "CRITICAL" -> 4;
            case "HIGH" -> 3;
            case "MODERATE", "MEDIUM" -> 2;
            case "LOW" -> 1;
            default -> 0;
        };
    }

    /** The first version without the hole that is above the one in use, or null when there is none yet. */
    public static String fixedIn(Map<String, Object> vulnerability, Model.Dep dependency) {
        String best = null;
        for (Object each : Json.list(vulnerability.get("affected"))) {
            Map<String, Object> affected = Json.map(each);
            String name = Json.text(Json.map(affected.get("package")).get("name"));
            if (!(dependency.ecosystem().equals("PyPI") ? Python.plain(name) : name).equalsIgnoreCase(dependency.name())) continue;
            for (Object range : Json.list(affected.get("ranges"))) {
                if (Json.text(Json.map(range).get("type")).equals("GIT")) continue;
                String since = null;
                for (Object event : Json.list(Json.map(range).get("events"))) {
                    Map<String, Object> one = Json.map(event);
                    if (one.containsKey("introduced")) since = Json.text(one.get("introduced"));
                    String fixed = Json.text(one.get("fixed"));
                    boolean inside = since != null && (since.equals("0") || Versions.compare(dependency.version(), since) >= 0);
                    if (!fixed.isEmpty() && inside && Versions.compare(dependency.version(), fixed) < 0
                            && (best == null || Versions.compare(fixed, best) < 0)) best = fixed;
                    if (!fixed.isEmpty()) since = null;
                }
            }
        }
        return best;
    }

    /** The newest stable version in the repository of the language, or null when it is not there. */
    public String latest(String ecosystem, String name, String current) throws IOException, InterruptedException {
        switch (ecosystem) {
            case "Maven" -> {
                String[] parts = name.split(":");
                if (parts.length != 2) return null;
                String body = get(address("maven", "https://repo1.maven.org/maven2") + "/" + parts[0].replace('.', '/') + "/" + parts[1] + "/maven-metadata.xml");
                if (body == null) return null;
                List<String> versions = new ArrayList<>();
                Matcher matcher = Pattern.compile("<version>([^<]+)</version>").matcher(body);
                while (matcher.find()) versions.add(matcher.group(1).trim());
                return Versions.latest(versions, current);
            }
            case "npm" -> {
                String body = fetch(HttpRequest.newBuilder(URI.create(address("npm", "https://registry.npmjs.org") + "/" + name.replace("/", "%2F")))
                        .header("Accept", "application/vnd.npm.install-v1+json"));
                if (body == null) return null;
                String tag = Json.text(Json.map(Json.map(Json.parse(body)).get("dist-tags")).get("latest"));
                return tag.isEmpty() ? null : tag;
            }
            case "PyPI" -> {
                String body = get(address("pypi", "https://pypi.org") + "/pypi/" + URLEncoder.encode(name, StandardCharsets.UTF_8) + "/json");
                if (body == null) return null;
                String version = Json.text(Json.map(Json.map(Json.parse(body)).get("info")).get("version"));
                return version.isEmpty() ? null : version;
            }
            case "Go" -> {
                // The proxy writes a capital letter as "!" and the small one.
                String module = Pattern.compile("[A-Z]").matcher(name).replaceAll(found -> "!" + found.group().toLowerCase(Locale.ROOT));
                String body = get(address("go", "https://proxy.golang.org") + "/" + module + "/@latest");
                if (body == null) return null;
                String version = Json.text(Json.map(Json.parse(body)).get("Version")).replaceFirst("^v", "");
                return version.isEmpty() ? null : version;
            }
            case "NuGet" -> {
                // The flat container lists every version of a package; its id is asked in small letters.
                String body = get(address("nuget", "https://api.nuget.org") + "/v3-flatcontainer/"
                        + URLEncoder.encode(name.toLowerCase(Locale.ROOT), StandardCharsets.UTF_8) + "/index.json");
                if (body == null) return null;
                List<String> versions = new ArrayList<>();
                for (Object each : Json.list(Json.map(Json.parse(body)).get("versions"))) versions.add(Json.text(each));
                return Versions.latest(versions, current);
            }
            case "crates.io" -> {
                String body = get(address("crates", "https://crates.io") + "/api/v1/crates/" + URLEncoder.encode(name, StandardCharsets.UTF_8));
                if (body == null) return null;
                String version = Json.text(Json.map(Json.map(Json.parse(body)).get("crate")).get("max_stable_version"));
                return version.isEmpty() ? null : version;
            }
            default -> {
                return null;
            }
        }
    }
}
