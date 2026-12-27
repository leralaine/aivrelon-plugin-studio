package vulnerabilities;

import java.util.*;
import java.util.regex.*;

/** Order of version numbers, close to what Maven, npm and pip do for the usual ones. */
public final class Versions {
    private static final Pattern PART = Pattern.compile("\\d+|[a-zA-Z]+");
    private static final Pattern EARLY = Pattern.compile("(?i)(alpha|beta|snapshot|preview|nightly|canary|(^|[.\\-_])(a|b|m|rc|cr|dev|pre|ea)[.\\-_]?\\d*($|[.\\-_+]))|\\d(a|b|rc)\\d+");

    public static boolean stable(String version) {
        return !EARLY.matcher(version).find();
    }

    private static int rank(String word) {
        return switch (word.toLowerCase(Locale.ROOT)) {
            case "dev" -> -7;
            case "alpha", "a" -> -6;
            case "beta", "b" -> -5;
            case "m", "milestone", "pre", "preview", "ea" -> -4;
            case "rc", "cr" -> -3;
            case "snapshot" -> -2;
            case "ga", "final", "release" -> 0;
            default -> 1;
        };
    }

    private static List<String> parts(String version) {
        String clean = version.startsWith("v") ? version.substring(1) : version;
        int build = clean.indexOf('+');
        if (build >= 0) clean = clean.substring(0, build);
        List<String> found = new ArrayList<>();
        Matcher matcher = PART.matcher(clean);
        while (matcher.find()) found.add(matcher.group());
        return found;
    }

    public static int compare(String left, String right) {
        List<String> a = parts(left), b = parts(right);
        for (int i = 0; i < Math.max(a.size(), b.size()); i++) {
            String x = i < a.size() ? a.get(i) : null, y = i < b.size() ? b.get(i) : null;
            if (x == null && y == null) return 0;
            boolean xn = x != null && Character.isDigit(x.charAt(0)), yn = y != null && Character.isDigit(y.charAt(0));
            int order;
            if (xn && yn) order = new java.math.BigInteger(x).compareTo(new java.math.BigInteger(y));
            else if (xn) order = y == null ? new java.math.BigInteger(x).signum() : 1;
            else if (yn) order = x == null ? -new java.math.BigInteger(y).signum() : -1;
            else order = Integer.compare(x == null ? 0 : rank(x), y == null ? 0 : rank(y));
            if (order == 0 && x != null && y != null && !xn) order = rank(x) == 1 ? x.compareToIgnoreCase(y) : 0;
            if (order != 0) return order < 0 ? -1 : 1;
        }
        return 0;
    }

    private static final Pattern FLAVOUR = Pattern.compile("-[A-Za-z][A-Za-z0-9]*$");

    /** The highest stable one for somebody who has `current`, or null. A flavour like "-jre" or "-android" is kept,
      * and dates that old releases used as versions do not count as higher numbers.
      */
    public static String latest(Collection<String> versions, String current) {
        List<String> found = versions.stream().filter(Versions::stable).filter(v -> dated(current) || !dated(v)).toList();
        Matcher flavour = FLAVOUR.matcher(current);
        if (flavour.find() && stable(current)) {
            List<String> same = found.stream().filter(v -> v.endsWith(flavour.group())).toList();
            if (!same.isEmpty()) found = same;
        }
        return found.stream().max(Versions::compare).orElse(null);
    }

    private static boolean dated(String version) {
        return version.matches("(19|20)\\d{6}.*");
    }
}
