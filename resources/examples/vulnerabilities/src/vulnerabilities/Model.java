package vulnerabilities;

import java.util.List;

/** What the parts of the plugin tell each other. */
public final class Model {
    /** One library of the tree. `through` names the direct one that brought it, or "" for a direct one. */
    public record Dep(String ecosystem, String name, String version, String through) {
        public boolean direct() { return through.isEmpty(); }
    }

    /** A library with known holes. `fixed` is null while there is no version without them. */
    public record Finding(Dep dependency, List<String> ids, String summary, String severity, String fixed) { }

    /** One change of a version. A transitive one forces the version on a library that another one brought. */
    public record Change(String name, String from, String to, boolean direct) {
        @Override
        public String toString() {
            return name + " " + from + " → " + to + (direct ? "" : " (forced)");
        }
    }
}
