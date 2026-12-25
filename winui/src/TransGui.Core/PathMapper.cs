namespace TransGui.Core;

/// <summary>Maps daemon paths to local ones, e.g. /share=\\pch\share.</summary>
public sealed class PathMapper
{
    private readonly List<(string Remote, string Local)> _map = [];

    public PathMapper(string serialized)
    {
        foreach (var line in serialized.Split(['|', '\n', '\r'], StringSplitOptions.RemoveEmptyEntries | StringSplitOptions.TrimEntries))
        {
            var p = line.IndexOf('=');
            if (p > 0 && line[(p + 1)..].Trim() is { Length: > 0 } local) _map.Add((line[..p].Trim(), local));
        }
    }

    public bool IsEmpty => _map.Count == 0;
    public string FirstLocal => _map.Count > 0 ? _map[0].Local : "";

    private static string Fix(string s) => s.Replace('/', '\\');

    private static string WithTrailing(string s) => s.EndsWith('\\') ? s : s + "\\";

    public string? ToLocal(string remote)
    {
        var path = Fix(remote.Trim());
        foreach (var (r, l) in _map)
        {
            var from = Fix(r);
            if (path == from) return Fix(l);
            var prefix = WithTrailing(from);
            if (path.StartsWith(prefix, StringComparison.Ordinal))
                return WithTrailing(Fix(l)) + path[prefix.Length..];
        }
        return null;
    }

    public string? ToRemote(string local)
    {
        foreach (var (r, l) in _map)
        {
            var root = Fix(l);
            var prefix = WithTrailing(root);
            var separator = SeparatorOf(r);
            string result;
            if (local.TrimEnd('\\').Equals(root.TrimEnd('\\'), StringComparison.OrdinalIgnoreCase)) result = r;
            else if (local.StartsWith(prefix, StringComparison.OrdinalIgnoreCase))
                result = (r.EndsWith(separator) ? r : r + separator) + local[prefix.Length..].Replace('\\', separator);
            else continue;
            return result.Length > 1 ? result.TrimEnd(separator) : result;
        }
        return null;
    }

    private static char SeparatorOf(string path)
    {
        var i = path.IndexOfAny(['/', '\\']);
        return i >= 0 ? path[i] : '/';
    }

    public static string Combine(string dir, string name)
    {
        if (dir.Length == 0) return name;
        var d = SeparatorOf(dir);
        return dir.EndsWith(d) ? dir + name : dir + d + name;
    }

    /// <summary>Normalizes a daemon directory: no doubled or trailing separators.</summary>
    public static string Correct(string path) => TrimTrailing(path.Trim().Replace("//", "/"));

    public static string TrimTrailing(string path) =>
        path.Length > 1 && path[^1] is '/' or '\\' ? path[..^1] : path;

    public static string ExcludeInvalidChars(string name)
    {
        foreach (var c in "*?|<>\"~") name = name.Replace(c, '_');
        return name;
    }
}
