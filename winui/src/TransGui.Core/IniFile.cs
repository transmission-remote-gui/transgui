using System.Globalization;
using System.Text;

namespace TransGui.Core;

/// <summary>
/// UTF-8 INI file that keeps section and key order. The layout is compatible with the
/// transgui.ini written by the original application, so existing settings can be imported.
/// </summary>
public sealed class IniFile
{
    private sealed class Section(string name)
    {
        public string Name { get; } = name;
        // A null key marks a comment line that is preserved verbatim.
        public List<(string? Key, string Value)> Entries { get; } = [];

        public int IndexOf(string key) =>
            Entries.FindIndex(e => e.Key is not null && e.Key.Equals(key, StringComparison.OrdinalIgnoreCase));
    }

    private List<Section> _sections = [];

    public string FileName { get; }

    public IniFile(string fileName)
    {
        FileName = fileName;
        Reload();
    }

    public void Reload()
    {
        var sections = new List<Section>();
        if (File.Exists(FileName))
        {
            Section? current = null;
            foreach (var raw in File.ReadLines(FileName, Encoding.UTF8))
            {
                var line = raw.Trim();
                if (line.Length == 0) continue;
                if (line[0] == '[' && line[^1] == ']')
                {
                    var name = line[1..^1];
                    current = sections.Find(s => s.Name.Equals(name, StringComparison.OrdinalIgnoreCase));
                    if (current is null) sections.Add(current = new Section(name));
                    continue;
                }
                if (current is null) continue;
                var p = line.IndexOf('=');
                if (line[0] == ';' || p <= 0) current.Entries.Add((null, line));
                else current.Entries.Add((line[..p].Trim(), line[(p + 1)..].Trim()));
            }
        }
        _sections = sections;
    }

    private Section? Find(string section) =>
        _sections.Find(s => s.Name.Equals(section, StringComparison.OrdinalIgnoreCase));

    public bool SectionExists(string section) => Find(section) is { Entries.Count: > 0 };

    public IReadOnlyList<KeyValuePair<string, string>> ReadSection(string section) =>
        Find(section)?.Entries.Where(e => e.Key is not null)
            .Select(e => KeyValuePair.Create(e.Key!, e.Value)).ToList() ?? [];

    public string ReadString(string section, string key, string defaultValue = "")
    {
        var s = Find(section);
        var i = s?.IndexOf(key) ?? -1;
        if (i < 0) return defaultValue;
        var v = s!.Entries[i].Value;
        // Quoted values keep leading and trailing blanks.
        return v.Length >= 2 && v[0] == '"' && v[^1] == '"' && !v[1..^1].Contains('"') ? v[1..^1] : v;
    }

    public int ReadInt(string section, string key, int defaultValue = 0) =>
        int.TryParse(ReadString(section, key), NumberStyles.Integer, CultureInfo.InvariantCulture, out var v) ? v : defaultValue;

    public double ReadDouble(string section, string key, double defaultValue = 0) =>
        double.TryParse(ReadString(section, key).Replace(',', '.'), NumberStyles.Float, CultureInfo.InvariantCulture, out var v) ? v : defaultValue;

    public bool ReadBool(string section, string key, bool defaultValue = false) =>
        ReadString(section, key) switch
        {
            "" => defaultValue,
            "0" => false,
            var s when s.Equals("false", StringComparison.OrdinalIgnoreCase) => false,
            _ => true
        };

    public void Write(string section, string key, string value)
    {
        // Line breaks would corrupt the file structure or inject keys.
        value = value.Replace("\r", "").Replace("\n", " ");
        if (value.Length > 0 && (char.IsWhiteSpace(value[0]) || char.IsWhiteSpace(value[^1])))
            value = $"\"{value}\"";
        var s = Find(section);
        if (s is null) _sections.Add(s = new Section(section));
        var i = s.IndexOf(key);
        if (i < 0) s.Entries.Add((key, value));
        else s.Entries[i] = (s.Entries[i].Key, value);
    }

    public void Write(string section, string key, int value) =>
        Write(section, key, value.ToString(CultureInfo.InvariantCulture));

    public void Write(string section, string key, bool value) => Write(section, key, value ? "1" : "0");

    public void DeleteKey(string section, string key)
    {
        var s = Find(section);
        var i = s?.IndexOf(key) ?? -1;
        if (i >= 0) s!.Entries.RemoveAt(i);
    }

    public void EraseSection(string section) =>
        _sections.RemoveAll(s => s.Name.Equals(section, StringComparison.OrdinalIgnoreCase));

    public void RenameSection(string oldName, string newName)
    {
        foreach (var (key, value) in ReadSection(oldName)) Write(newName, key, value);
        EraseSection(oldName);
    }

    public void Save()
    {
        var sb = new StringBuilder();
        foreach (var s in _sections)
        {
            if (sb.Length > 0) sb.Append("\r\n");
            sb.Append('[').Append(s.Name).Append("]\r\n");
            foreach (var (key, value) in s.Entries)
            {
                if (key is not null) sb.Append(key).Append('=');
                sb.Append(value).Append("\r\n");
            }
        }
        // Write to a temporary file first so a crash cannot truncate the settings.
        var tmp = FileName + ".tmp";
        File.WriteAllText(tmp, sb.ToString(), new UTF8Encoding(false));
        File.Move(tmp, FileName, overwrite: true);
    }
}
