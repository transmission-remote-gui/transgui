using System.Globalization;
using System.IO.Enumeration;

namespace TransGui.Core;

public sealed class FolderEntry
{
    public required string Path { get; init; }
    public int Hits { get; set; } = 1;
    /// <summary>File name templates such as *.avi *.mkv that preselect this folder.</summary>
    public string Template { get; set; } = "";
    public DateTime LastUsed { get; set; } = DateTime.Today;
}

/// <summary>Per-connection history of download folders.</summary>
public sealed class FolderHistory
{
    private const int HardLimit = 99;
    private const string DateFormat = "dd.MM.yyyy";
    private readonly IniFile _ini;
    private readonly string _section;

    public List<FolderEntry> Items { get; } = [];

    public FolderHistory(IniFile ini, string connection)
    {
        _ini = ini;
        _section = "AddTorrent." + connection;
        var count = Math.Clamp(ini.ReadInt(_section, "FolderCount"), 0, HardLimit);
        for (var i = 0; i < count; i++)
        {
            var path = PathMapper.Correct(ini.ReadString(_section, "Folder" + i));
            if (path.Length == 0 || Find(path) is not null) continue;
            Items.Add(new FolderEntry
            {
                Path = path,
                Hits = Math.Max(0, ini.ReadInt(_section, "FolHit" + i, 1)),
                Template = ini.ReadString(_section, "FolExt" + i),
                LastUsed = DateTime.TryParseExact(ini.ReadString(_section, "LastDt" + i), DateFormat,
                    CultureInfo.InvariantCulture, DateTimeStyles.None, out var d) ? d : new DateTime(2000, 1, 1)
            });
        }
    }

    public FolderEntry? Find(string path) => Items.Find(e => e.Path == path);

    public string Last(string key) => PathMapper.Correct(_ini.ReadString(_section, key));

    public void Touch(string path, string? template = null)
    {
        path = PathMapper.Correct(path);
        if (path.Length == 0) return;
        var entry = Find(path);
        if (entry is null)
        {
            Prune(Limit(_ini) - 1);
            Items.Add(entry = new FolderEntry { Path = path });
        }
        else if (entry.Hits < int.MaxValue) entry.Hits++;
        entry.LastUsed = DateTime.Today;
        if (template is not null) entry.Template = template;
    }

    public static int Limit(IniFile ini) => Math.Clamp(ini.ReadInt("Interface", "MaxFoldersHistory", 50), 10, HardLimit);

    // Rarely used and old folders go first.
    private void Prune(int max)
    {
        while (Items.Count > max)
            Items.Remove(Items.MinBy(e => e.Hits - (DateTime.Today - e.LastUsed).TotalDays)!);
    }

    public void Save(string lastKey, string lastPath)
    {
        Prune(Limit(_ini));
        for (var i = 0; i <= HardLimit; i++)
        {
            if (i < Items.Count)
            {
                var e = Items[i];
                _ini.Write(_section, "Folder" + i, e.Path);
                _ini.Write(_section, "FolHit" + i, e.Hits);
                _ini.Write(_section, "FolExt" + i, e.Template);
                _ini.Write(_section, "LastDt" + i, e.LastUsed.ToString(DateFormat, CultureInfo.InvariantCulture));
            }
            else foreach (var key in new[] { "Folder", "FolHit", "FolExt", "LastDt" }) _ini.DeleteKey(_section, key + i);
        }
        _ini.Write(_section, "FolderCount", Items.Count);
        _ini.Write(_section, lastKey, PathMapper.Correct(lastPath));
        _ini.Save();
    }

    /// <summary>Folder whose template matches the largest share of the torrent, if any.</summary>
    public FolderEntry? BestMatch(IEnumerable<(string Name, double Size)> files)
    {
        var list = files.Take(100).ToList();
        return Items.Where(e => e.Template.Trim().Length > 0)
            .Select(e => (Entry: e, Total: list.Where(f => MatchesTemplate(f.Name, e.Template)).Sum(f => f.Size)))
            .Where(x => x.Total > 0).OrderByDescending(x => x.Total).Select(x => x.Entry).FirstOrDefault();
    }

    public static bool MatchesTemplate(string fileName, string template)
    {
        var name = fileName[(fileName.LastIndexOfAny(['/', '\\']) + 1)..];
        return template.Split(' ', StringSplitOptions.RemoveEmptyEntries)
            .Any(p => FileSystemName.MatchesSimpleExpression("*" + p, name, ignoreCase: true));
    }
}
