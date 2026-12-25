namespace TransGui.Core;

public sealed class FileNode
{
    /// <summary>File index in the torrent; null for folders.</summary>
    public int? Id { get; init; }
    public required string Name { get; init; }
    /// <summary>Path relative to the download directory, without a trailing separator.</summary>
    public required string Path { get; init; }
    public FileNode? Parent { get; init; }
    public int Level => Parent is null ? 0 : Parent.Level + 1;
    public List<FileNode> Children { get; } = [];
    public bool IsFolder => Id is null;
    public bool IsExpanded { get; set; } = true;
    public double Size { get; internal set; }
    public double Done { get; internal set; }
    public double Progress { get; internal set; }
    public int Priority { get; internal set; }
    /// <summary>Null means that only some of the children are selected.</summary>
    public bool? IsChecked { get; internal set; } = true;

    public IEnumerable<FileNode> Files() => IsFolder ? Children.SelectMany(c => c.Files()) : [this];
}

public enum FileSort { Name, Size, Done, Progress, Priority }

/// <summary>Folder tree built from the flat file list of a torrent.</summary>
public sealed class FileTree
{
    private const int MaxDepth = 64;
    private readonly FileNode _root = new() { Name = "", Path = "" };
    private List<FileNode> _files = [];

    public int TorrentId { get; private set; }
    public string DownloadDir { get; set; } = "";
    public IReadOnlyList<FileNode> Files => _files;
    public IReadOnlyList<FileNode> Roots => _root.Children;
    /// <summary>Length of the common top folder prefix, hidden in the plain list.</summary>
    public int CommonPrefixLength { get; private set; }

    public void Clear()
    {
        TorrentId = 0;
        _files = [];
        _root.Children.Clear();
    }

    /// <summary>Loads the file list. Returns true when the structure changed.</summary>
    public bool Load(int torrentId, RpcObject torrent)
    {
        var files = torrent.Objects("files");
        var priorities = torrent.Arr("priorities");
        var wanted = torrent.Arr("wanted");
        var rebuild = torrentId != TorrentId || files.Count != _files.Count ||
                      files.Where((f, i) => f.Str("name") != _files[i].Path).Any();
        if (rebuild)
        {
            var collapsed = torrentId == TorrentId
                ? AllFolders(_root).Where(f => !f.IsExpanded).Select(f => f.Path).ToHashSet() : [];
            Build(files.Select(f => f.Str("name")).ToList());
            foreach (var f in AllFolders(_root)) f.IsExpanded = !collapsed.Contains(f.Path);
            TorrentId = torrentId;
        }
        for (var i = 0; i < files.Count; i++)
        {
            var n = _files[i];
            n.Size = files[i].Dbl("length");
            n.Done = files[i].Dbl("bytesCompleted");
            n.Progress = Progress(n.Done, n.Size);
            var isWanted = i >= wanted.Count || RpcObject.ToBool(wanted[i], true);
            n.Priority = isWanted ? i < priorities.Count ? priorities[i].GetInt32() : FilePriority.Normal : FilePriority.Skip;
            n.IsChecked = isWanted;
        }
        UpdateSummary();
        return rebuild;
    }

    private static double Progress(double done, double size) =>
        size == 0 ? 100 : Math.Truncate(done * 1000 / size) / 10;

    private void Build(List<string> names)
    {
        _root.Children.Clear();
        _files = new List<FileNode>(names.Count);
        var folders = new Dictionary<string, FileNode>(StringComparer.Ordinal) { [""] = _root };
        for (var i = 0; i < names.Count; i++)
        {
            var name = names[i];
            var p = name.LastIndexOf('/');
            var parent = GetFolder(p > 0 ? name[..p] : "");
            var node = new FileNode { Id = i, Name = name[(p + 1)..], Path = name, Parent = parent == _root ? null : parent };
            parent.Children.Add(node);
            _files.Add(node);
        }
        CommonPrefixLength = names.Count > 0 && names[0].IndexOf('/') is var c and > 0 &&
                             names.TrueForAll(n => n.StartsWith(names[0][..(c + 1)], StringComparison.Ordinal)) ? c + 1 : 0;

        // Iterative on purpose: a hostile torrent could nest folders very deeply.
        FileNode GetFolder(string path)
        {
            if (folders.TryGetValue(path, out var existing)) return existing;
            var node = _root;
            var start = 0;
            for (var depth = 0; start < path.Length; depth++)
            {
                var end = path.IndexOf('/', start);
                if (end < 0 || depth >= MaxDepth) end = path.Length;
                var full = path[..end];
                if (!folders.TryGetValue(full, out var next))
                {
                    next = new FileNode { Name = path[start..end], Path = full, Parent = node == _root ? null : node };
                    node.Children.Add(next);
                    folders[full] = next;
                }
                node = next;
                start = end + 1;
            }
            return node;
        }
    }

    private static IEnumerable<FileNode> AllFolders(FileNode node)
    {
        foreach (var c in node.Children.Where(c => c.IsFolder))
        {
            yield return c;
            foreach (var cc in AllFolders(c)) yield return cc;
        }
    }

    public void UpdateSummary()
    {
        Summarize(_root);

        static void Summarize(FileNode n)
        {
            double size = 0, done = 0;
            int? priority = null;
            bool? check = null;
            var first = true;
            foreach (var c in n.Children)
            {
                if (c.IsFolder) Summarize(c);
                size += c.Size;
                done += c.Done;
                priority = first || priority == c.Priority ? c.Priority : FilePriority.Mixed;
                check = first || check == c.IsChecked ? c.IsChecked : null;
                first = false;
            }
            n.Size = size;
            n.Done = done;
            n.Progress = Progress(done, size);
            n.Priority = priority ?? FilePriority.Normal;
            n.IsChecked = check;
        }
    }

    public void SetChecked(FileNode node, bool value)
    {
        foreach (var f in node.Files()) f.IsChecked = value;
        UpdateSummary();
    }

    public void SetAllChecked(bool value)
    {
        foreach (var f in _files) f.IsChecked = value;
        UpdateSummary();
    }

    /// <summary>Files whose checkbox no longer matches the priority known to the daemon.</summary>
    public (List<int> Wanted, List<int> Unwanted) PendingChanges()
    {
        var changed = _files.Where(f => f.Priority != FilePriority.Skip != (f.IsChecked == true)).ToList();
        return (changed.Where(f => f.IsChecked == true).Select(f => f.Id!.Value).ToList(),
                changed.Where(f => f.IsChecked != true).Select(f => f.Id!.Value).ToList());
    }

    /// <summary>Rows to display: a tree when sorted by name, otherwise a plain file list.</summary>
    public List<FileNode> Rows(FileSort sort, bool descending)
    {
        if (sort != FileSort.Name)
        {
            Comparison<FileNode> cmp = sort switch
            {
                FileSort.Size => (a, b) => a.Size.CompareTo(b.Size),
                FileSort.Done => (a, b) => a.Done.CompareTo(b.Done),
                FileSort.Progress => (a, b) => a.Progress.CompareTo(b.Progress),
                _ => (a, b) => a.Priority.CompareTo(b.Priority)
            };
            var list = _files.ToList();
            list.Sort((a, b) =>
            {
                var c = descending ? cmp(b, a) : cmp(a, b);
                return c != 0 ? c : string.Compare(a.Path, b.Path, StringComparison.CurrentCultureIgnoreCase);
            });
            return list;
        }

        var rows = new List<FileNode>();
        Add(_root);
        return rows;

        void Add(FileNode parent)
        {
            var folders = parent.Children.Where(c => c.IsFolder);
            var files = parent.Children.Where(c => !c.IsFolder);
            foreach (var c in Order(folders).Concat(Order(files)))
            {
                rows.Add(c);
                if (c is { IsFolder: true, IsExpanded: true }) Add(c);
            }
        }

        IEnumerable<FileNode> Order(IEnumerable<FileNode> nodes) => descending
            ? nodes.OrderByDescending(n => n.Name, StringComparer.CurrentCultureIgnoreCase)
            : nodes.OrderBy(n => n.Name, StringComparer.CurrentCultureIgnoreCase);
    }

    public string FullPath(FileNode node) => PathMapper.Combine(DownloadDir, node.Path);

    /// <summary>What to open for a whole torrent: its only file or its top folder.</summary>
    public static string TopLevelPath(IReadOnlyList<string> names)
    {
        if (names.Count == 0) return "";
        if (names.Count == 1) return names[0];
        var p = names[0].IndexOf('/');
        if (p <= 0) return "";
        var top = names[0][..(p + 1)];
        return names.All(n => n.StartsWith(top, StringComparison.Ordinal)) ? top[..^1] : "";
    }
}
