using System.Collections.Concurrent;
using System.IO.Compression;
using System.Net;
using System.Net.Sockets;
using System.Text.Json.Nodes;
using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Controls;
using TransGui.Controls;
using TransGui.Core;
using TransGui.Dialogs;
using TransGui.Services;

namespace TransGui;

public sealed partial class MainWindow
{
    private sealed class PeerRow
    {
        public required string Address;
        public int Port;
        public string Client = "", Flags = "";
        public (string Code, string Name)? Country;
        public double Have;
        public int Up, Down;
    }

    private sealed class TrackerRow
    {
        public int Id;
        public string Url = "", Status = "", UpdateText = "";
        public double UpdateIn;
        public int Seeds;
    }

    private readonly TableView _peers = new(), _trackers = new();
    private readonly FileTable _files;
    private readonly Dictionary<string, TextBlock> _values = [];
    private readonly List<TextBlock> _detailTexts = [];
    private readonly PiecesBar _pieces = new();
    private readonly TextBlock _doneText = new() { VerticalAlignment = VerticalAlignment.Center };
    private readonly HyperlinkButton _commentLink = new() { Padding = new Thickness(0), Visibility = Visibility.Collapsed };
    private readonly TextBlock[,] _stats = new TextBlock[4, 2];
    private readonly ConcurrentDictionary<string, string> _hostNames = new();
    private readonly SemaphoreSlim _resolverSlots = new(8);
    private GeoIp? _geoIp;
    private (DetailsKind Kind, int Id) _shownDetails;
    private double _trackerAnnounceBase;

    private void InitDetails()
    {
        _files.View.LoadLayout(_ini, "FilesList");
        _files.View.RowInvoked += r =>
        {
            if (r is FileNode { IsFolder: false }) Run(() => OpenAsync(false));
        };
        _files.View.SelectionChanged += UpdateActions;
        WireTable(_files.View, _fileMenu);

        _peers.SetColumns(
        [
            TableColumn.For<PeerRow>(0, "Host", 200, p => HostName(p.Address)),
            TableColumn.For<PeerRow>(1, "Port", 60, p => p.Port.ToString(), p => p.Port, CellAlign.Right, false),
            TableColumn.For<PeerRow>(2, "Country", 130, p => p.Country?.Name ?? "", create: () => new FlagCell(), update: (e, p) =>
                ((FlagCell)e).Set(p.Country is { } c && PeerOption("ShowCountryFlag", true) ? Shell.Flag(c.Code) : null, p.Country?.Name ?? "", _peers.RowFontSize)),
            TableColumn.For<PeerRow>(3, "Client", 160, p => p.Client),
            TableColumn.For<PeerRow>(4, "Flags", 70, p => p.Flags),
            TableColumn.For<PeerRow>(5, "Have", 70, p => Fmt.Percent(p.Have), p => p.Have, CellAlign.Right),
            TableColumn.For<PeerRow>(6, "Up speed", 95, p => Fmt.SpeedOrEmpty(p.Up), p => p.Up, CellAlign.Right),
            TableColumn.For<PeerRow>(7, "Down speed", 95, p => Fmt.SpeedOrEmpty(p.Down), p => p.Down, CellAlign.Right)
        ]);
        _peers.LoadLayout(_ini, "PeerList");
        WireTable(_peers, _peerMenu);

        _trackers.SelectionMode = ListViewSelectionMode.Single;
        _trackers.SetColumns(
        [
            TableColumn.For<TrackerRow>(0, "Name", 340, t => t.Url),
            TableColumn.For<TrackerRow>(1, "Status", 240, t => t.Status),
            TableColumn.For<TrackerRow>(2, "Update in", 100, t => t.UpdateText, t => t.UpdateIn, CellAlign.Right),
            TableColumn.For<TrackerRow>(3, "Seeds", 70, t => t.Seeds >= 0 ? t.Seeds.ToString() : "", t => t.Seeds, CellAlign.Right)
        ]);
        _trackers.LoadLayout(_ini, "TrackersList");
        _trackers.SelectionChanged += UpdateActions;
        _trackers.RowInvoked += _ => Action("EditTracker").Execute();
        WireTable(_trackers, _trackerMenu);

        FrameworkElement[] pages = [BuildGeneralPage(), _trackers, _peers, _files.View, BuildStatsPage()];
        string[] titles = ["General", "Trackers", "Peers", "Files", "Statistics"];
        for (var i = 0; i < pages.Length; i++)
        {
            pages[i].Visibility = Visibility.Collapsed;
            InfoHost.Children.Add(pages[i]);
            InfoTabs.Items.Add(new SelectorBarItem { Text = Loc.T(titles[i]) });
        }
        InfoTabs.SelectionChanged += (_, _) =>
        {
            var index = InfoTabs.Items.IndexOf(InfoTabs.SelectedItem);
            for (var i = 0; i < pages.Length; i++) pages[i].Visibility = i == index ? Visibility.Visible : Visibility.Collapsed;
            // Commands go back to the torrent list when its details page is left.
            _activeTable = Torrents;
            UpdateDetailsRequest();
            UpdateActions();
        };
        InfoTabs.SelectedItem = InfoTabs.Items[0];
        LoadGeoIp();
    }

    private DetailsKind SelectedDetails => !Shows("InfoPane") ? DetailsKind.None : InfoTabs.Items.IndexOf(InfoTabs.SelectedItem) switch
    {
        0 => DetailsKind.General, 1 => DetailsKind.Trackers, 2 => DetailsKind.Peers, 3 => DetailsKind.Files, 4 => DetailsKind.Stats, _ => DetailsKind.None
    };

    private void UpdateDetailsRequest()
    {
        var kind = SelectedDetails;
        var id = (Torrents.CurrentRow as Torrent)?.Id ?? 0;
        if (kind != DetailsKind.Stats && _shownDetails.Id != id || _session is null) ClearDetails();
        _session?.SetDetails(kind, kind == DetailsKind.Stats ? 0 : id);
    }

    private void ClearDetails()
    {
        if (_shownDetails == default && _session is not null) return;
        _shownDetails = default;
        foreach (var v in _values.Values) v.Text = "";
        _commentLink.Visibility = Visibility.Collapsed;
        _doneText.Text = "";
        _pieces.Set([], 0, 0);
        _pieceBits = [];
        _session?.InvalidatePieces();
        _peers.SetRows([]);
        _trackers.SetRows([]);
        _files.Tree.Clear();
        _files.Refresh();
        if (InfoTabs.Items.Count > 3) InfoTabs.Items[3].Text = Loc.T("Files");
        if (_session is null) foreach (var s in _stats) s?.Text = "";
    }

    private void ApplyDetails(DetailsKind kind, int id, RpcObject? data)
    {
        if (data is not { } d) { ClearDetails(); return; }
        if (kind != DetailsKind.Stats) _shownDetails = (kind, id);
        switch (kind)
        {
            case DetailsKind.General: ShowGeneral(d, id); break;
            case DetailsKind.Trackers: ShowTrackers(d, id); break;
            case DetailsKind.Peers: ShowPeers(d); break;
            case DetailsKind.Files: ShowFiles(d, id); break;
            case DetailsKind.Stats: ShowStats(d); break;
        }
        UpdateActions();
    }

    // ---- General ------------------------------------------------------------------------------------

    private byte[] _pieceBits = [];

    private ScrollViewer BuildGeneralPage()
    {
        var bar = new Grid { ColumnSpacing = 8 };
        bar.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
        bar.ColumnDefinitions.Add(new ColumnDefinition());
        bar.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
        var caption = Ui.Label("Downloaded");
        _detailTexts.Add(caption);
        _detailTexts.Add(_doneText);
        bar.Children.Add(caption);
        Grid.SetColumn(_pieces, 1);
        bar.Children.Add(_pieces);
        Grid.SetColumn(_doneText, 2);
        bar.Children.Add(_doneText);

        var page = Ui.Column(bar,
            Ui.Heading("Transfer"),
            Section(3, "Status", "Error", "Remaining", "Downloaded", "Uploaded", "Wasted", "Download speed", "Upload speed", "Share ratio",
                "Down limit", "Up limit", "Seeds", "Peers", "Max peers", "Tracker", "Tracker update on", "Last active"),
            Ui.Heading("Torrent"),
            Section(2, "Name", "Created on", "Total size", "Pieces", "Hash", "Comment", "Added on", "Completed on", "Labels", "Magnet Link"));
        page.Padding = new Thickness(14, 6, 14, 12);
        return new ScrollViewer { Content = page };
    }

    private Grid Section(int columns, params string[] names)
    {
        var g = new Grid { ColumnSpacing = 12, RowSpacing = 4 };
        for (var i = 0; i < columns; i++)
        {
            g.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
            g.ColumnDefinitions.Add(new ColumnDefinition { Width = new GridLength(1, GridUnitType.Star) });
        }
        var rows = (names.Length + columns - 1) / columns;
        for (var i = 0; i < rows; i++) g.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
        for (var i = 0; i < names.Length; i++)
        {
            var label = new TextBlock { Text = Loc.T(names[i]) + ":", Foreground = Ui.Brush("TextFillColorSecondaryBrush") };
            // Selectable text gives every value its own Copy command.
            var value = new TextBlock { IsTextSelectionEnabled = true, TextTrimming = TextTrimming.CharacterEllipsis };
            _values[names[i]] = value;
            _detailTexts.Add(label);
            _detailTexts.Add(value);
            Place(label, i / rows * 2);
            Place(value, i / rows * 2 + 1);
            if (names[i] == "Comment") Place(_commentLink, i / rows * 2 + 1);

            void Place(FrameworkElement e, int column)
            {
                Grid.SetRow(e, i % rows);
                Grid.SetColumn(e, column);
                g.Children.Add(e);
            }
        }
        return g;
    }

    private void SetDetailsFontSize(double size)
    {
        foreach (var t in _detailTexts) t.FontSize = size;
        _commentLink.FontSize = size;
        foreach (var s in _stats) s.FontSize = size;
    }

    private void Value(string name, string text, string? tip = null)
    {
        var t = _values[name];
        // Rewriting unchanged text would drop the user's selection.
        if (t.Text != text) t.Text = text;
        ToolTipService.SetToolTip(t, tip ?? (text.Length > 30 ? text : null));
    }

    private void ShowGeneral(RpcObject d, int id)
    {
        var t = _store.Find(id);
        if (t is null) return;
        var fromNow = _ini.ReadBool("MainForm", "FromNow");
        void Date(string name, double unix, string suffix = "") => Value(name, Fmt.Date(unix, fromNow) + suffix, unix > 0 ? Fmt.Date(unix, !fromNow) : null);
        string Limit(string flag, string value)
        {
            if (!d.Bool(flag)) return "-";
            var n = d.Int(value);
            return n < 0 ? Fmt.Infinity : Fmt.Speed(n * 1024.0);
        }

        var pieceSize = d.Dbl("pieceSize");
        var pieces = d.Int("pieceCount");
        if (d.Has("pieces"))
        {
            try { _pieceBits = Convert.FromBase64String(d.Str("pieces")); }
            catch (FormatException) { _pieceBits = []; }
        }
        _pieces.Set(_pieceBits, pieces, t.Done);
        _doneText.Text = Fmt.Percent(t.Done);

        Value("Status", t.StatusText);
        Value("Error", t.Error);
        var eta = Fmt.Eta(t.Eta);
        Value("Remaining", $"{(eta.Length > 0 ? eta : Fmt.Infinity)} ({Fmt.Size(d.Dbl("leftUntilDone"))})");
        Value("Downloaded", Fmt.Size(d.Dbl("downloadedEver")));
        Value("Uploaded", Fmt.Size(d.Dbl("uploadedEver")));
        Value("Wasted", Loc.F("%s (%d hashfails)", Fmt.Size(d.Dbl("corruptEver")), pieceSize > 0 ? (int)Math.Round(d.Dbl("corruptEver") / pieceSize) : 0));
        var active = d.Dbl("secondsDownloading");
        Value("Download speed", Fmt.Speed(t.DownSpeed) + (active > 0 ? $" ({Loc.T("average")}: {Fmt.Speed(d.Dbl("downloadedEver") / active)})" : ""));
        Value("Upload speed", Fmt.Speed(t.UpSpeed));
        var ratio = d.Dbl("uploadRatio", -1);
        var seeding = d.Int("secondsSeeding");
        Value("Share ratio", Fmt.Ratio(ratio) + (seeding > 0 ? $" ({Fmt.Seconds(seeding)})" : ""));
        Value("Down limit", Limit("downloadLimited", "downloadLimit"));
        Value("Up limit", Limit("uploadLimited", "uploadLimit"));
        Value("Seeds", $"{d.Int("peersSendingToUs")} {Loc.T("of")} {(t.SeedsTotal >= 0 ? t.SeedsTotal : 0)} {Loc.T("connected")}");
        Value("Peers", $"{d.Int("peersGettingFromUs")} {Loc.T("connected")}" + (t.LeechersTotal >= 0 ? $", {t.LeechersTotal} {Loc.T("in swarm")}" : ""));
        Value("Max peers", d.Int("maxConnectedPeers").ToString());
        var stats = d.Objects("trackerStats");
        Value("Tracker", stats.Count > 0 ? stats[0].Str("announce") : "");
        var next = stats.Count > 0 ? stats[0].Dbl("nextAnnounceTime") : 0;
        if (next == 1) Value("Tracker update on", Loc.T("Updating..."));
        else Date("Tracker update on", next);
        Date("Last active", d.Dbl("activityDate"));

        Value("Name", PathMapper.Combine(d.Str("downloadDir"), t.Name));
        var creator = d.Str("creator").Trim();
        Date("Created on", d.Dbl("dateCreated"), creator.Length > 0 ? " by " + creator : "");
        var hasMetadata = d.Dbl("metadataPercentComplete", 1) >= 1;
        Value("Total size", hasMetadata ? Loc.F("%s (%s done)", Fmt.Size(d.Dbl("totalSize")), Fmt.Size(d.Dbl("sizeWhenDone") - d.Dbl("leftUntilDone"))) : "?");
        Value("Pieces", !hasMetadata ? "?" : Loc.F("%d x %s (have %d)", pieces, Fmt.Size(pieceSize),
            d.Dbl("leftUntilDone") == 0 && d.Dbl("sizeWhenDone") == d.Dbl("totalSize") ? pieces : pieceSize > 0 ? (int)(d.Dbl("haveValid") / pieceSize) : 0));
        Value("Hash", d.Str("hashString"));
        var comment = d.Str("comment");
        var isLink = comment.StartsWith("http", StringComparison.OrdinalIgnoreCase) && Uri.TryCreate(comment, UriKind.Absolute, out var url) && url.Scheme is "http" or "https";
        _commentLink.Visibility = isLink ? Visibility.Visible : Visibility.Collapsed;
        if (isLink && _commentLink.Content as string != comment)
        {
            _commentLink.Content = comment;
            _commentLink.NavigateUri = new Uri(comment);
        }
        Value("Comment", isLink ? "" : comment);
        Date("Added on", d.Dbl("addedDate"));
        Date("Completed on", d.Dbl("doneDate"));
        Value("Labels", string.Join(", ", d.Arr("labels").Select(l => l.ToString())));
        Value("Magnet Link", d.Str("magnetLink"));
    }

    // ---- Trackers ----------------------------------------------------------------------------------------

    private void ShowTrackers(RpcObject d, int id)
    {
        var stats = d.Objects("trackerStats").ToDictionary(s => s.Int("id"));
        var old = _trackers.Rows.Cast<TrackerRow>().ToDictionary(r => r.Id);
        var stopped = _store.Find(id) is not { Status: not (TorrentStatus.Stopped or TorrentStatus.Finished) };
        _trackerAnnounceBase = DateTimeOffset.UtcNow.ToUnixTimeSeconds();
        var rows = new List<object>();
        foreach (var t in d.Objects("trackers"))
        {
            var row = old.GetValueOrDefault(t.Int("id")) ?? new TrackerRow { Id = t.Int("id") };
            row.Url = t.Str("announce");
            var has = stats.TryGetValue(row.Id, out var s);
            row.Status = has && !stopped ? TorrentStore.TrackerStatus(s) : "";
            row.Seeds = has ? s.Int("seederCount", -1) : -1;
            var next = has ? s.Dbl("nextAnnounceTime") : 0;
            row.UpdateIn = next > 1 ? Math.Max(0, next - _trackerAnnounceBase) : next == 1 ? 1 : -1;
            row.UpdateText = next switch { 0 => "-", 1 => Loc.T("Updating..."), _ => Fmt.Seconds((long)row.UpdateIn) };
            rows.Add(row);
        }
        _trackers.SetRows(rows);
    }

    private static string? ValidateTracker(string url) => url.Length == 0 ? "No tracker URL was specified." : null;

    private async Task AddTrackerAsync()
    {
        if (Torrents.CurrentRow is not Torrent t) return;
        var url = await new InputDialog("Add tracker", "Tracker announce URL:", "", "OK", ValidateTracker).AskAsync();
        if (url is not null) await RequestAsync("torrent-set", new JsonObject { ["ids"] = new JsonArray(t.Id), ["trackerAdd"] = new JsonArray(url) });
    }

    private async Task EditTrackerAsync()
    {
        if (Torrents.CurrentRow is not Torrent t || _trackers.CurrentRow is not TrackerRow r) return;
        var url = await new InputDialog("Tracker properties", "Tracker announce URL:", r.Url, "OK", ValidateTracker).AskAsync();
        if (url is not null && url != r.Url)
            await RequestAsync("torrent-set", new JsonObject { ["ids"] = new JsonArray(t.Id), ["trackerReplace"] = new JsonArray(r.Id, url) });
    }

    private async Task RemoveTrackerAsync()
    {
        if (Torrents.CurrentRow is not Torrent t || _trackers.CurrentRow is not TrackerRow r) return;
        if (await Message.AskAsync(Loc.F("Are you sure to remove tracker '%s'?", r.Url)))
            await RequestAsync("torrent-set", new JsonObject { ["ids"] = new JsonArray(t.Id), ["trackerRemove"] = new JsonArray(r.Id) });
    }

    // ---- Peers ---------------------------------------------------------------------------------------------

    private bool PeerOption(string key, bool defaultValue) => _ini.ReadBool("PeersList", key, defaultValue);

    private void TogglePeerOption(string key, bool defaultValue)
    {
        var on = !PeerOption(key, defaultValue);
        _ini.Write("PeersList", key, on);
        if (key == "ResolveCountry" && on && _geoIp is null)
            Run(async () =>
            {
                if (!await DownloadGeoIpAsync(true)) _ini.Write("PeersList", key, false);
                UpdateActions();
            });
        _session?.Refresh(false);
        UpdateActions();
    }

    private void ShowPeers(RpcObject d)
    {
        var old = new Dictionary<string, PeerRow>();
        foreach (var r in _peers.Rows.Cast<PeerRow>()) old[r.Address + "|" + r.Port] = r;
        var country = PeerOption("ResolveCountry", false);
        var rows = new Dictionary<string, object>();
        foreach (var p in d.Objects("peers"))
        {
            var address = p.Str("address");
            var port = p.Int("port");
            var key = address + "|" + port;
            var row = old.GetValueOrDefault(key) ?? new PeerRow { Address = address, Port = port };
            row.Client = p.Str("clientName");
            row.Flags = p.Str("flagStr");
            row.Have = Math.Truncate(p.Dbl("progress") * 1000) / 10;
            row.Down = p.Int("rateToClient");
            row.Up = p.Int("rateToPeer");
            row.Country = country ? row.Country ?? _geoIp?.Lookup(address) : null;
            rows[key] = row;
        }
        _peers.SetRows(rows.Values.ToList());
    }

    private string HostName(string address)
    {
        if (!PeerOption("ResolveHost", true)) return address;
        if (_hostNames.TryGetValue(address, out var name)) return name;
        if (_hostNames.Count > 5000) _hostNames.Clear();
        _hostNames[address] = address;
        _ = ResolveAsync(address);
        return address;
    }

    private async Task ResolveAsync(string address)
    {
        await _resolverSlots.WaitAsync();
        try { _hostNames[address] = (await Dns.GetHostEntryAsync(address)).HostName; }
        catch (Exception e) when (e is SocketException or ArgumentException) { }
        finally { _resolverSlots.Release(); }
    }

    private void LoadGeoIp()
    {
        try { _geoIp = File.Exists(AppEnvironment.GeoIpFile) ? new GeoIp(AppEnvironment.GeoIpFile) : null; }
        catch (Exception e) when (e is IOException or UnauthorizedAccessException) { AppEnvironment.LogError(e); }
    }

    private async Task<bool> DownloadGeoIpAsync(bool ask)
    {
        if (ask && !await Message.AskAsync(Loc.T("Geo IP database is needed to resolve country by IP address.\nDownload this database now?") + "\n\n" + new Uri(GeoIpUrl).Host))
            return false;
        StatusInfo.Content = Loc.T("Downloading") + "...";
        try
        {
            var temp = AppEnvironment.GeoIpFile + ".tmp";
            using (var http = new HttpClient { Timeout = TimeSpan.FromMinutes(2), MaxResponseContentBufferSize = 50_000_000 })
            await using (var gzip = new GZipStream(new MemoryStream(await http.GetByteArrayAsync(GeoIpUrl)), CompressionMode.Decompress))
            await using (var file = File.Create(temp)) await gzip.CopyToAsync(file);
            File.Move(temp, AppEnvironment.GeoIpFile, true);
        }
        catch (InvalidDataException e) { throw new IOException(e.Message, e); }
        finally { ShowConnectionState(); }
        LoadGeoIp();
        _session?.Refresh(false);
        if (!ask) await Message.ShowAsync(Loc.T("Update complete."));
        return true;
    }

    // ---- Files -----------------------------------------------------------------------------------------------

    private List<FileNode> SelectedFiles => _files.View.SelectedRows.Cast<FileNode>().ToList();

    private void ShowFiles(RpcObject d, int id)
    {
        _files.Tree.DownloadDir = d.Str("downloadDir");
        _files.Tree.Load(id, d);
        _files.Refresh();
        InfoTabs.Items[3].Text = $"{Loc.T("Files")} ({_files.Tree.Files.Count})";
    }

    private static JsonArray FileIds(IEnumerable<FileNode> nodes) =>
        DaemonSession.IdArray(nodes.SelectMany(n => n.Files()).Select(f => f.Id!.Value).Distinct());

    private Task SetFilesWantedAsync(IReadOnlyList<FileNode> nodes, bool wanted)
    {
        // An empty list would mean "all files" to Transmission.
        if (nodes.Count == 0 || _files.Tree.TorrentId == 0) return Task.CompletedTask;
        foreach (var n in nodes) _files.Tree.SetChecked(n, wanted);
        _files.View.RefreshVisible();
        var args = new JsonObject { ["ids"] = new JsonArray(_files.Tree.TorrentId), [wanted ? "files-wanted" : "files-unwanted"] = FileIds(nodes) };
        if (wanted) args["priority-normal"] = FileIds(nodes);
        return RequestAsync("torrent-set", args);
    }

    private Task SetFilePriorityAsync(IReadOnlyList<FileNode> nodes, int priority) => RequestAsync("torrent-set", new JsonObject
    {
        ["ids"] = new JsonArray(_files.Tree.TorrentId), ["files-wanted"] = FileIds(nodes),
        [priority switch { 1 => "priority-high", -1 => "priority-low", _ => "priority-normal" }] = FileIds(nodes)
    });

    private void CopyFilePaths() => SetClipboard(string.Join("\r\n", SelectedFiles.Select(f => _files.Tree.FullPath(f))));

    // ---- Statistics --------------------------------------------------------------------------------------------

    private Grid BuildStatsPage()
    {
        var g = new Grid { ColumnSpacing = 40, RowSpacing = 8, Padding = new Thickness(14, 8, 14, 8), HorizontalAlignment = HorizontalAlignment.Left };
        for (var i = 0; i < 3; i++) g.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto, MinWidth = 130 });
        for (var i = 0; i < 5; i++) g.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
        Put(Ui.Heading("Current"), 0, 1);
        Put(Ui.Heading("Cumulative"), 0, 2);
        string[] names = ["Downloaded", "Uploaded", "Files added", "Active time"];
        for (var r = 0; r < 4; r++)
        {
            var label = Ui.Label(names[r]);
            _detailTexts.Add(label);
            Put(label, r + 1, 0);
            for (var c = 0; c < 2; c++) Put(_stats[r, c] = new TextBlock { IsTextSelectionEnabled = true }, r + 1, c + 1);
        }
        return g;

        void Put(FrameworkElement e, int row, int column)
        {
            Grid.SetRow(e, row);
            Grid.SetColumn(e, column);
            g.Children.Add(e);
        }
    }

    private void ShowStats(RpcObject d)
    {
        foreach (var (key, c) in new[] { ("current-stats", 0), ("cumulative-stats", 1) })
        {
            if (d.Obj(key) is not { } s) continue;
            _stats[0, c].Text = Fmt.Size(s.Dbl("downloadedBytes"));
            _stats[1, c].Text = Fmt.Size(s.Dbl("uploadedBytes"));
            _stats[2, c].Text = s.Int("filesAdded").ToString();
            _stats[3, c].Text = Fmt.Seconds((long)s.Dbl("secondsActive"));
        }
    }
}
