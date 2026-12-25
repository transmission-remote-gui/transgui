using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Controls;
using Microsoft.UI.Xaml.Input;
using TransGui.Controls;
using TransGui.Core;
using TransGui.Services;
using Windows.System;

namespace TransGui;

public sealed partial class MainWindow
{
    private readonly TorrentStore _store = new();
    private readonly List<(TorrentFilter? Filter, ListViewItem Item, TextBlock Text, TextBlock Count)> _filterRows = [];
    private TorrentFilter _filter = TorrentFilter.All;
    private TableView _activeTable = null!;
    private bool _updatingFilters;

    // Extra torrent-get fields that individual columns need.
    private static readonly Dictionary<int, string[]> ColumnFields = new()
    {
        [1] = ["totalSize"], [4] = ["peersSendingToUs", "seeders"], [5] = ["peersGettingFromUs", "leechers"], [8] = ["eta"], [9] = ["uploadRatio"],
        [10] = ["downloadedEver"], [11] = ["uploadedEver"], [14] = ["addedDate"], [15] = ["doneDate"], [16] = ["activityDate"],
        [18] = ["bandwidthPriority"], [21] = ["queuePosition"], [22] = ["secondsSeeding"], [24] = ["isPrivate"], [25] = ["labels"]
    };

    private static (string Glyph, string Brush) StateIcon(TorrentState s) => s switch
    {
        TorrentState.Downloading => ("\uE896", "AccentTextFillColorPrimaryBrush"),
        TorrentState.Seeding => ("\uE898", "SystemFillColorSuccessBrush"),
        TorrentState.DownloadError => ("\uE896", "SystemFillColorCriticalBrush"),
        TorrentState.SeedError => ("\uE898", "SystemFillColorCriticalBrush"),
        TorrentState.Error => ("\uE783", "SystemFillColorCriticalBrush"),
        TorrentState.Done => ("\uE73E", "SystemFillColorSuccessBrush"),
        TorrentState.Stopped => ("\uE71A", "TextFillColorSecondaryBrush"),
        TorrentState.DownloadQueue or TorrentState.SeedQueue => ("\uE823", "SystemFillColorCautionBrush"),
        _ => ("\uE9CE", "TextFillColorSecondaryBrush")
    };

    private void InitTorrents()
    {
        _activeTable = Torrents;
        TableColumn C(int id, string title, double width, Func<Torrent, string> text, Func<Torrent, IComparable>? sort = null,
            CellAlign align = CellAlign.Left, bool visible = true) => TableColumn.For(id, title, width, text, sort, align, visible);
        string Date(double d) => Fmt.Date(d, _ini.ReadBool("MainForm", "FromNow"));

        Torrents.SetColumns(
        [
            TableColumn.For<Torrent>(0, "Name", 300, t => t.Name, create: () => new IconCell(), update: (e, t) =>
            {
                var (glyph, brush) = StateIcon(t.State);
                ((IconCell)e).Set(glyph, brush, t.Name, Torrents.RowFontSize, t.IsDeleted);
            }),
            C(1, "Size", 80, t => Fmt.Size(t.Size ?? t.SizeWhenDone, 0, "?"), t => t.Size ?? t.SizeWhenDone, CellAlign.Right),
            TableColumn.For<Torrent>(2, "Done", 80, t => Fmt.Percent(t.Done), t => t.Done, create: () => new ProgressCell(),
                update: (e, t) => ((ProgressCell)e).Set(t.Done, Torrents.RowFontSize)),
            C(3, "Status", 100, t => t.StatusText),
            C(4, "Seeds", 65, t => Fmt.Seeds(t.Seeds, t.SeedsTotal), t => (t.SeedsTotal, t.Seeds), CellAlign.Right),
            C(5, "Peers", 65, t => Fmt.Peers(t.Peers, t.LeechersTotal), t => (t.LeechersTotal, t.Peers), CellAlign.Right),
            C(6, "Down speed", 95, t => Fmt.SpeedOrEmpty(t.DownSpeed), t => t.DownSpeed, CellAlign.Right),
            C(7, "Up speed", 95, t => Fmt.SpeedOrEmpty(t.UpSpeed), t => t.UpSpeed, CellAlign.Right),
            C(8, "ETA", 80, t => Fmt.Eta(t.Eta), t => t.Eta, CellAlign.Right),
            C(9, "Ratio", 60, t => Fmt.Ratio(t.Ratio), t => t.Ratio ?? -1, CellAlign.Right),
            C(10, "Downloaded", 90, t => Fmt.Size(t.Downloaded ?? -1, 0, ""), t => t.Downloaded ?? -1, CellAlign.Right, false),
            C(11, "Uploaded", 90, t => Fmt.Size(t.Uploaded ?? -1, 0, ""), t => t.Uploaded ?? -1, CellAlign.Right, false),
            C(12, "Tracker", 130, t => t.Tracker ?? "", visible: false),
            C(13, "Tracker status", 130, t => t.TrackerStatus, visible: false),
            C(14, "Added on", 150, t => Date(t.AddedOn), t => t.AddedOn, visible: false),
            C(15, "Completed on", 150, t => Date(t.CompletedOn), t => t.CompletedOn, visible: false),
            C(16, "Last active", 150, t => Date(t.LastActive), t => t.LastActive, visible: false),
            C(17, "Path", 200, t => t.Path ?? "", visible: false),
            C(18, "Priority", 80, t => t.Priority is { } p ? Fmt.Priority(p) : "", t => t.Priority ?? 0, CellAlign.Center, false),
            C(19, "Size to download", 90, t => Fmt.Size(t.SizeWhenDone, 0, "?"), t => t.SizeWhenDone, CellAlign.Right, false),
            C(20, "ID", 50, t => t.Id.ToString(), t => t.Id, CellAlign.Right, false),
            C(21, "Queue position", 60, t => t.QueuePosition?.ToString() ?? "", t => t.QueueSortKey, CellAlign.Right, false),
            C(22, "Seeding time", 90, t => t.SecondsSeeding is > 0 and { } s ? Fmt.Seconds(s) : "", t => t.SecondsSeeding ?? 0, CellAlign.Right, false),
            C(23, "Size left", 90, t => Fmt.Size(t.SizeLeft), t => t.SizeLeft, CellAlign.Right, false),
            C(24, "Private", 60, t => t.IsPrivate is { } p ? Loc.T(p ? "ON" : "OFF") : "", t => t.IsPrivate == true, CellAlign.Center, false),
            C(25, "Labels", 120, t => string.Join(", ", t.Labels), visible: false)
        ]);
        Torrents.LoadLayout(_ini, "TorrentsList");
        Torrents.SelectionChanged += () =>
        {
            UpdateDetailsRequest();
            UpdateSizes();
            UpdateActions();
        };
        Torrents.SortChanged += UpdateTorrentFields;
        Torrents.RowInvoked += row => Run(async () =>
        {
            // Double click opens finished data that is reachable from here.
            if (row is Torrent t && t.Done >= 100 && t.Path is { } p && _pathMap.ToLocal(p) is not null) await OpenAsync(false);
            else await ShowPropertiesAsync(false);
        });
        WireTable(Torrents, _torrentMenu);
        Torrents.RowKeyDown += e =>
        {
            if (e.Key != VirtualKey.Enter || Torrents.CurrentRow is null || IsDown(VirtualKey.Control) || IsDown(VirtualKey.Menu)) return;
            e.Handled = true;
            Action("TorrentProps").Execute();
        };
        Filters.SelectionChanged += (_, _) =>
        {
            if (_updatingFilters || Filters.SelectedIndex < 0) return;
            _filter = _filterRows[Filters.SelectedIndex].Filter ?? _filter;
            ApplyFilter();
        };
        UpdateFilters();
    }

    private static bool IsDown(VirtualKey key) =>
        Microsoft.UI.Input.InputKeyboardSource.GetKeyStateForCurrentThread(key).HasFlag(Windows.UI.Core.CoreVirtualKeyStates.Down);

    private void WireTable(TableView table, MenuFlyout menu)
    {
        table.GotFocus += (_, _) => { if (_activeTable != table) { _activeTable = table; UpdateActions(); } };
        table.RowMenuRequested += (element, point) =>
        {
            _activeTable = table;
            UpdateActions();
            menu.ShowAt(element, new Microsoft.UI.Xaml.Controls.Primitives.FlyoutShowOptions { Position = point });
        };
        table.HeaderMenuRequested += (element, point) =>
        {
            _activeTable = table;
            var columns = new MenuFlyout();
            columns.Items.Add(Action("SetupColumns").MenuItem());
            columns.ShowAt(element, new Microsoft.UI.Xaml.Controls.Primitives.FlyoutShowOptions { Position = point });
        };
    }

    // ---- Refresh -----------------------------------------------------------------------------------

    private void UpdateTorrentFields()
    {
        if (_session is null) return;
        var fields = Torrents.Columns.Where(c => c.Visible || c.Id == Torrents.SortColumn)
            .SelectMany(c => ColumnFields.GetValueOrDefault(c.Id, [])).ToList();
        if (Grouping("LabelGrouping")) fields.Add("labels");
        if (RpcVersion < 14) fields.RemoveAll(f => f == "queuePosition");
        _session.ExtraFields = fields.Distinct().ToList();
        if (Torrents.Columns.Exists(c => c.Id == 17 && c.Visible)) _session.RequestFullInfo = true;
        _session.Refresh(true, false);
    }

    private void ApplyTorrents(IReadOnlyList<RpcObject> list)
    {
        var finished = _store.Apply(list, RpcVersion, _ini.ReadBool("Interface", "CalcAvg", true), _session!.RefreshInterval);
        if (_store.NeedsFullInfo)
        {
            _session.RequestFullInfo = true;
            _session.Refresh(true, false);
        }
        UpdateFilters();
        ApplyFilter();
        UpdateTotals();
        UpdateActions();
        if (!_ini.ReadBool("Interface", "TrayNotify", true)) return;
        foreach (var t in finished.Take(5)) _tray.Balloon(Loc.T("Download complete"), Loc.F("'%s' has finished downloading", t.Name));
    }

    private void ClearTorrents()
    {
        _store.Clear();
        Torrents.SetRows([]);
        UpdateFilters();
        UpdateDetailsRequest();
    }

    private void ApplyFilter()
    {
        var text = Search.Text.Trim();
        var rows = _store.Items.Where(t => _filter.Matches(t) && (text.Length == 0 || t.Name.Contains(text, StringComparison.CurrentCultureIgnoreCase)));
        Torrents.SetRows(rows.ToList<object>());
        UpdateSizes();
    }

    // ---- Filter pane ----------------------------------------------------------------------------------

    private bool Grouping(string key) => _ini.ReadBool("Interface", key, true);

    private void ToggleGrouping(string key)
    {
        _ini.Write("Interface", key, !Grouping(key));
        UpdateTorrentFields();
        UpdateFilters();
        ApplyFilter();
    }

    private void ClearFilterSelection()
    {
        if (_filter.Kind is FilterKind.Path or FilterKind.Label or FilterKind.Tracker) _filter = TorrentFilter.All;
    }

    private void SelectFilter(TorrentFilter filter)
    {
        _filter = filter;
        UpdateFilters();
        ApplyFilter();
    }

    private static string LastFolder(string path) => path[(path.TrimEnd('/', '\\').LastIndexOfAny(['/', '\\']) + 1)..];

    private void UpdateFilters()
    {
        var items = _store.Items;
        var rows = new List<(TorrentFilter? Filter, string Text, int Count, string Glyph)>();
        (FilterKind Kind, string Text, string Glyph)[] states =
        [
            (FilterKind.All, "All torrents", "\uE8FD"), (FilterKind.Downloading, "Downloading", "\uE896"), (FilterKind.Completed, "Completed", "\uE73E"),
            (FilterKind.Active, "Active", "\uE945"), (FilterKind.Inactive, "Inactive", "\uE708"), (FilterKind.Stopped, "Stopped", "\uE71A"),
            (FilterKind.Error, "Error", "\uE783"), (FilterKind.Waiting, "Waiting", "\uE823")
        ];
        foreach (var (kind, text, glyph) in states)
        {
            var f = new TorrentFilter(kind);
            rows.Add((f, Loc.T(text), items.Count(f.Matches), glyph));
        }
        if (Grouping("FolderGrouping"))
        {
            var groups = items.Where(t => !string.IsNullOrEmpty(t.Path)).GroupBy(t => t.Path!).ToList();
            var duplicates = groups.GroupBy(g => LastFolder(g.Key)).Where(g => g.Count() > 1).Select(g => g.Key).ToHashSet();
            Append(FilterKind.Path, "\uE8B7", groups.Select(g => (g.Key, duplicates.Contains(LastFolder(g.Key)) ? g.Key : LastFolder(g.Key), g.Count())));
        }
        if (Grouping("LabelGrouping"))
            Append(FilterKind.Label, "\uE8EC", items.SelectMany(t => t.Labels.Distinct()).GroupBy(l => l).Select(g => (g.Key, g.Key, g.Count())));
        if (Grouping("TrackerGrouping"))
            Append(FilterKind.Tracker, "\uE774", items.Where(t => t.Tracker is not null).GroupBy(t => t.Tracker!).Select(g => (g.Key, g.Key, g.Count())));

        // The chosen group may have disappeared together with its last torrent.
        if (items.Count > 0 && !rows.Exists(r => r.Filter == _filter)) _filter = TorrentFilter.All;
        _updatingFilters = true;
        try
        {
            if (!rows.Select(r => (r.Filter, r.Text)).SequenceEqual(_filterRows.Select(r => (r.Filter, r.Text.Text))))
            {
                _filterRows.Clear();
                Filters.Items.Clear();
                foreach (var r in rows)
                {
                    var row = FilterRow(r.Filter, r.Text, r.Glyph);
                    _filterRows.Add(row);
                    Filters.Items.Add(row.Item);
                }
            }
            for (var i = 0; i < rows.Count; i++) _filterRows[i].Count.Text = rows[i].Count.ToString();
            var index = _filterRows.FindIndex(r => r.Filter == _filter);
            if (Filters.SelectedIndex != index) Filters.SelectedIndex = index;
        }
        finally { _updatingFilters = false; }

        void Append(FilterKind kind, string glyph, IEnumerable<(string Value, string Text, int Count)> groups)
        {
            var list = groups.OrderBy(g => g.Text, StringComparer.CurrentCultureIgnoreCase).ToList();
            if (list.Count == 0) return;
            rows.Add((null, "", 0, ""));
            rows.AddRange(list.Select(g => ((TorrentFilter?)new TorrentFilter(kind, g.Value), g.Text, g.Count, glyph)));
        }
    }

    private static (TorrentFilter? Filter, ListViewItem Item, TextBlock Text, TextBlock Count) FilterRow(TorrentFilter? filter, string text, string glyph)
    {
        var label = new TextBlock { Text = text, TextTrimming = TextTrimming.CharacterEllipsis };
        var count = new TextBlock { Foreground = Ui.Brush("TextFillColorSecondaryBrush"), FontSize = 12, VerticalAlignment = VerticalAlignment.Center };
        var item = new ListViewItem { MinHeight = 28, Padding = new Thickness(12, 0, 10, 0), HorizontalContentAlignment = HorizontalAlignment.Stretch };
        if (filter is null)
        {
            item.MinHeight = 9;
            item.IsEnabled = false;
            item.IsTabStop = false;
            item.Content = new Border { Height = 1, Background = Ui.Brush("DividerStrokeColorDefaultBrush") };
            Microsoft.UI.Xaml.Automation.AutomationProperties.SetAccessibilityView(item, Microsoft.UI.Xaml.Automation.Peers.AccessibilityView.Raw);
            return (filter, item, label, count);
        }
        var g = new Grid { ColumnSpacing = 8 };
        g.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
        g.ColumnDefinitions.Add(new ColumnDefinition());
        g.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
        g.Children.Add(new FontIcon { Glyph = glyph, FontSize = 13 });
        Grid.SetColumn(label, 1);
        Grid.SetColumn(count, 2);
        g.Children.Add(label);
        g.Children.Add(count);
        item.Content = g;
        Microsoft.UI.Xaml.Automation.AutomationProperties.SetName(item, text);
        ToolTipService.SetToolTip(item, filter.Kind == FilterKind.Path ? filter.Value : text);
        return (filter, item, label, count);
    }
}
