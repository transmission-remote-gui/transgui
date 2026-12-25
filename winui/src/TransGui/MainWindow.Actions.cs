using System.Text.Json.Nodes;
using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Controls;
using Microsoft.UI.Xaml.Input;
using TransGui.Controls;
using TransGui.Core;
using TransGui.Dialogs;
using TransGui.Services;
using Windows.System;

namespace TransGui;

public sealed partial class MainWindow
{
    private readonly Dictionary<string, AppAction> _actions = new(StringComparer.OrdinalIgnoreCase);
    private readonly MenuFlyout _torrentMenu = new(), _fileMenu = new(), _peerMenu = new(), _trackerMenu = new(), _filterMenu = new();
    private readonly MenuFlyoutSubItem _connectMenu = new();
    private readonly MenuFlyout _connectFlyout = new();

    private AppAction Action(string id) => _actions[id];

    private void Add(string id, string caption, Action execute, string shortcut = "", string glyph = "", Func<bool>? can = null, Func<bool>? check = null)
    {
        // Shortcuts can be overridden in the settings file, as in the original application.
        var custom = _ini.ReadString("Shortcuts", id, "?");
        _actions[id] = new AppAction(id, caption, execute, custom == "?" ? shortcut : custom, glyph, can, check);
    }

    private void Add(string id, string caption, Func<Task> execute, string shortcut = "", string glyph = "", Func<bool>? can = null) =>
        Add(id, caption, () => Run(execute), shortcut, glyph, can);

    private void InitActions()
    {
        bool Rpc(int v) => Connected && RpcVersion >= v;
        bool Sel() => Connected && Torrents.SelectedRows.Any();
        bool SelRpc(int v) => Sel() && RpcVersion >= v;

        Add("NewConnection", "New connection...", () => ManageConnectionsAsync(true), glyph: "\uE710");
        Add("ConnOptions", "Manage connections...", () => ManageConnectionsAsync(false), glyph: "\uE713");
        Add("Disconnect", "Disconnect from Transmission", UserDisconnect, glyph: "\uE8CD", can: () => _session is not null || _reconnectTimer?.IsRunning == true);
        Add("AddTorrent", "Add torrent...", PickTorrentsAsync, "Ins", "\uE710", () => Connected);
        Add("AddLink", "Add torrent link...", AddLinkAsync, "Ctrl+Ins", "\uE71B", () => Connected);
        Add("StartTorrent", "Start", () => TorrentCommandAsync("torrent-start"), "F3", "\uE768", Sel);
        Add("ForceStartTorrent", "Force start", () => TorrentCommandAsync("torrent-start-now"), "Shift+F3", "\uEB9D", () => SelRpc(14));
        Add("StartAllTorrents", "Start all torrents", () => RequestAsync("torrent-start"), "Ctrl+F3", can: () => Connected);
        Add("StopTorrent", "Stop", () => TorrentCommandAsync("torrent-stop"), "F4", "\uE71A", Sel);
        Add("StopAllTorrents", "Stop all torrents", () => RequestAsync("torrent-stop"), "Ctrl+F4", can: () => Connected);
        Add("RemoveTorrent", "Remove", () => _activeTable == _trackers ? RemoveTrackerAsync() : RemoveTorrentsAsync(false), "Del", "\uE74D", Sel);
        Add("RemoveTorrentAndData", "Remove torrent and Data", () => RemoveTorrentsAsync(true), "Shift+Del", "\uE74D", Sel);
        Add("SetHighPriority", "High priority", () => SetPriorityAsync(1), "Ctrl+H", "\uE74A", Sel);
        Add("SetNormalPriority", "Normal priority", () => SetPriorityAsync(0), "Ctrl+N", "\uE738", Sel);
        Add("SetLowPriority", "Low priority", () => SetPriorityAsync(-1), "Ctrl+L", "\uE74B", Sel);
        Add("QMoveTop", "Move top", () => TorrentCommandAsync("queue-move-top"), "Ctrl+Shift+1", "\uE898", () => SelRpc(14));
        Add("QMoveUp", "Move up", () => TorrentCommandAsync("queue-move-up"), "Ctrl+1", "\uE74A", () => SelRpc(14));
        Add("QMoveDown", "Move down", () => TorrentCommandAsync("queue-move-down"), "Ctrl+2", "\uE74B", () => SelRpc(14));
        Add("QMoveBottom", "Move bottom", () => TorrentCommandAsync("queue-move-bottom"), "Ctrl+Shift+2", "\uE896", () => SelRpc(14));
        Add("ReannounceTorrent", "Reannounce (get more peers)", () => TorrentCommandAsync("torrent-reannounce"), "Ctrl+R", "\uE716", () => SelRpc(5));
        Add("VerifyTorrent", "Verify", VerifyAsync, glyph: "\uE9D5", can: Sel);
        Add("MoveTorrent", "Set data location...", MoveTorrentsAsync, "F6", "\uE8DE", () => SelRpc(6));
        Add("SetLabels", "Set labels...", SetLabelsAsync, "F7", "\uE8EC", () => SelRpc(16));
        Add("Rename", "Rename", RenameAsync, "F2", "\uE8AC", () => SelRpc(15));
        Add("TorrentProps", "Properties...", () => ShowPropertiesAsync(false), "Alt+Enter", "\uE946", Sel);
        Add("CopyMagnet", "Copy Magnet Link(s)", CopyMagnetsAsync, glyph: "\uE8C8", can: () => SelRpc(7));
        Add("Export", "Export settings...", ExportSettingsAsync, glyph: "\uEDE1");
        Add("Import", "Import settings...", ImportSettingsAsync, glyph: "\uE8B5");
        Add("Exit", "Exit", Exit, "Alt+X");

        Add("SelectAll", "Select all", () => _activeTable.SelectAll(), "Ctrl+A", "\uE8B3");
        Add("SetupColumns", "Setup columns...", SetupColumnsAsync, glyph: "\uE9E9");
        Add("FolderGrouping", "Folder grouping", () => ToggleGrouping("FolderGrouping"), check: () => Grouping("FolderGrouping"));
        Add("LabelGrouping", "Label grouping", () => ToggleGrouping("LabelGrouping"), check: () => Grouping("LabelGrouping"));
        Add("TrackerGrouping", "Tracker grouping", () => ToggleGrouping("TrackerGrouping"), check: () => Grouping("TrackerGrouping"));
        Add("FilterPane", "Filter pane", () => Toggle("FilterPane"), "F11", check: () => Shows("FilterPane"));
        Add("InfoPane", "Info pane", () => Toggle("InfoPane"), "F12", check: () => Shows("InfoPane"));
        Add("ToolbarShow", "Toolbar", () => Toggle("Toolbar"), "Ctrl+F11", check: () => Shows("Toolbar"));
        Add("BigToolbar", "Big Toolbar", () => Toggle("BigToolbar", false), check: () => _ini.ReadBool("MainForm", "BigToolbar"));
        Add("MenuShow", "Menu", () => Toggle("Menu"), "Ctrl+F12", check: () => Shows("Menu"));
        Add("StatusBar", "Status bar", () => Toggle("StatusBar"), check: () => Shows("StatusBar"));
        Add("StatusBarSizes", "Status bar - Sizes", () => Toggle("StatusBarSizes"), check: () => Shows("StatusBarSizes"));

        Add("DaemonOptions", "Transmission options...", DaemonOptionsAsync, "F9", "\uE912", () => Connected);
        Add("Options", "Application options...", ShowOptionsAsync, "Ctrl+F9", "\uE713");
        Add("AltSpeed", "Use alternate bandwidth settings", () => Run(async () =>
            await SetSessionAsync(new JsonObject { ["alt-speed-enabled"] = _sessionInfo?.Bool("alt-speed-enabled") != true })),
            "F8", "\uEC48", () => Rpc(5), () => _sessionInfo?.Bool("alt-speed-enabled") == true);
        Add("UpdateBlocklist", "Update blocklist", UpdateBlocklistAsync, glyph: "\uE895",
            can: () => Rpc(5) && _sessionInfo?.Bool("blocklist-enabled") == true);
        Add("UpdateGeoIP", "Update GeoIP database", () => DownloadGeoIpAsync(false), glyph: "\uE774");
        Add("CheckNewVersion", "Check for updates", () => CheckVersionAsync(true), glyph: "\uE777");
        Add("About", "About", () => new AboutDialog().ShowAsync());

        Add("OpenFile", "Open", () => OpenAsync(false), glyph: "\uE8E5", can: Sel);
        Add("OpenContainingFolder", "Open containing folder", () => OpenAsync(true), "Ctrl+Enter", "\uE838", Sel);
        Add("CopyPath", "Copy file path to clipboard", CopyFilePaths, glyph: "\uE8C8", can: () => SelectedFiles.Count > 0);
        Add("SetNotDownload", "Don't download", () => SetFilesWantedAsync(SelectedFiles, false), "Ctrl+I", "\uE711", () => Connected && SelectedFiles.Count > 0);
        Add("ResolveHost", "Resolve host name", () => TogglePeerOption("ResolveHost", true), check: () => PeerOption("ResolveHost", true));
        Add("ResolveCountry", "Resolve country", () => TogglePeerOption("ResolveCountry", false), check: () => PeerOption("ResolveCountry", false));
        Add("ShowCountryFlag", "Show country flag", () => TogglePeerOption("ShowCountryFlag", true), can: () => PeerOption("ResolveCountry", false), check: () => PeerOption("ShowCountryFlag", true));
        Add("AddTracker", "Add tracker...", AddTrackerAsync, glyph: "\uE710", can: () => SelRpc(10));
        Add("EditTracker", "Edit tracker...", EditTrackerAsync, glyph: "\uE70F", can: () => SelRpc(10) && _trackers.CurrentRow is not null);
        Add("DelTracker", "Remove tracker", RemoveTrackerAsync, glyph: "\uE74D", can: () => SelRpc(10) && _trackers.CurrentRow is not null);
        Add("AdvEditTrackers", "Modify trackers...", () => ShowPropertiesAsync(true), glyph: "\uE8A1", can: () => SelRpc(10));

        // Not in any menu: search, details tabs and status filters.
        Add("Search", "Search", () => { if (!Shows("Toolbar")) Toggle("Toolbar"); Search.Focus(FocusState.Keyboard); }, "Alt+S|Ctrl+F");
        string[] tabKeys = ["Alt+G", "Alt+K", "Alt+P", "Alt+F", "Alt+T"];
        for (var i = 0; i < tabKeys.Length; i++)
        {
            var tab = i;
            Add("InfoTab" + i, "", () => InfoTabs.SelectedItem = InfoTabs.Items[tab], tabKeys[i]);
        }
        for (var i = 0; i < 8; i++)
        {
            var filter = i;
            Add("Filter" + i, "", () => SelectFilter(new TorrentFilter((FilterKind)filter)), "Alt+" + (i + 1));
        }

        BuildMenus();
        BuildToolbar();
        foreach (var a in _actions.Values)
            foreach (var (key, modifiers) in a.Keys()) AddAccelerator(a, key, modifiers);
    }

    private void AddAccelerator(AppAction action, VirtualKey key, VirtualKeyModifiers modifiers)
    {
        var k = new KeyboardAccelerator { Key = key, Modifiers = modifiers };
        k.Invoked += (_, e) =>
        {
            // Open dialogs and text fields keep their own editing keys.
            if (AppDialog.IsOpen) return;
            var editing = FocusManager.GetFocusedElement(Root.XamlRoot) is TextBox or PasswordBox;
            if (editing && !(modifiers.HasFlag(VirtualKeyModifiers.Menu) || key is >= VirtualKey.F1 and <= VirtualKey.F24)) return;
            e.Handled = true;
            action.Execute();
        };
        Root.KeyboardAccelerators.Add(k);
    }

    private void UpdateActions()
    {
        foreach (var a in _actions.Values) a.Update();
    }

    // ---- Menus -----------------------------------------------------------------------------------

    private void Fill(IList<MenuFlyoutItemBase> items, string ids)
    {
        foreach (var id in ids.Split(' ', StringSplitOptions.RemoveEmptyEntries))
            items.Add(id == "|" ? new MenuFlyoutSeparator() : id switch
            {
                "Priority" => Sub("Priority", "\uE8CB", "SetHighPriority SetNormalPriority SetLowPriority"),
                "Queue" => Sub("Queue", "\uE8FD", "QMoveTop QMoveUp QMoveDown QMoveBottom"),
                "UserMenu" => UserMenu(),
                "ConnectMenu" => _connectMenu,
                _ => Action(id).MenuItem()
            });
    }

    private MenuFlyoutSubItem Sub(string caption, string glyph, string ids)
    {
        var s = new MenuFlyoutSubItem { Text = Loc.T(caption), Icon = new FontIcon { Glyph = glyph } };
        Fill(s.Items, ids);
        return s;
    }

    private MenuBarItem TopMenu(string caption, string ids)
    {
        var m = new MenuBarItem { Title = Loc.T(caption) };
        Fill(m.Items, ids);
        return m;
    }

    private void BuildMenus()
    {
        _connectMenu.Text = Loc.T("Connect to Transmission");
        _connectMenu.Icon = new FontIcon { Glyph = "\uE703" };
        MainMenu.Items.Add(TopMenu("Torrent", "ConnectMenu Disconnect | AddTorrent AddLink | StartTorrent ForceStartTorrent StartAllTorrents StopTorrent StopAllTorrents | " +
            "RemoveTorrent RemoveTorrentAndData | Priority Queue ReannounceTorrent VerifyTorrent MoveTorrent SetLabels Rename CopyMagnet TorrentProps | Export Import | Exit"));
        MainMenu.Items.Add(TopMenu("View", "SelectAll SetupColumns | FolderGrouping LabelGrouping TrackerGrouping | FilterPane InfoPane ToolbarShow BigToolbar MenuShow StatusBar StatusBarSizes"));
        MainMenu.Items.Add(TopMenu("Tools", "DaemonOptions Options | AltSpeed UpdateBlocklist UpdateGeoIP"));
        var help = TopMenu("Help", "CheckNewVersion");
        var site = new MenuFlyoutItem { Text = Loc.T("Visit home page") };
        site.Click += (_, _) => Run(() => { Shell.OpenUrl(HomePage); return Task.CompletedTask; });
        help.Items.Add(site);
        help.Items.Add(new MenuFlyoutSeparator());
        help.Items.Add(Action("About").MenuItem());
        MainMenu.Items.Add(help);

        var user = _ini.ReadString("UserMenu", "Caption1").Length > 0 ? "UserMenu " : "";
        Fill(_torrentMenu.Items, $"OpenFile OpenContainingFolder {user}| StartTorrent ForceStartTorrent StopTorrent | RemoveTorrent RemoveTorrentAndData | " +
            "Priority Queue | ReannounceTorrent VerifyTorrent CopyMagnet | MoveTorrent SetLabels Rename | TorrentProps SetupColumns");
        Fill(_fileMenu.Items, $"OpenFile OpenContainingFolder {user}Rename CopyPath | SetHighPriority SetNormalPriority SetLowPriority | SetNotDownload | SelectAll SetupColumns");
        Fill(_peerMenu.Items, "ResolveHost ResolveCountry ShowCountryFlag | SetupColumns");
        Fill(_trackerMenu.Items, "AddTracker EditTracker AdvEditTrackers DelTracker | SetupColumns");
        Fill(_filterMenu.Items, "FolderGrouping LabelGrouping TrackerGrouping");
        FilterPane.ContextFlyout = _filterMenu;
    }

    private MenuFlyoutSubItem UserMenu()
    {
        var menu = new MenuFlyoutSubItem { Text = Loc.T("User Menu"), Icon = new FontIcon { Glyph = "\uE77B" } };
        for (var i = 1; _ini.ReadString("UserMenu", "Caption" + i) is { Length: > 0 } caption; i++)
        {
            if (caption == "-") { menu.Items.Add(new MenuFlyoutSeparator()); continue; }
            var (exe, args) = (_ini.ReadString("UserMenu", "ExeName" + i), _ini.ReadString("UserMenu", "Params" + i));
            var item = new MenuFlyoutItem { Text = caption };
            item.Click += (_, _) => Run(() => OpenAsync(false, exe, args));
            menu.Items.Add(item);
        }
        return menu;
    }

    private void RebuildConnectMenus()
    {
        foreach (var items in new[] { _connectMenu.Items, _connectFlyout.Items })
        {
            items.Clear();
            foreach (var name in Connection.Names(_ini))
            {
                var item = new RadioMenuFlyoutItem { Text = name, IsChecked = name == _connectionName, GroupName = "hosts" + items.GetHashCode() };
                item.Click += (_, _) => { ConnectTo(name); RebuildConnectMenus(); };
                items.Add(item);
            }
            if (items.Count > 0) items.Add(new MenuFlyoutSeparator());
            foreach (var (text, isNew) in new[] { ("New connection...", true), ("Manage connections...", false) })
            {
                var item = new MenuFlyoutItem { Text = Loc.T(text) };
                item.Click += (_, _) => Run(() => ManageConnectionsAsync(isNew));
                items.Add(item);
            }
        }
    }

    private void BuildToolbar()
    {
        var connect = new SplitButton
        {
            Content = new FontIcon { Glyph = "\uE703", FontSize = 16 }, Flyout = _connectFlyout, Padding = new Thickness(9, 7, 9, 7),
            BorderThickness = new Thickness(0), Background = new Microsoft.UI.Xaml.Media.SolidColorBrush(Microsoft.UI.Colors.Transparent)
        };
        ToolTipService.SetToolTip(connect, Loc.T("Connect to Transmission"));
        Microsoft.UI.Xaml.Automation.AutomationProperties.SetName(connect, Loc.T("Connect to Transmission"));
        connect.Click += (_, _) =>
        {
            if (_connectionName.Length > 0) ConnectTo(_connectionName);
            else Run(() => ManageConnectionsAsync(Connection.Names(_ini).Count == 0));
        };
        Tools.Children.Add(connect);
        foreach (var id in "| AddTorrent AddLink | StartTorrent StopTorrent RemoveTorrent | QMoveUp QMoveDown | AltSpeed | DaemonOptions Options".Split(' '))
            Tools.Children.Add(id == "|"
                ? new Border { Width = 1, Margin = new Thickness(6, 6, 6, 6), Background = Ui.Brush("DividerStrokeColorDefaultBrush") }
                : Action(id).ToolbarButton());
        Search.PlaceholderText = Loc.T("Search") + " (Alt+S)";
        Search.TextChanged += (_, _) => ApplyFilter();
    }

    private async Task SetupColumnsAsync()
    {
        var table = _activeTable;
        if (!await new ColumnsDialog(table).ConfirmAsync()) return;
        table.SaveLayout(_ini, table == Torrents ? "TorrentsList" : table == _peers ? "PeerList" : table == _trackers ? "TrackersList" : "FilesList");
        _ini.Save();
        if (table == Torrents) UpdateTorrentFields();
    }

    // ---- Torrent commands ---------------------------------------------------------------------------

    private List<Torrent> SelectedTorrents => Torrents.SelectedRows.Cast<Torrent>().ToList();

    private JsonArray SelectedIds() => DaemonSession.IdArray(SelectedTorrents.Select(t => t.Id));

    private Task TorrentCommandAsync(string method) => RequestAsync(method, new JsonObject { ["ids"] = SelectedIds() });

    private async Task RemoveTorrentsAsync(bool withData)
    {
        var list = SelectedTorrents;
        if (list.Count == 0) return;
        var ids = DaemonSession.IdArray(list.Select(t => t.Id));
        var text = list.Count == 1
            ? Loc.F(withData ? "Are you sure to remove torrent '%s' and all associated DATA?" : "Are you sure to remove torrent '%s'?", list[0].Name)
            : Loc.F(withData ? "Are you sure to remove %d selected torrents and all their associated DATA?" : "Are you sure to remove %d selected torrents?", list.Count);
        if (!await Message.AskAsync(text)) return;
        var args = new JsonObject { ["ids"] = ids };
        if (withData) args["delete-local-data"] = true;
        if (await RequestAsync("torrent-remove", args) is null) return;
        foreach (var t in list) t.IsDeleted = true;
        Torrents.RefreshVisible();
    }

    private async Task VerifyAsync()
    {
        var list = SelectedTorrents;
        var args = new JsonObject { ["ids"] = SelectedIds() };
        var text = list.Count == 1
            ? Loc.F("Torrent verification may take a long time.\nAre you sure to start verification of torrent '%s'?", list[0].Name)
            : Loc.F("Torrents verification may take a long time.\nAre you sure to start verification of %d torrents?", list.Count);
        if (await Message.AskAsync(text)) await RequestAsync("torrent-verify", args);
    }

    private Task SetPriorityAsync(int priority)
    {
        if (_activeTable == _files.View && SelectedFiles.Count > 0) return SetFilePriorityAsync(SelectedFiles, priority);
        return RequestAsync("torrent-set", new JsonObject { ["ids"] = SelectedIds(), ["bandwidthPriority"] = priority });
    }

    private async Task MoveTorrentsAsync()
    {
        var ids = SelectedIds();
        var history = new FolderHistory(_ini, _connectionName);
        var current = SelectedTorrents[0].Path is { Length: > 0 } p ? p : history.Last("LastMoveDir");
        var d = new MoveTorrentDialog(history, _pathMap, current);
        if (!await d.ConfirmAsync()) return;
        if (await RequestAsync("torrent-set-location", new JsonObject { ["ids"] = ids, ["location"] = d.Folder, ["move"] = d.MoveData },
                TimeSpan.FromMinutes(5)) is null) return;
        history.Touch(d.Folder);
        history.Save("LastMoveDir", d.Folder);
        _session?.RequestFullInfo = true;
    }

    private async Task SetLabelsAsync()
    {
        var ids = SelectedIds();
        var labels = SelectedTorrents.SelectMany(t => t.Labels).Distinct().Order(StringComparer.CurrentCultureIgnoreCase);
        var text = await new InputDialog("Set labels",
            "This will overwrite any existing labels.\nYou can set multiple labels separated by a comma or leave empty to clear labels.",
            string.Join(", ", labels)).AskAsync();
        if (text is null) return;
        var list = text.Split(',', StringSplitOptions.RemoveEmptyEntries | StringSplitOptions.TrimEntries).Distinct().Order(StringComparer.CurrentCultureIgnoreCase);
        await RequestAsync("torrent-set", new JsonObject { ["ids"] = ids, ["labels"] = new JsonArray([.. list.Select(l => (JsonNode)l)]) });
    }

    private async Task RenameAsync()
    {
        int id;
        string path, name;
        if (_activeTable == _files.View && _files.View.CurrentRow is FileNode f) (id, path, name) = (_files.Tree.TorrentId, f.Path, f.Name);
        else if (Torrents.CurrentRow is Torrent t) (id, path, name) = (t.Id, t.Name, t.Name);
        else return;
        var stem = name.LastIndexOf('.') is var dot and > 0 && _activeTable == _files.View ? dot : -1;
        var result = await new InputDialog("Rename", "Name:", name, "Rename",
            s => s.Length == 0 || s is "." or ".." || s.Contains('/') ? "Invalid name specified." : null, stem).AskAsync();
        if (result is null || result == name) return;
        await RequestAsync("torrent-rename-path", new JsonObject { ["ids"] = new JsonArray(id), ["path"] = path, ["name"] = result });
    }

    private async Task ShowPropertiesAsync(bool trackers)
    {
        if (Torrents.CurrentRow is not Torrent t || _session is not { } s) return;
        var ids = SelectedTorrents.Select(x => x.Id).ToList();
        if (trackers) ids = [t.Id];
        var list = await s.GetTorrentsAsync([t.Id], TorrentPropertiesDialog.Fields.Where(f => s.RpcVersion >= 10 || !f.StartsWith("seedIdle")));
        if (list.Count > 0) await new TorrentPropertiesDialog(list[0], ids, s, trackers).ShowAsync();
    }

    private async Task CopyMagnetsAsync()
    {
        if (_session is not { } s) return;
        var list = await s.GetTorrentsAsync(SelectedTorrents.Select(t => t.Id), ["id", "magnetLink"]);
        SetClipboard(string.Join("\r\n", list.Select(t => t.Str("magnetLink"))));
    }

    private void SetClipboard(string text)
    {
        // Our own links must not come back through the clipboard monitor.
        RememberClipboardLink(text);
        var data = new Windows.ApplicationModel.DataTransfer.DataPackage();
        data.SetText(text);
        Windows.ApplicationModel.DataTransfer.Clipboard.SetContent(data);
        Windows.ApplicationModel.DataTransfer.Clipboard.Flush();
    }

    // ---- Opening downloaded data ------------------------------------------------------------------------

    private string MapToLocal(string remote)
    {
        if (_pathMap.ToLocal(remote) is { } local && !local.Contains('"')) return local;
        // A daemon on this computer needs no mapping.
        if (Path.IsPathFullyQualified(remote) && !remote.Contains('"') && Path.Exists(remote)) return Path.GetFullPath(remote);
        throw new IOException(Loc.T("Unable to find path mapping.\nUse the application's options to setup path mappings."));
    }

    private async Task OpenAsync(bool containingFolder, string? program = null, string? parameters = null)
    {
        string remote;
        var isFolder = false;
        if (_activeTable == _files.View && _files.View.CurrentRow is FileNode f)
            (remote, isFolder) = (_files.Tree.FullPath(f), f.IsFolder);
        else
        {
            if (Torrents.CurrentRow is not Torrent t || _session is not { } s) return;
            var list = await s.GetTorrentsAsync([t.Id], ["id", "files", "downloadDir"]);
            if (list.Count == 0) return;
            var files = list[0].Objects("files").Select(x => x.Str("name")).ToList();
            var top = FileTree.TopLevelPath(files);
            remote = top.Length > 0 ? PathMapper.Combine(list[0].Str("downloadDir"), top) : list[0].Str("downloadDir");
            isFolder = files.Count != 1;
        }
        var local = MapToLocal(remote);
        if (program is not null)
        {
            Shell.Execute(program, string.IsNullOrEmpty(parameters) ? $"\"{local}\"" : parameters.Replace("%s", local));
            return;
        }
        // An unfinished file may still carry the .part suffix.
        if (!isFolder && !File.Exists(local) && File.Exists(local + ".part")) local += ".part";
        if (!containingFolder)
        {
            Shell.Execute(local, "");
            return;
        }
        var manager = _ini.ReadString("Interface", "FileManagerDefault", "explorer.exe");
        var format = _ini.ReadString("Interface", "FileManagerDefaultParam", "/select,\"%s\"");
        Shell.Execute(manager, format.Replace("%s", local));
    }

    // ---- Session commands ---------------------------------------------------------------------------------

    private async Task SetSessionAsync(JsonObject args)
    {
        if (await RequestAsync("session-set", args, refresh: false) is not null) _session?.Refresh(false, false, true);
    }

    private async Task DaemonOptionsAsync()
    {
        if (_session is not { } s) return;
        var info = new RpcObject(await s.Client.SendAsync("session-get", ct: s.Token));
        await new DaemonOptionsDialog(info, s).ShowAsync();
    }

    private async Task UpdateBlocklistAsync()
    {
        if (await RequestAsync("blocklist-update", null, TimeSpan.FromMinutes(3), false) is { } r)
            await Message.ShowAsync(Loc.F("The block list has been updated successfully.\nThe list entries count: %d.", r.Int("blocklist-size")));
    }
}
