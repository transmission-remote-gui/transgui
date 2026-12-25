using System.Text.Json.Nodes;
using Microsoft.UI.Dispatching;
using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Controls;
using TransGui.Controls;
using TransGui.Core;
using TransGui.Dialogs;
using TransGui.Services;

namespace TransGui;

public sealed partial class MainWindow : ISessionSink
{
    private DaemonSession? _session;
    private RpcObject? _sessionInfo;
    private string _connectionName = "";
    private Connection _connection = new();
    private PathMapper _pathMap = new("");
    private string? _askedPassword;
    private DispatcherQueueTimer? _reconnectTimer;
    private DispatcherQueueTimer _busyTimer = null!;
    private int _reconnectDelay, _reconnectLeft;
    private bool _wasConnected;
    private int _connectAttempt;

    private bool Connected => _session is { Connected: true };
    private int RpcVersion => _session?.RpcVersion ?? 0;

    private void InitConnection()
    {
        _connectionName = _ini.ReadString("Hosts", "CurHost");
        ConnectionTitle.Text = Loc.T("Connection error occurred:");
        ConnectionButtons.Children.Add(Ui.Button("Retry", () => ConnectTo(_connectionName, true)));
        ConnectionButtons.Children.Add(Ui.Button("Manage connections...", () => Run(() => ManageConnectionsAsync(false))));
        ConnectionButtons.Children.Add(Ui.Button("Cancel", UserDisconnect));
        _busyTimer = DispatcherQueue.CreateTimer();
        _busyTimer.Interval = TimeSpan.FromMilliseconds(500);
        _busyTimer.Tick += (_, _) =>
        {
            // Only slow answers are worth an indicator.
            Busy.IsActive = _session is { } s && (!s.Connected || s.Client.PendingFor > TimeSpan.FromSeconds(1));
            DetailsBusy.IsActive = Connected && _session!.DetailsPending && _session.Client.PendingFor > TimeSpan.FromSeconds(0.7);
        };
        _busyTimer.Start();
        RebuildConnectMenus();
        ShowConnectionState();
    }

    private void ConnectTo(string name, bool reconnect = false) => Run(async () =>
    {
        var attempt = ++_connectAttempt;
        CloseSession();
        var names = Connection.Names(_ini);
        if (!names.Contains(name))
        {
            if (names.Count == 0) { await ManageConnectionsAsync(true); return; }
            name = names[0];
        }
        if (name != _connectionName || !reconnect)
        {
            (_askedPassword, _wasConnected, _reconnectDelay) = (null, false, 0);
            ClearFilterSelection();
        }
        _connectionName = name;
        _connection = Connection.Load(_ini, name);
        _pathMap = new PathMapper(_connection.PathMap);
        _ini.Write("Hosts", "CurHost", name);

        var password = _connection.Password == Connection.AskPassword ? null : Secret.Decode(_connection.Password);
        if (password is null)
        {
            _askedPassword ??= await new PasswordDialog(name).AskAsync();
            // Another connection may have been started while the prompt was open.
            if (attempt != _connectAttempt) return;
            if (_askedPassword is null) { ShowConnectionState(); return; }
            password = _askedPassword;
        }
        _session = new DaemonSession(new RpcClient(_connection.ToEndpoint(_ini, password)), this);
        UpdateRefreshInterval();
        UpdateTorrentFields();
        UpdateDetailsRequest();
        ShowConnectionState();
        RebuildConnectMenus();
        await _session.RunAsync();
    });

    private void CloseSession()
    {
        _reconnectTimer?.Stop();
        ConnectionPanel.Visibility = Visibility.Collapsed;
        _session?.Dispose();
        _session = null;
        _sessionInfo = null;
        ClearTorrents();
    }

    private void Disconnect()
    {
        _connectAttempt++;
        CloseSession();
        if (!_shutdown) ShowConnectionState();
    }

    private void UserDisconnect()
    {
        _askedPassword = null;
        Disconnect();
    }

    private void ShowConnectionState()
    {
        var title = AppEnvironment.AppName;
        if (Connected)
        {
            StatusInfo.Content = Loc.F("Transmission%s at %s:%s", " " + _session!.DaemonVersion, _connection.Host, _connection.Port.ToString());
            title = $"{_connectionName} - {title}";
        }
        else StatusInfo.Content = Loc.T(_session is not null ? "Connecting to daemon..." : "Disconnected");
        Title = AppTitle.Title = title;
        if (!Connected) UpdateTotals();
        UpdateActions();
    }

    private async Task ManageConnectionsAsync(bool createNew)
    {
        var before = Connection.Load(_ini, _connectionName);
        var d = new ConnectionsDialog(_ini, _connectionName, createNew);
        if (!await d.ConfirmAsync()) return;
        RebuildConnectMenus();
        if (d.SelectedName != _connectionName || !Connected || Connection.Load(_ini, d.SelectedName) != before) ConnectTo(d.SelectedName);
    }

    /// <summary>Sends a request for a user command. Returns null when it could not be done.</summary>
    private async Task<RpcObject?> RequestAsync(string method, JsonObject? args = null, TimeSpan? timeout = null, bool refresh = true)
    {
        if (_session is not { Connected: true } s) return null;
        try
        {
            var result = new RpcObject(await s.Client.SendAsync(method, args, timeout, s.Token));
            if (refresh) s.Refresh();
            return result;
        }
        catch (RpcException e) when (s == _session)
        {
            await Message.ShowAsync(e.Message, Loc.T("Error"));
            return null;
        }
        catch (Exception) when (s != _session) { return null; }
    }

    // ---- ISessionSink ------------------------------------------------------------------------------

    void ISessionSink.OnSession(RpcObject session)
    {
        var first = _sessionInfo is null;
        _sessionInfo = session;
        if (first)
        {
            _wasConnected = true;
            _reconnectDelay = 0;
            UpdateTorrentFields();
            ShowConnectionState();
            ProcessSources();
        }
        else UpdateActions();
        UpdateTotals();
    }

    void ISessionSink.OnTorrents(IReadOnlyList<RpcObject> torrents) => ApplyTorrents(torrents);

    void ISessionSink.OnDetails(DetailsKind kind, int torrentId, RpcObject? data) => ApplyDetails(kind, torrentId, data);

    void ISessionSink.OnFatalError(RpcException error)
    {
        var authentication = error.Message.StartsWith("401", StringComparison.Ordinal);
        if (authentication) _askedPassword = null;
        var reconnect = error.IsTransport && (_connection.AutoReconnect || _wasConnected);
        CloseSession();
        ConnectionError.Text = error.Message;
        ConnectionPanel.Visibility = Visibility.Visible;
        ConnectionCountdown.Visibility = reconnect ? Visibility.Visible : Visibility.Collapsed;
        if (reconnect)
        {
            _reconnectDelay = Math.Min(60, _reconnectDelay + (_reconnectDelay < 10 ? 5 : 10));
            _reconnectLeft = _reconnectDelay;
            if (_reconnectTimer is null)
            {
                _reconnectTimer = DispatcherQueue.CreateTimer();
                _reconnectTimer.Interval = TimeSpan.FromSeconds(1);
                _reconnectTimer.Tick += (_, _) =>
                {
                    if (--_reconnectLeft <= 0) ConnectTo(_connectionName, true);
                    else ShowCountdown();
                };
            }
            ShowCountdown();
            _reconnectTimer.Start();
        }
        ShowConnectionState();
    }

    private void ShowCountdown() => ConnectionCountdown.Text = Loc.F("Reconnect in %d seconds.", _reconnectLeft);

    // ---- Status bar -----------------------------------------------------------------------------------

    private readonly Button _downPanel = StatusButton(), _upPanel = StatusButton();
    private readonly TextBlock _freePanel = StatusText();
    private readonly StackPanel _sizesPanel = new() { Orientation = Orientation.Horizontal, Spacing = 4 };
    private readonly TextBlock _totalPanel = StatusText(), _selectedPanel = StatusText(), _donePanel = StatusText(), _leftPanel = StatusText();

    private static Button StatusButton() => new()
    {
        Padding = new Thickness(6, 2, 6, 2), BorderThickness = new Thickness(0), FontSize = 12, MinWidth = 120,
        Background = new Microsoft.UI.Xaml.Media.SolidColorBrush(Microsoft.UI.Colors.Transparent)
    };

    private static TextBlock StatusText() => new() { FontSize = 12, VerticalAlignment = VerticalAlignment.Center, Margin = new Thickness(6, 0, 6, 0) };

    private void InitStatusBar()
    {
        StatusInfo.FontSize = 12;
        StatusInfo.Click += (_, _) => Run(() => ManageConnectionsAsync(false));
        foreach (var t in new[] { _totalPanel, _selectedPanel, _donePanel, _leftPanel }) _sizesPanel.Children.Add(t);
        foreach (var e in new FrameworkElement[] { _downPanel, _upPanel, _freePanel, _sizesPanel }) StatusPanels.Children.Add(e);
        foreach (var (button, direction, tip) in new[] { (_downPanel, "down", "Maximum download speed"), (_upPanel, "up", "Maximum upload speed") })
        {
            ToolTipService.SetToolTip(button, Loc.T(tip));
            var menu = new MenuFlyout();
            menu.Opening += (_, _) =>
            {
                menu.Items.Clear();
                foreach (var i in SpeedItems(direction))
                {
                    var item = new RadioMenuFlyoutItem { Text = i.Text, IsChecked = i.Checked, IsEnabled = Connected, GroupName = direction };
                    item.Click += (_, _) => i.Invoke!();
                    menu.Items.Add(item);
                }
            };
            // An empty flyout would never open.
            menu.Items.Add(new MenuFlyoutItem());
            button.Flyout = menu;
            button.ContextFlyout = menu;
        }
    }

    private List<TrayMenuItem> SpeedItems(string direction)
    {
        var enabled = _sessionInfo?.Bool($"speed-limit-{direction}-enabled") == true;
        var current = _sessionInfo?.Int("speed-limit-" + direction) ?? 0;
        var speeds = (direction == "down" ? _connection.DownSpeeds : _connection.UpSpeeds).Split(',')
            .Select(s => int.TryParse(s, out var n) ? n : -1).Where(n => n >= 0).OrderDescending();
        List<TrayMenuItem> items = [new(Loc.T("Unlimited"), () => Set(-1), Checked: !enabled)];
        items.AddRange(speeds.Select(n => new TrayMenuItem($"{n} {Loc.T("KB/s")}", () => Set(n), Checked: enabled && n == current)));
        return items;

        void Set(int speed) => Run(() =>
        {
            var args = new JsonObject { [$"speed-limit-{direction}-enabled"] = speed >= 0 };
            if (speed >= 0) args["speed-limit-" + direction] = speed;
            // Alternate limits would otherwise override the choice.
            if (RpcVersion >= 5) args["alt-speed-enabled"] = false;
            return SetSessionAsync(args);
        });
    }

    private string LimitText(string direction)
    {
        if (_sessionInfo is not { } s) return "";
        if (s.Bool("alt-speed-enabled")) return $" ({Fmt.Speed(s.Int("alt-speed-" + direction) * 1024.0)})";
        return s.Bool($"speed-limit-{direction}-enabled") ? $" ({Fmt.Speed(s.Int("speed-limit-" + direction) * 1024.0)})" : $" ({Loc.T("Unlimited")})";
    }

    private void UpdateTotals()
    {
        var on = Connected;
        _downPanel.Content = on ? Loc.F("D: %s/s", Fmt.Size(_store.TotalDownSpeed, 1)) + LimitText("down") : "";
        _upPanel.Content = on ? Loc.F("U: %s/s", Fmt.Size(_store.TotalUpSpeed, 1)) + LimitText("up") : "";
        _freePanel.Text = on && _session!.FreeSpace >= 0 ? Loc.F("Free: %s", Fmt.Size(_session.FreeSpace)) : "";
        UpdateSizes();
        _tray.Tip = on
            ? $"{AppEnvironment.AppName}\n{Loc.T("Downloading")}: {_store.Items.Count(t => t.Status == TorrentStatus.Download)}, {Loc.T("Seeding")}: {_store.Items.Count(t => t.Status == TorrentStatus.Seed)}\n{_downPanel.Content}\n{_upPanel.Content}"
            : $"{AppEnvironment.AppName}\n{StatusInfo.Content}";
    }

    private void UpdateSizes()
    {
        if (!Connected) { foreach (var t in new[] { _totalPanel, _selectedPanel, _donePanel, _leftPanel }) t.Text = ""; return; }
        var selected = SelectedTorrents;
        var list = selected.Count > 0 ? selected : Torrents.Rows.Cast<Torrent>().ToList();
        double size = 0, left = 0;
        foreach (var t in list.Where(t => t.SizeWhenDone >= 0)) { size += t.SizeWhenDone; left += t.SizeLeft; }
        var total = list.Sum(t => t.Size is { } s ? Math.Max(0, s) : Math.Max(0, t.SizeWhenDone));
        _totalPanel.Text = Loc.F("Total: %s", Fmt.Size(total));
        _selectedPanel.Text = Loc.F("Selected: %s", Fmt.Size(size));
        _donePanel.Text = Loc.F("Done: %s", Fmt.Size(size - left));
        _leftPanel.Text = Loc.F("Remaining: %s", Fmt.Size(left));
    }
}
