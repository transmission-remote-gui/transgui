using Microsoft.UI;
using Microsoft.UI.Dispatching;
using Microsoft.UI.Windowing;
using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Controls;
using Microsoft.UI.Xaml.Input;
using Microsoft.UI.Xaml.Media;
using TransGui.Controls;
using TransGui.Core;
using TransGui.Dialogs;
using TransGui.Services;
using Windows.ApplicationModel.DataTransfer;
using Windows.Graphics;
using Windows.Storage;

namespace TransGui;

/// <summary>
/// Main window. This part covers the window itself, the tray and the settings; the other
/// parts hold the actions, the connection, the lists, the details and the add workflow.
/// </summary>
public sealed partial class MainWindow : Window
{
    public const string HomePage = "https://github.com/mvasiliev/transgui";
    private const string VersionUrl = "https://raw.githubusercontent.com/mvasiliev/transgui/master/winui/VERSION.txt";
    private const string GeoIpUrl = "https://dl.miyuru.lk/geoip/maxmind/country/maxmind4.dat.gz";

    private readonly IniFile _ini = AppEnvironment.Ini;
    private readonly TrayIcon _tray;
    private readonly TaskCompletionSource _loaded = new();
    private readonly OverlappedPresenter _presenter;
    private RectInt32 _normalBounds;
    private bool _exiting;
    private bool _hidden;

    public MainWindow()
    {
        InitializeComponent();
        _presenter = (OverlappedPresenter)AppWindow.Presenter;
        ExtendsContentIntoTitleBar = true;
        SetTitleBar(AppTitle);
        AppWindow.SetIcon(Path.Combine(AppEnvironment.AssetsDir, "transgui.ico"));
        Title = AppEnvironment.AppName;
        if (AppEnvironment.RightToLeft) Root.FlowDirection = FlowDirection.RightToLeft;
        Root.Loaded += (_, _) => _loaded.TrySetResult();

        _tray = new TrayIcon(Path.Combine(AppEnvironment.AssetsDir, "transgui.ico")) { BuildMenu = BuildTrayMenu };
        _tray.Clicked += ToggleVisible;
        _tray.HotkeyPressed += ToggleVisible;
        _tray.SessionEnding += SaveState;
        var modifiers = ParseKeyNumber(_ini.ReadString("Interface", "GlobalHotkeyMod", "0"));
        _tray.SetHotkey(modifiers, ParseKeyNumber(_ini.ReadString("Interface", "GlobalHotkey")));

        _files = new FileTable(false, (n, on) => Run(() => SetFilesWantedAsync([n], on)));
        InitActions();
        InitTorrents();
        InitDetails();
        InitStatusBar();
        InitLayout();
        InitConnection();
        ApplyOptions();
        RestoreBounds();

        AppWindow.Changed += OnAppWindowChanged;
        AppWindow.Closing += OnClosing;
        Activated += (_, e) => { if (e.WindowActivationState != WindowActivationState.Deactivated) CheckClipboard(); };
        Root.DragOver += OnDragOver;
        Root.Drop += OnDrop;
    }

    public void Start(string[] args)
    {
        if (AppEnvironment.StartHidden) SetHidden(true);
        else Activate();
        UpdateActions();
        Run(async () =>
        {
            if (Connection.Names(_ini).Count == 0) await ManageConnectionsAsync(true);
            else ConnectTo(_ini.ReadString("Hosts", "CurHost"));
            AddSources(args);
            await CheckVersionIfDueAsync();
        });
    }

    public void HandleForwardedArguments(string[] args)
    {
        EnsureVisible();
        AddSources(args);
    }

    /// <summary>Runs an asynchronous UI operation and reports failures instead of crashing.</summary>
    private static async void Run(Func<Task> work)
    {
        try { await work(); }
        catch (OperationCanceledException) { }
        catch (ObjectDisposedException) { }
        catch (Exception e)
        {
            if (e is not (RpcException or IOException or UnauthorizedAccessException or HttpRequestException)) AppEnvironment.LogError(e);
            try { await Message.ShowAsync(e.Message, Loc.T("Error")); }
            catch (Exception x) { AppEnvironment.LogError(x); }
        }
    }

    // ---- Visibility and tray -------------------------------------------------------------

    /// <summary>Size available to dialogs, also before the window was first shown.</summary>
    internal Windows.Foundation.Size ContentSize => Root.XamlRoot is { } r ? r.Size : new(1000, 700);

    internal async Task WhenLoadedAsync()
    {
        EnsureVisible();
        await _loaded.Task;
    }

    public void EnsureVisible()
    {
        if (_hidden || !AppWindow.IsVisible) SetHidden(false);
        if (_presenter.State == OverlappedPresenterState.Minimized) _presenter.Restore();
        Activate();
        TrayIcon.SetForegroundWindow(Win32Interop.GetWindowFromWindowId(AppWindow.Id));
    }

    private void SetHidden(bool hidden)
    {
        _hidden = hidden;
        if (hidden) AppWindow.Hide();
        else AppWindow.Show();
        UpdateTrayVisibility();
        UpdateRefreshInterval();
        if (!hidden) _session?.Refresh();
    }

    private void ToggleVisible()
    {
        if (_hidden || !AppWindow.IsVisible || _presenter.State == OverlappedPresenterState.Minimized) EnsureVisible();
        else SetHidden(true);
    }

    private void UpdateTrayVisibility() => _tray.Visible = _hidden || _ini.ReadBool("Interface", "TrayIconAlways", true);

    private bool IsInBackground => _hidden || _presenter.State == OverlappedPresenterState.Minimized;

    private void UpdateRefreshInterval()
    {
        var seconds = IsInBackground ? _ini.ReadInt("Interface", "RefreshIntervalMin", 20) : _ini.ReadInt("Interface", "RefreshInterval", 5);
        if (_session is not null) _session.RefreshInterval = TimeSpan.FromSeconds(Math.Clamp(seconds, 1, 9999));
    }

    private void OnAppWindowChanged(AppWindow sender, AppWindowChangedEventArgs e)
    {
        switch (_presenter.State)
        {
            case OverlappedPresenterState.Minimized:
                if (!_hidden && _ini.ReadBool("Interface", "TrayMinimize", true))
                {
                    // Restored first, so that the window does not come back minimized.
                    _hidden = true;
                    DispatcherQueue.TryEnqueue(() => SetHidden(true));
                }
                else UpdateRefreshInterval();
                break;
            case OverlappedPresenterState.Restored when (e.DidPositionChange || e.DidSizeChange) && AppWindow.IsVisible:
                _normalBounds = new RectInt32(AppWindow.Position.X, AppWindow.Position.Y, AppWindow.Size.Width, AppWindow.Size.Height);
                UpdateRefreshInterval();
                break;
        }
    }

    private void OnClosing(AppWindow sender, AppWindowClosingEventArgs e)
    {
        if (!_exiting && _ini.ReadBool("Interface", "TrayClose"))
        {
            e.Cancel = true;
            SetHidden(true);
            return;
        }
        Shutdown();
    }

    private void Exit()
    {
        _exiting = true;
        Shutdown();
        Close();
        Application.Current.Exit();
    }

    private bool _shutdown;

    private void Shutdown()
    {
        if (_shutdown) return;
        _shutdown = true;
        SaveState();
        Disconnect();
        _tray.Dispose();
    }

    private IReadOnlyList<TrayMenuItem> BuildTrayMenu()
    {
        var connected = Connected;
        var alt = _sessionInfo?.Bool("alt-speed-enabled") == true;
        return
        [
            new(Loc.T("Show"), EnsureVisible, IsInBackground),
            new(Loc.T("Hide"), () => SetHidden(true), !IsInBackground),
            TrayMenuItem.Separator,
            new(Loc.T("Start all torrents"), () => Action("StartAllTorrents").Execute(), connected),
            new(Loc.T("Stop all torrents"), () => Action("StopAllTorrents").Execute(), connected),
            TrayMenuItem.Separator,
            new(Loc.T("Maximum download speed"), Enabled: connected, Children: SpeedItems("down")),
            new(Loc.T("Maximum upload speed"), Enabled: connected, Children: SpeedItems("up")),
            new(Loc.T("Use alternate bandwidth settings"), () => Action("AltSpeed").Execute(), connected && RpcVersion >= 5, alt),
            TrayMenuItem.Separator,
            new(Loc.T("Exit"), Exit)
        ];
    }

    // ---- Layout and settings ----------------------------------------------------------------

    private readonly Splitter _filterSplitter = new(true);
    private readonly Splitter _infoSplitter = new(false);
    private double _filterWidth, _infoHeight;

    private void InitLayout()
    {
        _filterWidth = Math.Clamp(_ini.ReadInt("MainForm", "VSplitter", 180), 80, 800);
        _infoHeight = Math.Clamp(_ini.ReadInt("MainForm", "InfoHeight", 280), 100, 1500);
        Grid.SetColumn(_filterSplitter, 1);
        Body.Children.Insert(1, _filterSplitter);
        Grid.SetRow(_infoSplitter, 1);
        Panes.Children.Add(_infoSplitter);
        _filterSplitter.Dragged += d =>
        {
            _filterWidth = Math.Clamp(_filterWidth + d, 80, Math.Max(80, Body.ActualWidth - 300));
            ApplyLayout();
        };
        _infoSplitter.Dragged += d =>
        {
            _infoHeight = Math.Clamp(_infoHeight - d, 100, Math.Max(100, Panes.ActualHeight - 90));
            ApplyLayout();
        };
        // Keep the torrent list usable when the window gets small.
        Panes.SizeChanged += (_, _) => DispatcherQueue.TryEnqueue(FitInfoRow);
        ApplyLayout();
    }

    private bool Shows(string key) => _ini.ReadBool("MainForm", key, true);

    private void Toggle(string key, bool defaultValue = true)
    {
        _ini.Write("MainForm", key, !_ini.ReadBool("MainForm", key, defaultValue));
        ApplyLayout();
    }

    /// <summary>Must not run inside a layout pass, or it could start a layout cycle.</summary>
    private void FitInfoRow()
    {
        var room = Panes.ActualHeight > 0 ? Math.Max(60, Panes.ActualHeight - 90) : double.MaxValue;
        var height = Shows("InfoPane") ? Math.Min(_infoHeight, room) : 0;
        if (Math.Abs(InfoRow.Height.Value - height) >= 1) InfoRow.Height = new GridLength(height);
    }

    private void ApplyLayout()
    {
        static Visibility V(bool b) => b ? Visibility.Visible : Visibility.Collapsed;
        var filter = Shows("FilterPane");
        var info = Shows("InfoPane");
        FilterPane.Visibility = _filterSplitter.Visibility = V(filter);
        FilterColumn.Width = new GridLength(filter ? _filterWidth : 0);
        InfoPane.Visibility = _infoSplitter.Visibility = V(info);
        FitInfoRow();
        MainMenu.Visibility = V(Shows("Menu"));
        Toolbar.Visibility = V(Shows("Toolbar"));
        StatusBar.Visibility = V(Shows("StatusBar"));
        _sizesPanel.Visibility = V(Shows("StatusBarSizes"));
        var big = _ini.ReadBool("MainForm", "BigToolbar");
        foreach (var b in Tools.Children.OfType<ContentControl>())
            if (b.Content is FontIcon f) f.FontSize = big ? 24 : 16;
        UpdateDetailsRequest();
    }

    private void ApplyOptions()
    {
        var size = 13 * Math.Clamp(_ini.ReadInt("Interface", "Scaling", 100), 70, 250) / 100.0;
        foreach (var t in new[] { Torrents, _files.View, _peers, _trackers }) t.SetFontSize(size);
        SetDetailsFontSize(size);
        UpdateTrayVisibility();
        UpdateRefreshInterval();
        UpdateWatchTimer();
    }

    private void RestoreBounds()
    {
        var (w, h) = (_ini.ReadInt("MainForm", "Width"), _ini.ReadInt("MainForm", "Height"));
        var bounds = new RectInt32(_ini.ReadInt("MainForm", "Left"), _ini.ReadInt("MainForm", "Top"), w, h);
        if (w >= 300 && h >= 200 && DisplayArea.GetFromRect(bounds, DisplayAreaFallback.None) is not null) AppWindow.MoveAndResize(bounds);
        else
        {
            var area = DisplayArea.GetFromWindowId(AppWindow.Id, DisplayAreaFallback.Primary).WorkArea;
            bounds = new RectInt32(area.X + area.Width / 10, area.Y + area.Height / 10, area.Width * 8 / 10, area.Height * 8 / 10);
            AppWindow.MoveAndResize(bounds);
        }
        _normalBounds = bounds;
        if (_ini.ReadInt("MainForm", "State") == 2) _presenter.Maximize();
    }

    private void SaveState()
    {
        const string s = "MainForm";
        _ini.Write(s, "Left", _normalBounds.X);
        _ini.Write(s, "Top", _normalBounds.Y);
        _ini.Write(s, "Width", _normalBounds.Width);
        _ini.Write(s, "Height", _normalBounds.Height);
        // 2 is wsMaximized in the original settings file.
        _ini.Write(s, "State", _presenter.State == OverlappedPresenterState.Maximized ? 2 : 0);
        _ini.Write(s, "VSplitter", (int)_filterWidth);
        _ini.Write(s, "InfoHeight", (int)_infoHeight);
        Torrents.SaveLayout(_ini, "TorrentsList");
        _files.View.SaveLayout(_ini, "FilesList");
        _peers.SaveLayout(_ini, "PeerList");
        _trackers.SaveLayout(_ini, "TrackersList");
        try { _ini.Save(); }
        catch (Exception e) when (e is IOException or UnauthorizedAccessException) { AppEnvironment.LogError(e); }
    }

    private static uint ParseKeyNumber(string text)
    {
        text = text.Trim();
        if (uint.TryParse(text, out var n)) return n;
        if (text.StartsWith('$') || text.StartsWith("0x", StringComparison.OrdinalIgnoreCase))
            return uint.TryParse(text.TrimStart('$').Replace("0x", ""), System.Globalization.NumberStyles.HexNumber, null, out n) ? n : 0;
        return AppAction.TryParse(text, out var key, out _) ? (uint)key : 0;
    }

    private async Task ShowOptionsAsync()
    {
        var d = new OptionsDialog(_ini);
        if (!await d.ConfirmAsync()) return;
        ApplyOptions();
        if (d.RestartNeeded) await Message.ShowAsync(Loc.T("You need to restart the application to apply changes."));
    }

    private async Task ExportSettingsAsync()
    {
        if (await Shell.PickSaveAsync("transgui", ".ini") is not { } file) return;
        SaveState();
        File.Copy(_ini.FileName, file, true);
        await Message.ShowAsync(Loc.T("The settings were exported. Saved passwords only work for this Windows user on this computer."));
    }

    private async Task ImportSettingsAsync()
    {
        if (await Shell.PickFileAsync(".ini") is not { } file) return;
        var imported = new IniFile(file);
        if (Connection.Names(imported).Count == 0 && !imported.SectionExists("Interface"))
            throw new IOException(Loc.T("This file does not contain any settings."));
        Disconnect();
        File.Copy(file, _ini.FileName, true);
        _ini.Reload();
        foreach (var (table, section) in new[] { (Torrents, "TorrentsList"), (_files.View, "FilesList"), (_peers, "PeerList"), (_trackers, "TrackersList") })
            table.LoadLayout(_ini, section);
        ApplyOptions();
        ApplyLayout();
        ConnectTo(_ini.ReadString("Hosts", "CurHost"));
        await Message.ShowAsync(Loc.T("You need to restart the application to apply changes."));
    }

    // ---- Updates ------------------------------------------------------------------------------

    private async Task CheckVersionIfDueAsync()
    {
        if (!_ini.ReadBool("Interface", "CheckNewVersion")) return;
        var last = DateTime.TryParse(_ini.ReadString("Interface", "LastNewVersionCheckTime"), System.Globalization.CultureInfo.InvariantCulture, out var d) ? d : DateTime.MinValue;
        if ((DateTime.Today - last).TotalDays < _ini.ReadInt("Interface", "CheckNewVersionDays", 5)) return;
        try { await CheckVersionAsync(false); }
        catch (HttpRequestException) { }
    }

    private async Task CheckVersionAsync(bool interactive)
    {
        string latest;
        using (var http = new HttpClient { Timeout = TimeSpan.FromSeconds(20), MaxResponseContentBufferSize = 4096 })
        {
            try { latest = (await http.GetStringAsync(VersionUrl)).Trim(); }
            catch (Exception e) when (e is HttpRequestException or TaskCanceledException)
            {
                throw new HttpRequestException(Loc.T("Error checking for new version.") + "\n" + e.Message, e);
            }
        }
        if (!Version.TryParse(latest, out var v)) throw new HttpRequestException(Loc.T("Error checking for new version."));
        _ini.Write("Interface", "LastNewVersionCheckTime", DateTime.Today.ToString("yyyy-MM-dd"));
        _ini.Save();
        if (v > Version.Parse(AppEnvironment.Version))
        {
            if (await Message.AskAsync(Loc.F("A new version of %s is available.\nYour current version: %s\nThe new version: %s\n\nDo you wish to open the Downloads web page?",
                    AppEnvironment.AppName, AppEnvironment.Version, latest))) Shell.OpenUrl(HomePage + "/releases");
        }
        else if (interactive)
            await Message.ShowAsync(Loc.F("No updates have been found.\nYou are running the latest version of %s.", AppEnvironment.AppName));
    }

    // ---- Files dropped on the window -----------------------------------------------------------

    private void OnDragOver(object sender, DragEventArgs e)
    {
        if (e.DataView.Contains(StandardDataFormats.StorageItems) || e.DataView.Contains(StandardDataFormats.Text) || e.DataView.Contains(StandardDataFormats.WebLink))
            e.AcceptedOperation = DataPackageOperation.Copy;
    }

    private void OnDrop(object sender, DragEventArgs e) => Run(async () =>
    {
        var deferral = e.GetDeferral();
        var sources = new List<string>();
        try
        {
            if (e.DataView.Contains(StandardDataFormats.StorageItems))
                sources.AddRange((await e.DataView.GetStorageItemsAsync()).OfType<StorageFile>().Select(f => f.Path));
            else if (e.DataView.Contains(StandardDataFormats.WebLink)) sources.Add((await e.DataView.GetWebLinkAsync()).OriginalString);
            else if (e.DataView.Contains(StandardDataFormats.Text)) sources.Add(await e.DataView.GetTextAsync());
        }
        finally { deferral.Complete(); }
        AddSources(sources);
    });
}
