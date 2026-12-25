using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Controls;
using TransGui.Controls;
using TransGui.Core;
using TransGui.Services;

namespace TransGui.Dialogs;

/// <summary>Edits the list of connections. Nothing is written until OK is pressed.</summary>
internal sealed partial class ConnectionsDialog : AppDialog
{
    private sealed class Entry
    {
        public required string Name;
        public required string? OriginalName;
        public required Connection Data;
    }

    private const string Unchanged = "\u2022\u2022\u2022\u2022\u2022\u2022\u2022\u2022";
    private readonly IniFile _ini;
    private readonly List<Entry> _entries = [];
    private readonly ComboBox _names = new() { HorizontalAlignment = HorizontalAlignment.Stretch };
    private Entry? _current;
    private bool _loading;

    private readonly TextBox _name = Ui.Text(""), _host = Ui.Text(""), _rpcPath = Ui.Text(""), _user = Ui.Text(""),
        _cert = Ui.Text(""), _proxyHost = Ui.Text(""), _proxyUser = Ui.Text(""), _down = Ui.Text(""), _up = Ui.Text("");
    private readonly TextBox _paths = new() { AcceptsReturn = true, Height = 180, TextWrapping = TextWrapping.NoWrap };
    private readonly NumberBox _port = Ui.Number(9091, 1, 65535), _proxyPort = Ui.Number(8080, 1, 65535), _history;
    private readonly PasswordBox _password = new(), _certPass = new(), _proxyPass = new();
    private readonly CheckBox _ssl, _invalidCert, _reconnect, _auth, _ask, _proxy, _socks;

    public string SelectedName => _current?.Name ?? "";

    public ConnectionsDialog(IniFile ini, string current, bool createNew) : base("Manage connections to Transmission", 640, 600)
    {
        _ini = ini;
        _history = Ui.Number(FolderHistory.Limit(ini), 10, 99);
        _ssl = Ui.Check("Use SSL", false, UpdateState);
        _invalidCert = Ui.Check("Accept an invalid or self-signed certificate", false);
        _reconnect = Ui.Check("Always auto-reconnect", false);
        _auth = Ui.Check("Authentication required", false, UpdateState);
        _ask = Ui.Check("Ask for password", false, UpdateState);
        _proxy = Ui.Check("Connect to Transmission using proxy server", false, UpdateState);
        _socks = Ui.Check("SOCKS 5", false);

        foreach (var n in Connection.Names(ini))
            _entries.Add(new Entry { Name = n, OriginalName = n, Data = Connection.Load(ini, n) });
        var pages = Ui.Tabs(
            ("Transmission", Ui.Form(
                ("Connection name:", _name),
                ("Remote host:", _host),
                ("Port:", _port),
                (null, _ssl),
                (null, _invalidCert),
                ("Client Certificate:", Ui.Fill(_cert, Ui.Button("Browse...", BrowseCertificate))),
                ("Certificate password:", _certPass),
                (null, _auth),
                ("User name:", _user),
                ("Password:", _password),
                (null, _ask),
                (null, _reconnect),
                ("RPC path:", _rpcPath))),
            ("Proxy", Ui.Form(
                (null, _proxy),
                (null, _socks),
                ("Proxy server:", _proxyHost),
                ("Proxy port:", _proxyPort),
                ("Proxy user name:", _proxyUser),
                ("Proxy password:", _proxyPass))),
            ("Paths", Ui.Column(
                Ui.Label("Remote to local path mappings.\nExamples:\n/share=\\\\pch\\share\n/var/downloads/music=Z:\\music"),
                _paths)),
            ("Misc", Ui.Column(
                Ui.Heading("Speed limit menu items"),
                Ui.Form(("Download speeds (KB/s):", _down), ("Upload speeds (KB/s):", _up)),
                Ui.Label("The maximum history of directories for storage of torrents"), _history)));

        var body = new Grid { RowSpacing = 8 };
        body.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
        body.RowDefinitions.Add(new RowDefinition());
        body.Children.Add(Ui.Fill(_names, Ui.Button("New", AddNew), Ui.Button("Delete", Delete)));
        Grid.SetRow(pages, 1);
        body.Children.Add(pages);
        SetBody(body);

        _names.SelectionChanged += (_, _) =>
        {
            if (_loading || _names.SelectedIndex < 0 || _entries[_names.SelectedIndex] == _current) return;
            var next = _entries[_names.SelectedIndex];
            if (Store()) Show(next);
            else FillNames();
        };
        OnPrimary("OK", Save);
        if (_entries.Count == 0 || createNew) AddNew();
        else Show(_entries.Find(e => e.Name == current) ?? _entries[0]);
    }

    private async void BrowseCertificate()
    {
        if (await Shell.PickFileAsync(".pfx", ".p12") is { } f) _cert.Text = f;
    }

    private void FillNames()
    {
        _loading = true;
        _names.Items.Clear();
        foreach (var e in _entries) _names.Items.Add(e.Name.Length > 0 ? e.Name : Loc.T("New connection"));
        _names.SelectedIndex = _current is null ? -1 : _entries.IndexOf(_current);
        _loading = false;
    }

    private void AddNew()
    {
        if (_current is not null && !Store()) return;
        var e = new Entry { Name = "", OriginalName = null, Data = new Connection() };
        _entries.Add(e);
        Show(e);
    }

    private void Delete()
    {
        if (_current is null) return;
        // The removal only takes effect with OK, so Cancel undoes it.
        _entries.Remove(_current);
        _current = null;
        if (_entries.Count > 0) Show(_entries[0]); else AddNew();
    }

    private void Show(Entry e)
    {
        _current = e;
        var c = e.Data;
        _name.Text = e.Name;
        (_host.Text, _port.Value, _ssl.IsChecked, _invalidCert.IsChecked) = (c.Host, c.Port, c.UseSsl, c.AllowInvalidCertificate);
        (_cert.Text, _certPass.Password, _reconnect.IsChecked, _rpcPath.Text) = (c.CertFile, Mask(c.CertPass), c.AutoReconnect, c.RpcPath);
        _auth.IsChecked = c.UserName.Length > 0;
        _user.Text = c.UserName;
        _ask.IsChecked = c.Password == Connection.AskPassword;
        _password.Password = c.Password == Connection.AskPassword ? "" : Mask(c.Password);
        (_proxy.IsChecked, _socks.IsChecked, _proxyHost.Text, _proxyPort.Value) = (c.UseProxy, c.UseSocks5, c.ProxyHost, c.ProxyPort);
        (_proxyUser.Text, _proxyPass.Password) = (c.ProxyUser, Mask(c.ProxyPass));
        _paths.Text = c.PathMap.Replace('|', '\r');
        (_down.Text, _up.Text) = (c.DownSpeeds, c.UpSpeeds);
        ShowMessage("");
        FillNames();
        UpdateState();
    }

    private static string Mask(string stored) => stored.Length > 0 ? Unchanged : "";

    private static string Password(PasswordBox box, string stored) =>
        box.Password == Unchanged ? stored : Secret.Encode(box.Password);

    private void UpdateState()
    {
        _invalidCert.IsEnabled = _cert.IsEnabled = _certPass.IsEnabled = _ssl.On();
        _user.IsEnabled = _ask.IsEnabled = _auth.On();
        _password.IsEnabled = _auth.On() && !_ask.On();
        _socks.IsEnabled = _proxyHost.IsEnabled = _proxyPort.IsEnabled = _proxyUser.IsEnabled = _proxyPass.IsEnabled = _proxy.On();
    }

    private static string Speeds(string text)
    {
        var list = text.Split([',', ';', ' '], StringSplitOptions.RemoveEmptyEntries)
            .Select(s => int.TryParse(s, out var n) ? n : -1).Where(n => n >= 0).Distinct().Order().ToList();
        return list.Count > 0 ? string.Join(',', list) : Connection.DefaultSpeeds;
    }

    private bool Fail(string message)
    {
        ShowMessage(Loc.T(message));
        return false;
    }

    private bool Store()
    {
        if (_current is null) return true;
        var host = _host.Text.Trim();
        var name = _name.Text.Trim();
        if (host.Length == 0) return Fail("No host name specified.");
        if (_proxy.On() && _proxyHost.Text.Trim().Length == 0) return Fail("No proxy server specified.");
        if (name.Length == 0) name = host;
        if (name.AsSpan().IndexOfAny("[]\r\n") >= 0) return Fail("Invalid name specified.");
        if (_entries.Exists(e => e != _current && e.Name.Equals(name, StringComparison.OrdinalIgnoreCase)))
            return Fail("A connection with this name already exists.");
        var old = _current.Data;
        var path = _rpcPath.Text.Trim();
        if (path.Length == 0) path = RpcClient.DefaultRpcPath;
        _current.Name = name;
        _current.Data = new Connection
        {
            Host = host, Port = _port.Int(), UseSsl = _ssl.On(), AllowInvalidCertificate = _invalidCert.On(),
            CertFile = _cert.Text.Trim(), CertPass = Password(_certPass, old.CertPass), AutoReconnect = _reconnect.On(),
            UserName = _auth.On() ? _user.Text.Trim() : "",
            Password = !_auth.On() ? "" : _ask.On() ? Connection.AskPassword
                : Password(_password, old.Password == Connection.AskPassword ? "" : old.Password),
            RpcPath = path.StartsWith('/') ? path : "/" + path,
            UseProxy = _proxy.On(), UseSocks5 = _socks.On(), ProxyHost = _proxyHost.Text.Trim(), ProxyPort = _proxyPort.Int(),
            ProxyUser = _proxyUser.Text.Trim(), ProxyPass = Password(_proxyPass, old.ProxyPass),
            PathMap = string.Join('|', _paths.Text.Split(['\r', '\n'], StringSplitOptions.RemoveEmptyEntries | StringSplitOptions.TrimEntries)),
            DownSpeeds = Speeds(_down.Text), UpSpeeds = Speeds(_up.Text)
        };
        return true;
    }

    private bool Save()
    {
        if (!Store()) return false;
        foreach (var gone in Connection.Names(_ini).Where(n => !_entries.Exists(e => e.OriginalName == n)))
        {
            _ini.EraseSection(Connection.SectionOf(gone));
            _ini.EraseSection("AddTorrent." + gone);
        }
        foreach (var e in _entries)
        {
            if (e.OriginalName is not null && e.OriginalName != e.Name)
            {
                _ini.RenameSection(Connection.SectionOf(e.OriginalName), Connection.SectionOf(e.Name));
                _ini.RenameSection("AddTorrent." + e.OriginalName, "AddTorrent." + e.Name);
            }
            e.Data.Save(_ini, e.Name);
        }
        Connection.SaveNames(_ini, _entries.Select(e => e.Name).ToList(), SelectedName);
        _ini.Write("Interface", "MaxFoldersHistory", _history.Int());
        _ini.Save();
        return true;
    }
}
