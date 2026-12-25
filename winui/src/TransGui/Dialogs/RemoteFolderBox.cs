using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Controls;
using TransGui.Controls;
using TransGui.Core;
using TransGui.Services;

namespace TransGui.Dialogs;

/// <summary>Editable list of remote folders with Browse (through path mappings) and Delete.</summary>
internal sealed partial class RemoteFolderBox : UserControl
{
    private readonly ComboBox _combo = new() { IsEditable = true, HorizontalAlignment = HorizontalAlignment.Stretch };
    private readonly FolderHistory _history;

    public event Action? Changed;

    public RemoteFolderBox(FolderHistory history, PathMapper map, string initial, Action<string> error)
    {
        _history = history;
        foreach (var e in history.Items.OrderBy(e => e.Path, StringComparer.CurrentCultureIgnoreCase)) _combo.Items.Add(e.Path);
        if (initial.Length > 0 && !_combo.Items.Contains(initial)) _combo.Items.Insert(0, initial);
        var browse = new Button { Content = Loc.T("Browse...") };
        browse.Click += async (_, _) =>
        {
            if (await Shell.PickFolderAsync() is not { } local) return;
            if (map.ToRemote(local) is { } remote) Path = remote;
            else error(Loc.T("Unable to find path mapping.\nUse the application's options to setup path mappings."));
        };
        var delete = new Button { Content = new FontIcon { Glyph = "\uE74D", FontSize = 14 } };
        ToolTipService.SetToolTip(delete, Loc.T("Delete destination folder"));
        Microsoft.UI.Xaml.Automation.AutomationProperties.SetName(delete, Loc.T("Delete destination folder"));
        delete.Click += (_, _) =>
        {
            var path = Path;
            if (history.Find(path) is { } e) history.Items.Remove(e);
            _combo.Items.Remove(path);
            Path = _combo.Items.Count > 0 ? (string)_combo.Items[0] : "";
        };
        Content = Ui.Fill(_combo, browse, delete);
        // An editable ComboBox only shows a preset text after its template is applied.
        _combo.Loaded += (_, _) => { if (string.IsNullOrEmpty(_combo.Text)) Path = initial; };
        _path = initial;
        _combo.SelectionChanged += (_, _) => { if (_combo.SelectedItem is string s) { _path = s; Changed?.Invoke(); } };
        _combo.TextSubmitted += (_, e) => { _path = e.Text; e.Handled = true; Changed?.Invoke(); };
        _combo.LostFocus += (_, _) => { if (!string.IsNullOrEmpty(_combo.Text) && _combo.Text != _path) { _path = _combo.Text; Changed?.Invoke(); } };
    }

    private string _path;

    public string Path
    {
        get => PathMapper.Correct(string.IsNullOrEmpty(_combo.Text) ? _path : _combo.Text);
        set
        {
            _path = value;
            if (_combo.Items.Contains(value)) _combo.SelectedItem = value;
            else _combo.Text = value;
            Changed?.Invoke();
        }
    }

    public string FileTemplate => _history.Find(Path)?.Template ?? "";
}

internal sealed partial class MoveTorrentDialog : AppDialog
{
    private readonly RemoteFolderBox _folder;
    private readonly CheckBox _move;

    public string Folder => _folder.Path;
    public bool MoveData => _move.On();

    public MoveTorrentDialog(FolderHistory history, PathMapper map, string current) : base("Torrent data location", 560)
    {
        _folder = new RemoteFolderBox(history, map, current, m => ShowMessage(m));
        _move = Ui.Check("Move torrent data from current location to new location", true);
        SetBody(Ui.Column(Ui.Label("New location for torrent data:"), _folder, _move));
        OnPrimary("OK", () =>
        {
            if (Folder.Length > 0) return true;
            ShowMessage(Loc.T("No torrent location was specified."));
            return false;
        });
    }
}
