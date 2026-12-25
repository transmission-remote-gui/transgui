using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Controls;
using TransGui.Controls;
using TransGui.Core;

namespace TransGui.Dialogs;

/// <summary>Download options for a torrent that was already added in the paused state.</summary>
internal sealed partial class AddTorrentDialog : AppDialog
{
    private readonly RemoteFolderBox _folder;
    private readonly TextBox _name, _template = Ui.Text("");
    private readonly NumberBox _peers;
    private readonly CheckBox _start;
    private readonly TextBlock _space = Ui.Raw(""), _size = Ui.Raw("");
    private readonly DaemonSession _session;
    private string _spaceFor = "";

    public FileTable Files { get; }
    public string Folder => _folder.Path;
    public string SaveAs => _name.Text.Trim();
    public string FileTemplate => _template.Text.Trim();
    public int PeerLimit => _peers.Int();
    public bool Start => _start.On();

    public AddTorrentDialog(DaemonSession session, FolderHistory history, PathMapper map, string folder, RpcObject torrent, bool start) :
        base("Add new torrent", 760, 640)
    {
        _session = session;
        var hasMetadata = torrent.Dbl("metadataPercentComplete", 1) >= 1;
        _folder = new RemoteFolderBox(history, map, folder, m => ShowMessage(m));
        _name = Ui.Text(torrent.Str("name"));
        _name.IsEnabled = session.RpcVersion >= 15 && hasMetadata;
        _peers = Ui.Number(torrent.Int("maxConnectedPeers"), 1, 65535);
        _start = Ui.Check("Start torrent", start);
        ToolTipService.SetToolTip(_template, Loc.T("for example: *.avi *.mkv tom*jerry*.avi"));

        Files = new FileTable(true, Check);
        Files.Tree.Load(torrent.Int("id"), torrent);
        Files.Refresh();

        var form = Ui.Form(
            ("Destination folder:", _folder),
            ("Free disk space:", _space),
            ("Save as:", _name),
            ("Template:", _template),
            ("Peer limit:", _peers));
        var selectAll = Ui.Button("Select all", () => CheckAll(true));
        var selectNone = Ui.Button("Select none", () => CheckAll(false));
        var bar = Ui.Fill(_size, selectAll, selectNone);
        var body = new Grid { RowSpacing = 8 };
        for (var i = 0; i < 4; i++)
            body.RowDefinitions.Add(new RowDefinition { Height = i == 2 ? new GridLength(1, GridUnitType.Star) : GridLength.Auto });
        var list = new Border
        {
            Child = hasMetadata ? Files.View : Ui.Raw("The file list will be available after the metadata has been downloaded."),
            BorderThickness = new Thickness(1), BorderBrush = Ui.Brush("ControlStrokeColorDefaultBrush"), CornerRadius = new CornerRadius(4),
            Padding = new Thickness(hasMetadata ? 0 : 12)
        };
        if (!hasMetadata) bar.Visibility = Visibility.Collapsed;
        FrameworkElement[] parts = [form, bar, list, _start];
        for (var i = 0; i < parts.Length; i++) { Grid.SetRow(parts[i], i); body.Children.Add(parts[i]); }
        SetBody(body);

        _folder.Changed += UpdateFolder;
        UpdateFolder();
        UpdateSize();
        OnPrimary("OK", () =>
        {
            var error = Folder.Length == 0 ? "Select a folder for download"
                : SaveAs.Length == 0 || SaveAs is "." or ".." || SaveAs.Contains('/') ? "Invalid name specified." : null;
            if (error is null) return true;
            ShowMessage(Loc.T(error));
            return false;
        });
    }

    private async void UpdateFolder()
    {
        var path = Folder;
        if (path.Length == 0 || path == _spaceFor) return;
        _spaceFor = path;
        _template.Text = _folder.FileTemplate;
        if (_session.RpcVersion < 15) return;
        try
        {
            var free = await _session.GetFreeSpaceAsync(path);
            if (path == _spaceFor) _space.Text = Fmt.Size(free, 0, "?");
        }
        catch (Exception e) when (e is RpcException or OperationCanceledException or ObjectDisposedException) { _space.Text = "?"; }
    }

    private void Check(FileNode node, bool value)
    {
        Files.Tree.SetChecked(node, value);
        UpdateSize();
    }

    private void CheckAll(bool value)
    {
        Files.Tree.SetAllChecked(value);
        UpdateSize();
    }

    private void UpdateSize()
    {
        Files.View.RefreshVisible();
        var all = Files.Tree.Files;
        _size.Text = $"{Loc.T("Torrent contents")}: {Fmt.Size(all.Where(f => f.IsChecked == true).Sum(f => f.Size))} / {Fmt.Size(all.Sum(f => f.Size))}";
    }
}
