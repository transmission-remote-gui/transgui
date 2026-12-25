using System.Security.Cryptography;
using System.Text;
using System.Text.Json.Nodes;
using Microsoft.UI.Dispatching;
using TransGui.Core;
using TransGui.Dialogs;
using TransGui.Services;
using Windows.ApplicationModel.DataTransfer;

namespace TransGui;

public sealed partial class MainWindow
{
    private const long MaxTorrentFileSize = 64 << 20;
    private readonly Queue<(string Source, bool Watched)> _sources = new();
    private readonly Dictionary<string, DateTime> _failedWatched = new(StringComparer.OrdinalIgnoreCase);
    private DispatcherQueueTimer? _watchTimer;
    private bool _adding;

    private async Task PickTorrentsAsync() => AddSources(await Shell.PickFilesAsync(".torrent", "*"));

    private async Task AddLinkAsync()
    {
        var link = await new InputDialog("Add torrent link", "URL of a .torrent file or a magnet link:", "", "OK",
            s => s.Length == 0 ? "No link was specified." : TorrentLink.IsUrl(TorrentLink.Normalize(s)) ? null : "Invalid name specified.").AskAsync();
        if (link is not null) AddSources([link]);
    }

    private void AddSources(IEnumerable<string> sources, bool watched = false)
    {
        foreach (var s in sources)
        {
            var source = TorrentLink.Normalize(s);
            if (source.Length > 0 && !_sources.Any(q => q.Source == source)) _sources.Enqueue((source, watched));
        }
        ProcessSources();
    }

    /// <summary>Adds queued torrents one after the other; they wait until there is a connection.</summary>
    private void ProcessSources()
    {
        if (_adding || _sources.Count == 0) return;
        if (!Connected)
        {
            if (_session is null && _connectionName.Length > 0 && _reconnectTimer?.IsRunning != true) ConnectTo(_connectionName);
            return;
        }
        _adding = true;
        Run(async () =>
        {
            try
            {
                while (Connected && _sources.TryDequeue(out var next))
                {
                    try { await AddTorrentAsync(next.Source, next.Watched); }
                    catch (Exception e) when (e is RpcException or IOException or UnauthorizedAccessException or FormatException)
                    {
                        // A bad file in the watch folder is reported once, until it changes.
                        if (next.Watched) _failedWatched[next.Source] = File.GetLastWriteTimeUtc(next.Source);
                        var name = TorrentLink.IsUrl(next.Source) ? "" : Path.GetFileName(next.Source) + "\n";
                        await Message.ShowAsync(name + e.Message, Loc.T("Error"));
                    }
                }
            }
            finally { _adding = false; }
        });
    }

    private async Task AddTorrentAsync(string source, bool watched)
    {
        var s = _session!;
        var isUrl = TorrentLink.IsUrl(source);
        byte[]? data = null;
        if (!isUrl)
        {
            var info = new FileInfo(source);
            if (!info.Exists) throw new FileNotFoundException(Loc.F("Unable to execute \"%s\".", source));
            if (info.Length > MaxTorrentFileSize) throw new IOException(Loc.T("Invalid torrent file."));
            data = await File.ReadAllBytesAsync(source);
        }

        var history = new FolderHistory(_ini, _connectionName);
        var section = "AddTorrent." + _connectionName;
        var watchFolder = watched ? PathMapper.Correct(_ini.ReadString("Interface", "WatchDestinationFolder")) : "";
        var folder = watchFolder.Length > 0 ? watchFolder : history.Last("LastDownloadDir");
        if (folder.Length == 0) folder = PathMapper.Correct(_sessionInfo?.Str("download-dir") ?? "");

        var (id, duplicate) = await SendAddAsync(folder);
        if (duplicate)
        {
            await UpdateTrackersAsync(id);
            DeleteSource();
            return;
        }
        s.RequestFullInfo = true;
        s.Refresh();

        var list = await s.GetTorrentsAsync([id], ["id", "name", "files", "priorities", "wanted", "maxConnectedPeers", "metadataPercentComplete"]);
        if (list.Count == 0) throw new IOException(Loc.T("Unable to get files list."));
        var torrent = list[0];
        var start = _ini.ReadBool("Interface", "StartTorrentOnAdd", true);

        if (watched || !_ini.ReadBool("Interface", "ShowAddTorrentWindow", true))
        {
            if (watchFolder.Length == 0 && history.BestMatch(Names(torrent)) is { } match && match.Path != folder)
                id = await MoveToAsync(match.Path);
            await s.Client.SendAsync("torrent-start", new JsonObject { ["ids"] = new JsonArray(id) }, ct: s.Token);
        }
        else
        {
            // A template that fits the content wins over the last used folder.
            var suggested = history.BestMatch(Names(torrent))?.Path ?? folder;
            var d = new AddTorrentDialog(s, history, _pathMap, suggested, torrent, start);
            if (!await d.ConfirmAsync())
            {
                if (s == _session) await s.Client.SendAsync("torrent-remove", new JsonObject { ["ids"] = new JsonArray(id) }, ct: s.Token);
                s.Refresh();
                return;
            }
            if (d.Folder != folder) id = await MoveToAsync(d.Folder);

            var args = new JsonObject { ["ids"] = new JsonArray(id), ["peer-limit"] = d.PeerLimit };
            var (wanted, unwanted) = d.Files.Tree.PendingChanges();
            if (wanted.Count > 0) args["files-wanted"] = DaemonSession.IdArray(wanted);
            if (unwanted.Count > 0) args["files-unwanted"] = DaemonSession.IdArray(unwanted);
            await s.Client.SendAsync("torrent-set", args, ct: s.Token);
            var name = torrent.Str("name");
            if (d.SaveAs != name && s.RpcVersion >= 15)
                await s.Client.SendAsync("torrent-rename-path", new JsonObject { ["ids"] = new JsonArray(id), ["path"] = name, ["name"] = d.SaveAs }, ct: s.Token);
            if (d.Start) await s.Client.SendAsync("torrent-start", new JsonObject { ["ids"] = new JsonArray(id) }, ct: s.Token);

            history.Touch(d.Folder, d.FileTemplate);
            _ini.Write("Interface", "StartTorrentOnAdd", d.Start);
            if (d.PeerLimit != torrent.Int("maxConnectedPeers")) _ini.Write(section, "PeerLimit", d.PeerLimit);
            history.Save("LastDownloadDir", d.Folder);
        }
        s.Refresh();
        DeleteSource();
        return;

        static IEnumerable<(string, double)> Names(RpcObject t) => t.Objects("files").Select(f => (f.Str("name"), f.Dbl("length")));

        async Task<(int Id, bool Duplicate)> SendAddAsync(string dir)
        {
            var args = new JsonObject { ["paused"] = true };
            if (dir.Length > 0) args["download-dir"] = dir;
            if (_ini.ReadInt(section, "PeerLimit") is > 0 and var limit) args["peer-limit"] = limit;
            if (data is null) args["filename"] = source;
            else args["metainfo"] = Convert.ToBase64String(data);
            RpcObject r;
            try { r = new RpcObject(await s.Client.SendAsync("torrent-add", args, TimeSpan.FromMinutes(1), s.Token)); }
            catch (RpcException e) when (e.Message.Contains("duplicate torrent", StringComparison.OrdinalIgnoreCase))
            {
                return (await FindByHashAsync(), true);
            }
            if (r.Obj("torrent-duplicate") is { } dup) return (dup.Int("id"), true);
            return r.Obj("torrent-added") is { } added ? (added.Int("id"), false) : throw new IOException(Loc.T("Unable to get files list."));
        }

        // The torrent is still paused and empty, so adding it again is simpler than moving it.
        async Task<int> MoveToAsync(string dir)
        {
            await s.Client.SendAsync("torrent-remove", new JsonObject { ["ids"] = new JsonArray(id) }, ct: s.Token);
            return (await SendAddAsync(dir)).Id;
        }

        (string Hash, IReadOnlyList<string> Trackers) SourceInfo()
        {
            if (data is not null) return TorrentFile.Parse(data) is var f ? (f.InfoHash, f.Trackers) : default;
            return TorrentLink.IsMagnet(source) ? TorrentLink.ParseMagnet(source) : ("", []);
        }

        // Older daemons report a duplicate only as an error, without the torrent.
        async Task<int> FindByHashAsync()
        {
            var hash = SourceInfo().Hash;
            if (hash.Length == 0) return 0;
            var all = await s.GetTorrentsAsync(null, ["id", "hashString"]);
            return all.Where(t => t.Str("hashString").Equals(hash, StringComparison.OrdinalIgnoreCase)).Select(t => t.Int("id")).FirstOrDefault();
        }

        async Task UpdateTrackersAsync(int existing)
        {
            var text = Loc.T("Torrent already exists in the list");
            var missing = new List<string>();
            if (existing != 0 && s.RpcVersion >= 10)
            {
                var found = await s.GetTorrentsAsync([existing], ["id", "name", "trackers"]);
                if (found.Count > 0)
                {
                    var have = found[0].Objects("trackers").Select(t => t.Str("announce")).ToHashSet(StringComparer.OrdinalIgnoreCase);
                    missing = SourceInfo().Trackers.Where(t => !have.Contains(t)).ToList();
                    if (found[0].Str("name") is { Length: > 0 } name) text += ":\n" + name;
                }
                if (_store.Find(existing) is { } row && Torrents.Rows.Contains(row)) Torrents.SelectOnly(row);
            }
            if (missing.Count == 0) { await Message.ShowAsync(text); return; }
            if (!await Message.AskAsync(text + "\n\n" + Loc.T("Update trackers for the existing torrent?"))) return;
            await s.Client.SendAsync("torrent-set", new JsonObject
            {
                ["ids"] = new JsonArray(existing), ["trackerAdd"] = new JsonArray([.. missing.Select(m => (JsonNode)m)])
            }, ct: s.Token);
            s.Refresh();
        }

        void DeleteSource()
        {
            if (!isUrl && (watched || _ini.ReadBool("Interface", "DeleteTorrentFile"))) File.Delete(source);
        }
    }

    // ---- Clipboard and watch folder -----------------------------------------------------------------------

    private static string LinkKey(string link) => Convert.ToHexString(SHA256.HashData(Encoding.UTF8.GetBytes(link)))[..32];

    private void RememberClipboardLink(string text) =>
        _ini.Write("Interface", "LastClipboardLink", LinkKey(TorrentLink.FromClipboard(text) ?? text));

    /// <summary>Offers a link that was copied elsewhere, once per link.</summary>
    private async void CheckClipboard()
    {
        if (!Connected || AppDialog.IsOpen || !_ini.ReadBool("Interface", "LinksFromClipboard", true)) return;
        try
        {
            var content = Clipboard.GetContent();
            if (!content.Contains(StandardDataFormats.Text)) return;
            if (TorrentLink.FromClipboard(await content.GetTextAsync()) is not { } link) return;
            if (_ini.ReadString("Interface", "LastClipboardLink") == LinkKey(link)) return;
            RememberClipboardLink(link);
            AddSources([link]);
        }
        // Another program may hold the clipboard; the next activation tries again.
        catch (Exception e) when (e is System.Runtime.InteropServices.COMException or UnauthorizedAccessException) { }
    }

    private void UpdateWatchTimer()
    {
        _watchTimer?.Stop();
        if (_ini.ReadString("Interface", "WatchLocalFolder").Length == 0) return;
        if (_watchTimer is null)
        {
            _watchTimer = DispatcherQueue.CreateTimer();
            _watchTimer.Tick += (_, _) => CheckWatchFolder();
        }
        _watchTimer.Interval = TimeSpan.FromMinutes(Math.Clamp(_ini.ReadInt("Interface", "WatchInterval", 1), 1, 1440));
        _watchTimer.Start();
    }

    private void CheckWatchFolder()
    {
        var folder = _ini.ReadString("Interface", "WatchLocalFolder");
        if (!Connected || !Directory.Exists(folder)) return;
        try
        {
            AddSources(Directory.EnumerateFiles(folder, "*.torrent")
                .Where(f => !_failedWatched.TryGetValue(f, out var t) || t != File.GetLastWriteTimeUtc(f)).ToList(), true);
        }
        catch (Exception e) when (e is IOException or UnauthorizedAccessException) { AppEnvironment.LogError(e); }
    }
}
