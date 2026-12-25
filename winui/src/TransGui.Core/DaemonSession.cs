using System.Text.Json;
using System.Text.Json.Nodes;

namespace TransGui.Core;

public enum DetailsKind { None, General, Trackers, Peers, Files, Stats }

/// <summary>Receives refresh results on the context that started the session.</summary>
public interface ISessionSink
{
    void OnSession(RpcObject session);
    void OnTorrents(IReadOnlyList<RpcObject> torrents);
    /// <param name="data">Null if the torrent no longer exists.</param>
    void OnDetails(DetailsKind kind, int torrentId, RpcObject? data);
    void OnFatalError(RpcException error);
}

/// <summary>
/// Polls the daemon the way the original RPC thread did: torrents first, then the details
/// of the visible tab, then the session. All members must be used from one context.
/// </summary>
public sealed class DaemonSession(RpcClient client, ISessionSink sink) : IDisposable
{
    private static readonly string[] BaseFields =
        ["id", "name", "status", "errorString", "recheckProgress", "sizeWhenDone", "leftUntilDone",
         "rateDownload", "rateUpload", "trackerStats", "metadataPercentComplete"];

    private static readonly string[] InfoFields =
        ["id", "totalSize", "sizeWhenDone", "leftUntilDone", "pieceCount", "pieceSize", "haveValid", "comment",
         "downloadedEver", "uploadedEver", "corruptEver", "errorString", "downloadLimit", "uploadLimit",
         "maxConnectedPeers", "eta", "peersSendingToUs", "peersGettingFromUs", "uploadRatio", "addedDate",
         "doneDate", "activityDate", "downloadLimited", "uploadLimited", "downloadDir", "trackerStats",
         "secondsDownloading", "secondsSeeding", "isPrivate", "labels", "magnetLink", "metadataPercentComplete",
         "hashString", "creator", "dateCreated"];

    private readonly CancellationTokenSource _cts = new();
    private TaskCompletionSource _wake = new();
    private bool _torrents, _details, _session;
    private int _detailsGeneration;
    private int _piecesTorrent;
    private DateTime _piecesTime;

    public RpcClient Client { get; } = client;
    public CancellationToken Token => _cts.Token;
    public bool Connected { get; private set; }
    public int RpcVersion { get; private set; }
    public string DaemonVersion { get; private set; } = "";
    public TimeSpan RefreshInterval { get; set; } = TimeSpan.FromSeconds(5);
    public IReadOnlyCollection<string> ExtraFields { get; set; } = [];
    public bool RequestFullInfo { get; set; } = true;
    public int CurrentTorrentId { get; private set; }
    public DetailsKind Details { get; private set; }
    public bool DetailsPending => _details;

    public void SetDetails(DetailsKind kind, int torrentId)
    {
        if (Details == kind && CurrentTorrentId == torrentId) return;
        Details = kind;
        CurrentTorrentId = torrentId;
        Refresh(false, true);
    }

    public void Refresh(bool torrents = true, bool details = true, bool session = false)
    {
        _torrents |= torrents;
        _session |= session;
        if (details) { _details = true; _detailsGeneration++; }
        _wake.TrySetResult();
    }

    public async Task RunAsync()
    {
        try
        {
            await GetSessionAsync();
            _torrents = _details = true;
            var nextSession = DateTime.UtcNow + RefreshInterval * 5;
            while (!_cts.IsCancellationRequested)
            {
                if (_torrents) { _torrents = false; await GetTorrentsAsync(); }
                else if (_details) await GetDetailsAsync();
                else if (_session)
                {
                    _session = false;
                    await GetSessionAsync();
                    nextSession = DateTime.UtcNow + RefreshInterval * 5;
                }
                else
                {
                    _wake = new TaskCompletionSource();
                    var delay = Task.Delay(RefreshInterval, _cts.Token);
                    if (await Task.WhenAny(_wake.Task, delay) == delay && !_cts.IsCancellationRequested)
                        Refresh(true, true, DateTime.UtcNow >= nextSession);
                }
            }
        }
        catch (OperationCanceledException) when (_cts.IsCancellationRequested) { }
        catch (RpcException e) when (!_cts.IsCancellationRequested)
        {
            Connected = false;
            sink.OnFatalError(e);
        }
        catch (RpcException) { }
    }

    private async Task GetSessionAsync()
    {
        var args = await Client.SendAsync("session-get", ct: Token);
        Token.ThrowIfCancellationRequested();
        var s = new RpcObject(args);
        RpcVersion = s.Int("rpc-version");
        DaemonVersion = s.Str("version");
        Connected = true;
        // The free space of a missing download directory is an error that must not disconnect.
        FreeSpace = s.Dbl("download-dir-free-space", -1);
        if (RpcVersion >= 15) FreeSpace = await GetFreeSpaceAsync(s.Str("download-dir"));
        Token.ThrowIfCancellationRequested();
        sink.OnSession(s);
    }

    public double FreeSpace { get; private set; } = -1;

    public async Task<double> GetFreeSpaceAsync(string path)
    {
        try
        {
            var r = await Client.SendAsync("free-space", new JsonObject { ["path"] = path }, ct: Token);
            return new RpcObject(r).Dbl("size-bytes", -1);
        }
        catch (RpcException e) when (!e.IsTransport) { return -1; }
    }

    private async Task GetTorrentsAsync()
    {
        var fields = BaseFields.Concat(ExtraFields);
        var full = RequestFullInfo;
        if (full) fields = fields.Append("downloadDir");
        if (RpcVersion < 7) fields = fields.Append("trackers");
        var list = await GetTorrentsAsync(null, fields);
        Token.ThrowIfCancellationRequested();
        if (full) RequestFullInfo = false;
        sink.OnTorrents(list);
    }

    public async Task<List<RpcObject>> GetTorrentsAsync(IEnumerable<int>? ids, IEnumerable<string> fields)
    {
        var names = fields.Distinct().Where(f => RpcVersion >= 16 || f != "labels").Order(StringComparer.Ordinal);
        var args = new JsonObject { ["fields"] = new JsonArray([.. names.Select(f => (JsonNode)f)]) };
        if (ids is not null) args["ids"] = IdArray(ids);
        if (RpcVersion >= 16) args["format"] = "table";
        return RpcObject.ParseTorrents(await Client.SendAsync("torrent-get", args, ct: Token));
    }

    public static JsonArray IdArray(IEnumerable<int> ids) => new([.. ids.Select(i => (JsonNode)i)]);

    private async Task GetDetailsAsync()
    {
        var (kind, id, generation) = (Details, CurrentTorrentId, _detailsGeneration);
        if (kind == DetailsKind.Stats)
        {
            var stats = new RpcObject(await Client.SendAsync("session-stats", ct: Token));
            Token.ThrowIfCancellationRequested();
            if (Details == kind) sink.OnDetails(kind, 0, stats);
        }
        else if (kind != DetailsKind.None && id != 0)
        {
            IEnumerable<string> fields = kind switch
            {
                DetailsKind.Peers => ["id", "peers"],
                DetailsKind.Files => ["id", "files", "priorities", "wanted", "downloadDir"],
                DetailsKind.Trackers => ["id", "trackers", "trackerStats"],
                _ => InfoFields
            };
            // The piece bitfield is large, so it is only refreshed every few rounds.
            var pieces = kind == DetailsKind.General &&
                         (_piecesTorrent != id || DateTime.UtcNow - _piecesTime >= RefreshInterval * 4);
            if (pieces) fields = fields.Append("pieces");
            var list = await GetTorrentsAsync([id], fields);
            Token.ThrowIfCancellationRequested();
            if (pieces) (_piecesTorrent, _piecesTime) = (id, DateTime.UtcNow);
            // Drop answers that a newer selection or a local change made obsolete.
            if (generation == _detailsGeneration)
                sink.OnDetails(kind, id, list.Count > 0 ? list[0] : null);
        }
        if (generation == _detailsGeneration) _details = false;
    }

    /// <summary>Forces the piece bitfield to be requested again, e.g. after the view was cleared.</summary>
    public void InvalidatePieces() => _piecesTorrent = 0;

    public void Dispose()
    {
        Connected = false;
        _cts.Cancel();
        _wake.TrySetResult();
        Client.Dispose();
    }
}
