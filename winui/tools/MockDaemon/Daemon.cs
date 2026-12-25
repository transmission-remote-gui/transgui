using System.Net;
using System.Text;
using System.Text.Json;
using System.Text.Json.Nodes;

namespace MockDaemon;

/// <summary>Stateful in-memory stand-in for transmission-daemon (RPC 17), loopback only.</summary>
public sealed class Daemon : IDisposable
{
    private readonly HttpListener _listener = new();
    private readonly Lock _lock = new();
    private readonly string _sessionId = Guid.NewGuid().ToString("N");
    private readonly string? _auth;
    private readonly List<JsonObject> _torrents = [];
    private readonly Random _random = new(42);
    private int _nextId = 1;

    public Action<string>? Log { get; set; }
    public List<(string Method, JsonObject Args)> Requests { get; } = [];
    public JsonObject Session { get; }

    public Daemon(int port, int count, string? credentials = null)
    {
        if (credentials is not null) _auth = "Basic " + Convert.ToBase64String(Encoding.UTF8.GetBytes(credentials));
        Session = new JsonObject
        {
            ["rpc-version"] = 17, ["rpc-version-minimum"] = 14, ["version"] = "4.0.6 (mock)",
            ["download-dir"] = "/downloads", ["incomplete-dir"] = "/downloads/incomplete", ["incomplete-dir-enabled"] = false,
            ["rename-partial-files"] = true, ["cache-size-mb"] = 4, ["idle-seeding-limit-enabled"] = false,
            ["idle-seeding-limit"] = 30, ["seedRatioLimited"] = true, ["seedRatioLimit"] = 2.0,
            ["peer-port"] = 51413, ["peer-port-random-on-start"] = false, ["port-forwarding-enabled"] = true,
            ["encryption"] = "preferred", ["peer-limit-global"] = 200, ["pex-enabled"] = true, ["dht-enabled"] = true,
            ["lpd-enabled"] = false, ["utp-enabled"] = true, ["blocklist-enabled"] = true,
            ["blocklist-url"] = "http://example.com/blocklist", ["blocklist-size"] = 0,
            ["speed-limit-down-enabled"] = false, ["speed-limit-down"] = 5000,
            ["speed-limit-up-enabled"] = true, ["speed-limit-up"] = 1000,
            ["alt-speed-enabled"] = false, ["alt-speed-down"] = 50, ["alt-speed-up"] = 25,
            ["alt-speed-time-enabled"] = false, ["alt-speed-time-begin"] = 540, ["alt-speed-time-end"] = 1020,
            ["alt-speed-time-day"] = 127, ["download-queue-enabled"] = true, ["download-queue-size"] = 5,
            ["seed-queue-enabled"] = false, ["seed-queue-size"] = 10, ["queue-stalled-enabled"] = true, ["queue-stalled-minutes"] = 30
        };
        string[] names = ["ubuntu-26.04-desktop-amd64.iso", "debian-13.2.0-amd64-netinst", "Big Buck Bunny (4K)", "archlinux-2026.12.01-x86_64.iso", "Sintel", "LibreOffice 26.8", "Fedora Workstation 43"];
        int[] statuses = [4, 6, 0, 4, 6, 3, 2, 0, 1];
        for (var i = 0; i < count; i++)
        {
            var name = names[i % names.Length] + (i >= names.Length ? $" #{i / names.Length + 1}" : "");
            var t = Add(name, i % 3 == 0 ? 1 : 6, i % 2 == 0 ? "/downloads/linux" : "/downloads/video");
            t["status"] = statuses[i % statuses.Length];
            var fraction = t["status"]!.GetValue<int>() is 6 || i % 9 == 7 ? 1.0 : 0.13 * (i % 7 + 1);
            foreach (var f in t["files"]!.AsArray()) f!["bytesCompleted"] = (long)(f["length"]!.GetValue<long>() * fraction);
            if (i % 5 == 0) t["labels"] = new JsonArray("linux", "iso");
            if (i % 5 == 2) t["labels"] = new JsonArray("video");
            if (i % 11 == 10) t["errorString"] = "No data found! Ensure your drives are connected";
        }
        _listener.Prefixes.Add($"http://127.0.0.1:{port}/");
        _listener.Start();
        _ = LoopAsync();
    }

    private JsonObject Add(string name, int files, string dir)
    {
        var id = _nextId++;
        var list = new JsonArray();
        for (var i = 0; i < files; i++)
            list.Add(new JsonObject
            {
                ["name"] = files == 1 ? name : i == 0 ? $"{name}/readme.txt" : $"{name}/part {(i + 1) / 2}/file{i}.mkv",
                ["length"] = files == 1 ? 734003200L + id * 1000003L : i == 0 ? 2048L : 52428800L * i,
                ["bytesCompleted"] = 0L
            });
        var now = DateTimeOffset.UtcNow.ToUnixTimeSeconds();
        var t = new JsonObject
        {
            ["id"] = id, ["name"] = name, ["status"] = 0, ["errorString"] = "", ["recheckProgress"] = 0.42,
            ["metadataPercentComplete"] = 1.0, ["files"] = list, ["downloadDir"] = dir,
            ["priorities"] = new JsonArray([.. Enumerable.Repeat(0, files).Select(x => (JsonNode)x)]),
            ["wanted"] = new JsonArray([.. Enumerable.Repeat(1, files).Select(x => (JsonNode)x)]),
            ["hashString"] = id.ToString("x40"), ["magnetLink"] = $"magnet:?xt=urn:btih:{id:x40}&dn={Uri.EscapeDataString(name)}",
            ["creator"] = "mktorrent 1.1", ["comment"] = "https://example.com/torrent/" + id, ["dateCreated"] = now - 864000,
            ["addedDate"] = now - 86400 * id, ["doneDate"] = 0, ["activityDate"] = now - 60, ["pieceSize"] = 1048576,
            ["maxConnectedPeers"] = 50, ["isPrivate"] = id % 4 == 0, ["labels"] = new JsonArray(), ["bandwidthPriority"] = 0,
            ["queuePosition"] = id - 1, ["secondsDownloading"] = 3600, ["secondsSeeding"] = 7200, ["corruptEver"] = 1048576,
            ["downloadLimit"] = 100, ["downloadLimited"] = false, ["uploadLimit"] = 100, ["uploadLimited"] = false,
            ["seedRatioMode"] = 0, ["seedRatioLimit"] = 2.0, ["seedIdleMode"] = 0, ["seedIdleLimit"] = 30,
            ["trackers"] = new JsonArray(new JsonObject { ["id"] = 0, ["announce"] = $"https://tracker{id % 3}.example.org:443/announce", ["tier"] = 0 })
        };
        _torrents.Add(t);
        return t;
    }

    // Fills the fields that derive from the stored state.
    private JsonObject View(JsonObject t)
    {
        var v = (JsonObject)t.DeepClone();
        var files = t["files"]!.AsArray();
        var wanted = t["wanted"]!.AsArray();
        long total = 0, size = 0, done = 0;
        for (var i = 0; i < files.Count; i++)
        {
            var len = files[i]!["length"]!.GetValue<long>();
            total += len;
            if (wanted[i]!.GetValue<int>() == 0) continue;
            size += len;
            done += files[i]!["bytesCompleted"]!.GetValue<long>();
        }
        var status = t["status"]!.GetValue<int>();
        var down = status == 4 ? 900_000 + _random.Next(400_000) : 0;
        var pieces = (int)Math.Max(1, total / 1048576);
        var bits = new byte[(pieces + 7) / 8];
        for (var i = 0; i < pieces; i++)
            if (i * 7 % pieces < (double)done / Math.Max(1, size) * pieces) bits[i / 8] |= (byte)(0x80 >> i % 8);
        v["totalSize"] = total; v["sizeWhenDone"] = size; v["leftUntilDone"] = size - done; v["haveValid"] = done;
        v["rateDownload"] = down; v["rateUpload"] = status == 6 ? 120_000 + _random.Next(80_000) : 0;
        v["eta"] = down > 0 ? (size - done) / down : -1; v["pieceCount"] = pieces; v["pieces"] = Convert.ToBase64String(bits);
        v["downloadedEver"] = done; v["uploadedEver"] = done / 2; v["uploadRatio"] = done > 0 ? 0.5 : -1;
        v["peersSendingToUs"] = status == 4 ? 7 : 0; v["peersGettingFromUs"] = status == 6 ? 3 : 0;
        v["trackerStats"] = new JsonArray([.. t["trackers"]!.AsArray().Select(x => (JsonNode)new JsonObject
        {
            ["id"] = x!["id"]!.DeepClone(), ["announce"] = x["announce"]!.DeepClone(), ["announceState"] = 1, ["hasAnnounced"] = true,
            ["lastAnnounceSucceeded"] = t["id"]!.GetValue<int>() % 8 != 0, ["lastAnnounceResult"] = t["id"]!.GetValue<int>() % 8 != 0 ? "Success" : "Could not connect to tracker",
            ["seederCount"] = 42, ["leecherCount"] = 13, ["nextAnnounceTime"] = DateTimeOffset.UtcNow.ToUnixTimeSeconds() + 900
        })]);
        v["peers"] = status is 4 or 6 ? new JsonArray([.. Enumerable.Range(1, 8).Select(i => (JsonNode)new JsonObject
        {
            ["address"] = $"192.0.2.{i}", ["port"] = 51413 + i, ["clientName"] = i % 2 == 0 ? "Transmission 4.0.6" : "qBittorrent 5.1", ["flagStr"] = "TDEH",
            ["progress"] = i / 8.0, ["rateToClient"] = status == 4 ? 12_000 * i : 0, ["rateToPeer"] = status == 6 ? 9_000 * i : 0
        })]) : new JsonArray();
        return v;
    }

    private async Task LoopAsync()
    {
        while (_listener.IsListening)
        {
            HttpListenerContext ctx;
            try { ctx = await _listener.GetContextAsync(); }
            catch (Exception e) when (e is HttpListenerException or ObjectDisposedException) { return; }
            _ = Task.Run(() => HandleAsync(ctx));
        }
    }

    private async Task HandleAsync(HttpListenerContext ctx)
    {
        var (req, resp) = (ctx.Request, ctx.Response);
        try
        {
            if (_auth is not null && req.Headers["Authorization"] != _auth)
            {
                resp.StatusCode = 401;
                await WriteAsync(resp, "<html><body><h1>401: Unauthorized</h1></body></html>", "text/html");
            }
            else if (req.Url!.AbsolutePath != "/transmission/rpc")
            {
                resp.StatusCode = 301;
                resp.Headers["Location"] = "/transmission/web/";
            }
            else if (req.Headers["X-Transmission-Session-Id"] != _sessionId)
            {
                resp.StatusCode = 409;
                resp.Headers["X-Transmission-Session-Id"] = _sessionId;
                await WriteAsync(resp, "<html><body><h1>409: Conflict</h1></body></html>", "text/html");
            }
            else
            {
                var body = (JsonObject)(await JsonNode.ParseAsync(req.InputStream))!;
                var method = body["method"]!.GetValue<string>();
                var args = body["arguments"] as JsonObject ?? [];
                JsonObject answer;
                lock (_lock)
                {
                    Requests.Add((method, (JsonObject)args.DeepClone()));
                    try { answer = new JsonObject { ["result"] = "success", ["arguments"] = Execute(method, args) }; }
                    catch (InvalidOperationException e) { answer = new JsonObject { ["result"] = e.Message, ["arguments"] = new JsonObject() }; }
                }
                if (method is not ("torrent-get" or "session-get" or "free-space" or "session-stats")) Log?.Invoke($"{method} {args.ToJsonString()}");
                await WriteAsync(resp, answer.ToJsonString(), "application/json");
            }
        }
        catch (Exception e)
        {
            Log?.Invoke(e.ToString());
            resp.StatusCode = 500;
        }
        finally { try { resp.Close(); } catch (Exception) { /* The client went away. */ } }
    }

    private static async Task WriteAsync(HttpListenerResponse resp, string text, string type)
    {
        resp.ContentType = type;
        var bytes = Encoding.UTF8.GetBytes(text);
        resp.ContentLength64 = bytes.Length;
        await resp.OutputStream.WriteAsync(bytes);
    }

    private List<JsonObject> Select(JsonObject args)
    {
        if (args["ids"] is not JsonArray ids) return [.. _torrents];
        return _torrents.Where(t => ids.Any(i => i!.GetValueKind() == JsonValueKind.String
            ? i.GetValue<string>() == t["hashString"]!.GetValue<string>() : i.GetValue<int>() == t["id"]!.GetValue<int>())).ToList();
    }

    private JsonObject Execute(string method, JsonObject args)
    {
        switch (method)
        {
            case "session-get": return (JsonObject)Session.DeepClone();
            case "session-set":
                foreach (var (k, v) in args) Session[k] = v?.DeepClone();
                return [];
            case "session-stats":
                JsonObject Stats(int f) => new() { ["downloadedBytes"] = 73_400_320_000L * f, ["uploadedBytes"] = 12_400_320_000L * f, ["filesAdded"] = 31 * f, ["secondsActive"] = 93_784 * f };
                return new JsonObject { ["current-stats"] = Stats(1), ["cumulative-stats"] = Stats(9) };
            case "free-space": return new JsonObject { ["path"] = args["path"]!.DeepClone(), ["size-bytes"] = 512_110_190_592L };
            case "port-test": return new JsonObject { ["port-is-open"] = true };
            case "blocklist-update": return new JsonObject { ["blocklist-size"] = 4321 };
            case "torrent-get":
                var fields = args["fields"]!.AsArray().Select(f => f!.GetValue<string>()).ToList();
                var rows = Select(args).Select(View).ToList();
                if (args["format"]?.GetValue<string>() == "table")
                {
                    fields = fields.Where(f => rows.Count == 0 || rows[0].ContainsKey(f)).ToList();
                    var table = new JsonArray(new JsonArray([.. fields.Select(f => (JsonNode)f)]));
                    foreach (var r in rows) table.Add(new JsonArray([.. fields.Select(f => r[f]?.DeepClone())]));
                    return new JsonObject { ["torrents"] = table };
                }
                return new JsonObject { ["torrents"] = new JsonArray([.. rows.Select(r => (JsonNode)new JsonObject(fields.Where(r.ContainsKey).Select(f => KeyValuePair.Create(f, r[f]?.DeepClone()))))]) };
            case "torrent-add":
                var source = args["filename"]?.GetValue<string>() ?? "metainfo";
                var dn = source.Contains("dn=") ? Uri.UnescapeDataString(source.Split("dn=")[1].Split('&')[0]) : "Added torrent " + _nextId;
                if (_torrents.Find(t => t["name"]!.GetValue<string>() == dn) is { } dup)
                    return new JsonObject { ["torrent-duplicate"] = Ref(dup) };
                var added = Add(dn, 6, args["download-dir"]?.GetValue<string>() ?? "/downloads");
                return new JsonObject { ["torrent-added"] = Ref(added) };
            case "torrent-remove":
                foreach (var t in Select(args)) _torrents.Remove(t);
                return [];
            case "torrent-start" or "torrent-start-now" or "torrent-stop" or "torrent-verify" or "torrent-reannounce":
                foreach (var t in Select(args))
                    if (method != "torrent-reannounce")
                        t["status"] = method == "torrent-stop" ? 0 : method == "torrent-verify" ? 2 : View(t)["leftUntilDone"]!.GetValue<long>() == 0 ? 6 : 4;
                return [];
            case "torrent-set-location":
                foreach (var t in Select(args)) t["downloadDir"] = args["location"]!.DeepClone();
                return [];
            case "torrent-rename-path":
                Rename(Select(args)[0], args["path"]!.GetValue<string>(), args["name"]!.GetValue<string>());
                return [];
            case "torrent-set":
                foreach (var t in Select(args)) Set(t, args);
                return [];
            case "queue-move-top" or "queue-move-up" or "queue-move-down" or "queue-move-bottom": return [];
            default: throw new InvalidOperationException("no such method");
        }
    }

    private static JsonObject Ref(JsonObject t) =>
        new() { ["id"] = t["id"]!.DeepClone(), ["name"] = t["name"]!.DeepClone(), ["hashString"] = t["hashString"]!.DeepClone() };

    private static void Rename(JsonObject t, string path, string name)
    {
        var target = path.Contains('/') ? path[..(path.LastIndexOf('/') + 1)] + name : name;
        foreach (var f in t["files"]!.AsArray())
        {
            var n = f!["name"]!.GetValue<string>();
            if (n == path) f["name"] = target;
            else if (n.StartsWith(path + "/")) f["name"] = target + n[path.Length..];
        }
        if (t["name"]!.GetValue<string>() == path) t["name"] = name;
    }

    private static void Set(JsonObject t, JsonObject args)
    {
        foreach (var (key, value) in args)
        {
            switch (key)
            {
                case "ids": break;
                case "peer-limit": t["maxConnectedPeers"] = value!.DeepClone(); break;
                case "files-wanted" or "files-unwanted" or "priority-high" or "priority-normal" or "priority-low":
                    var target = t[key.StartsWith("files") ? "wanted" : "priorities"]!.AsArray();
                    var v = key switch { "files-wanted" => 1, "priority-high" => 1, "priority-low" => -1, _ => 0 };
                    var ids = value!.AsArray();
                    foreach (var i in ids.Count == 0 ? Enumerable.Range(0, target.Count) : ids.Select(x => x!.GetValue<int>())) target[i] = v;
                    break;
                case "trackerAdd":
                    var trackers = t["trackers"]!.AsArray();
                    foreach (var url in value!.AsArray())
                        trackers.Add(new JsonObject { ["id"] = trackers.Count == 0 ? 0 : trackers.Max(x => x!["id"]!.GetValue<int>()) + 1, ["announce"] = url!.DeepClone(), ["tier"] = trackers.Count });
                    break;
                case "trackerRemove":
                    foreach (var id in value!.AsArray())
                        t["trackers"]!.AsArray().RemoveAll(x => x!["id"]!.GetValue<int>() == id!.GetValue<int>());
                    break;
                case "trackerReplace":
                    var pairs = value!.AsArray();
                    for (var i = 0; i + 1 < pairs.Count; i += 2)
                        t["trackers"]!.AsArray().First(x => x!["id"]!.GetValue<int>() == pairs[i]!.GetValue<int>())!["announce"] = pairs[i + 1]!.DeepClone();
                    break;
                default: t[key] = value?.DeepClone(); break;
            }
        }
    }

    public void Dispose() => _listener.Close();
}
