namespace TransGui.Core;

public enum FilterKind { All, Downloading, Completed, Active, Inactive, Stopped, Error, Waiting, Path, Label, Tracker }

public sealed record TorrentFilter(FilterKind Kind, string Value = "")
{
    public static readonly TorrentFilter All = new(FilterKind.All);

    public bool Matches(Torrent t) => Kind switch
    {
        FilterKind.Downloading => t.Status == TorrentStatus.Download,
        FilterKind.Completed => t.IsCompleted,
        FilterKind.Active => t.IsActive,
        FilterKind.Inactive => !t.IsActive && !t.IsStopped,
        FilterKind.Stopped => t.IsStopped,
        FilterKind.Error => t.HasError,
        FilterKind.Waiting => t.IsWaiting,
        FilterKind.Path => t.Path is null || t.Path == Value,
        FilterKind.Label => t.Labels.Contains(Value),
        FilterKind.Tracker => t.Tracker is null || t.Tracker == Value,
        _ => true
    };
}

/// <summary>Keeps the torrent list in sync with torrent-get responses.</summary>
public sealed class TorrentStore
{
    private readonly Dictionary<int, Torrent> _byId = [];

    public IReadOnlyCollection<Torrent> Items => _byId.Values;
    public long TotalDownSpeed { get; private set; }
    public long TotalUpSpeed { get; private set; }

    /// <summary>Set when some torrent still misses the fields only sent in a full request.</summary>
    public bool NeedsFullInfo { get; private set; }

    public Torrent? Find(int id) => _byId.GetValueOrDefault(id);

    public void Clear()
    {
        _byId.Clear();
        TotalDownSpeed = TotalUpSpeed = 0;
    }

    /// <summary>Applies a refresh and returns the torrents that have just finished downloading.</summary>
    public List<Torrent> Apply(IReadOnlyList<RpcObject> list, int rpcVersion, bool averageSpeeds,
        TimeSpan interval, DateTime? timestamp = null)
    {
        var now = timestamp ?? DateTime.UtcNow;
        var finished = new List<Torrent>();
        var seen = new HashSet<int>(list.Count);
        TotalDownSpeed = TotalUpSpeed = 0;
        NeedsFullInfo = false;

        foreach (var o in list)
        {
            var id = o.Int("id");
            if (!seen.Add(id)) continue;
            if (!_byId.TryGetValue(id, out var t)) _byId[id] = t = new Torrent { Id = id };
            var previous = t.Status;
            Update(t, o, rpcVersion, averageSpeeds, interval, now);
            if (previous == TorrentStatus.Download && t.Status == TorrentStatus.Seed) finished.Add(t);
            if (t.Path is null) NeedsFullInfo = true;
            TotalDownSpeed += t.DownSpeed;
            TotalUpSpeed += t.UpSpeed;
        }
        foreach (var id in _byId.Keys.Where(k => !seen.Contains(k)).ToList()) _byId.Remove(id);
        return finished;
    }

    public static TorrentStatus ParseStatus(int status, int rpcVersion)
    {
        if (rpcVersion < 14)
            return status switch
            {
                1 => TorrentStatus.CheckWait, 2 => TorrentStatus.Check, 4 => TorrentStatus.Download,
                8 => TorrentStatus.Seed, 16 => TorrentStatus.Stopped, _ => TorrentStatus.Unknown
            };
        return status is >= 0 and <= 6 ? (TorrentStatus)status : TorrentStatus.Unknown;
    }

    private static void Update(Torrent t, RpcObject o, int rpcVersion, bool average, TimeSpan interval, DateTime now)
    {
        if (o.Has("name")) t.Name = o.Str("name");
        t.IsDeleted = false;
        var status = ParseStatus(o.Int("status"), rpcVersion);
        var state = status switch
        {
            TorrentStatus.CheckWait or TorrentStatus.Check or TorrentStatus.DownloadWait => TorrentState.DownloadQueue,
            TorrentStatus.Download => TorrentState.Downloading,
            TorrentStatus.SeedWait => TorrentState.SeedQueue,
            TorrentStatus.Seed => TorrentState.Seeding,
            TorrentStatus.Stopped => TorrentState.Done,
            _ => TorrentState.Unknown
        };

        var trackers = o.Objects("trackerStats");
        t.Error = GetError(o, trackers, status);
        if (t.Error.Length > 0)
        {
            if (o.Str("errorString").Length > 0) state = TorrentState.Error;
            else if (state == TorrentState.Downloading) state = TorrentState.DownloadError;
            else if (state == TorrentState.Seeding) state = TorrentState.SeedError;
        }
        t.TrackerStatus = status != TorrentStatus.Stopped && trackers.Count > 0 ? TrackerStatus(trackers[0]) : "";

        var sizeWhenDone = o.Dbl("sizeWhenDone");
        var left = o.Dbl("leftUntilDone");
        double done;
        if (status == TorrentStatus.Check) done = o.Dbl("recheckProgress") * 100;
        else
        {
            done = sizeWhenDone != 0 ? (sizeWhenDone - left) * 100 / sizeWhenDone : 0;
            if (state == TorrentState.Done)
            {
                if (left != 0 || sizeWhenDone == 0) state = TorrentState.Stopped;
                else status = TorrentStatus.Finished;
            }
        }
        // Truncated, so 100% is only shown for complete torrents.
        t.Done = Math.Truncate(Math.Max(0, done) * 10) / 10;
        t.Status = status;
        t.State = state;

        t.DownSpeed = o.Int("rateDownload");
        t.UpSpeed = o.Int("rateUpload");
        var avgDown = t.DownHistory.Add(t.DownSpeed, now, interval);
        var avgUp = t.UpHistory.Add(t.UpSpeed, now, interval);
        if (average && state is TorrentState.Downloading or TorrentState.DownloadError) t.DownSpeed = avgDown;
        if (average && state is TorrentState.Seeding or TorrentState.SeedError) t.UpSpeed = avgUp;

        t.SizeWhenDone = sizeWhenDone;
        t.SizeLeft = left;
        if (o.Has("totalSize")) t.Size = o.Dbl("totalSize");
        t.Seeds = o.Int("peersSendingToUs");
        t.Peers = o.Int("peersGettingFromUs");
        var eta = o.Dbl("eta", -1);
        t.Eta = eta < 0 ? int.MaxValue
            : t.DownSpeed > 0 ? (long)Math.Min(int.MaxValue, Math.Round(left / t.DownSpeed)) : (long)eta;
        if (o.Has("downloadedEver")) t.Downloaded = o.Dbl("downloadedEver");
        if (o.Has("uploadedEver")) t.Uploaded = o.Dbl("uploadedEver");
        if (o.Has("addedDate")) t.AddedOn = o.Dbl("addedDate");
        if (o.Has("doneDate")) t.CompletedOn = o.Dbl("doneDate");
        if (o.Has("activityDate")) t.LastActive = o.Dbl("activityDate");
        if (o.Has("uploadRatio")) t.Ratio = o.Dbl("uploadRatio") is var r && r == -2 ? int.MaxValue : r;
        if (o.Has("secondsSeeding")) t.SecondsSeeding = o.Int("secondsSeeding");
        if (o.Has("bandwidthPriority")) t.Priority = o.Int("bandwidthPriority");
        if (o.Has("queuePosition")) t.QueuePosition = o.Int("queuePosition");
        if (o.Has("isPrivate")) t.IsPrivate = o.Bool("isPrivate");
        if (o.Has("labels")) t.Labels = o.Arr("labels").Select(l => l.ToString()).ToList();
        if (o.Has("downloadDir")) t.Path = PathMapper.TrimTrailing(o.Str("downloadDir"));

        if (trackers.Count > 0)
        {
            t.SeedsTotal = trackers[0].Int("seederCount", -1);
            t.LeechersTotal = trackers[0].Int("leecherCount", -1);
            t.Tracker = TrackerHost(trackers[0].Str("announce"));
        }
        else
        {
            t.SeedsTotal = o.Int("seeders", -1);
            t.LeechersTotal = o.Int("leechers", -1);
            t.Tracker = Loc.T("No tracker");
        }
        // The size of a magnet link is unknown until its metadata arrives.
        if (o.Dbl("metadataPercentComplete", 1) < 1) { t.Size = -1; t.SizeWhenDone = -1; }
    }

    public static string TrackerHost(string announce)
    {
        var p = announce.IndexOf("://", StringComparison.Ordinal);
        if (p >= 0) announce = announce[(p + 3)..];
        p = announce.IndexOf('/');
        if (p >= 0) announce = announce[..p];
        p = announce.IndexOf('.');
        if (p > 0)
        {
            var first = announce[..p].ToLowerInvariant();
            if (first is "bt" || first.Length == 3 && first.StartsWith("bt") && first[2] is >= '1' and <= '9')
                announce = announce[(p + 1)..];
        }
        if (announce.StartsWith('['))
        {
            p = announce.IndexOf(']');
            return p > 0 ? announce[..(p + 1)] : announce;
        }
        p = announce.IndexOf(':');
        return p >= 0 ? announce[..p] : announce;
    }

    public static string TrackerStatus(RpcObject stat)
    {
        if (stat.Int("announceState") is 2 or 3) return Loc.T("Updating");
        if (!stat.Bool("hasAnnounced")) return "";
        if (stat.Bool("lastAnnounceSucceeded")) return Loc.T("Working");
        var s = stat.Str("lastAnnounceResult");
        return s == "Success" ? Loc.T("Working") : Loc.T(s);
    }

    public static string GetError(RpcObject o, IReadOnlyList<RpcObject> trackers, TorrentStatus status)
    {
        var result = "";
        var global = o.Str("errorString");
        var anyWorking = false;
        foreach (var s in trackers)
        {
            var err = s.Bool("hasAnnounced") && !s.Bool("lastAnnounceSucceeded") ? s.Str("lastAnnounceResult") : "";
            if (err is "" or "Success")
            {
                // One working tracker is enough to report no error.
                anyWorking = true;
                result = "";
            }
            else
            {
                if (!anyWorking && result.Length == 0) result = Loc.T("Tracker") + ": " + err;
                // Transmission repeats a tracker error as the global error.
                if (global == err) global = "";
            }
        }
        return result.Length == 0 || status is TorrentStatus.Stopped or TorrentStatus.Finished ? global : result;
    }
}
