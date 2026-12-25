namespace TransGui.Core;

public enum TorrentStatus
{
    Unknown = -1, Stopped = 0, CheckWait = 1, Check = 2, DownloadWait = 3,
    Download = 4, SeedWait = 5, Seed = 6, Finished = 256
}

/// <summary>Icon state, which also drives the status filters.</summary>
public enum TorrentState
{
    Unknown, Downloading, Seeding, DownloadError, SeedError, Error, Done, Stopped, DownloadQueue, SeedQueue
}

public sealed class Torrent
{
    public required int Id { get; init; }
    public string Name { get; internal set; } = "";
    public TorrentStatus Status { get; internal set; } = TorrentStatus.Unknown;
    public TorrentState State { get; internal set; }
    public string Error { get; internal set; } = "";
    public double Done { get; internal set; }
    public double? Size { get; internal set; }
    public double SizeWhenDone { get; internal set; } = -1;
    public double SizeLeft { get; internal set; }
    public int DownSpeed { get; internal set; }
    public int UpSpeed { get; internal set; }
    public int Seeds { get; internal set; }
    public int Peers { get; internal set; }
    public int SeedsTotal { get; internal set; } = -1;
    public int LeechersTotal { get; internal set; } = -1;
    public long Eta { get; internal set; } = int.MaxValue;
    public double? Ratio { get; internal set; }
    public double? Downloaded { get; internal set; }
    public double? Uploaded { get; internal set; }
    public string? Tracker { get; internal set; }
    public string TrackerStatus { get; internal set; } = "";
    public double AddedOn { get; internal set; }
    public double CompletedOn { get; internal set; }
    public double LastActive { get; internal set; }
    public string? Path { get; internal set; }
    public int? Priority { get; internal set; }
    public int? QueuePosition { get; internal set; }
    public int? SecondsSeeding { get; internal set; }
    public bool? IsPrivate { get; internal set; }
    public IReadOnlyList<string> Labels { get; internal set; } = [];
    /// <summary>Set locally right after a remove request, until the next refresh.</summary>
    public bool IsDeleted { get; set; }

    public bool IsActive => DownSpeed != 0 || UpSpeed != 0;
    public bool IsStopped => State is TorrentState.Stopped or TorrentState.Done;
    public bool HasError => State is TorrentState.DownloadError or TorrentState.SeedError or TorrentState.Error;
    public bool IsWaiting => Status is TorrentStatus.Check or TorrentStatus.CheckWait or TorrentStatus.DownloadWait;
    public bool IsCompleted => State == TorrentState.Done || Status == TorrentStatus.Seed;

    /// <summary>Finished torrents sort after the active queue.</summary>
    public int QueueSortKey => (QueuePosition ?? 0) + (Status == TorrentStatus.Finished ? 1_000_000 : 0);

    public string StatusText => Loc.T(Status switch
    {
        TorrentStatus.CheckWait or TorrentStatus.DownloadWait or TorrentStatus.SeedWait => "Waiting",
        TorrentStatus.Check => "Verifying",
        TorrentStatus.Download => "Downloading",
        TorrentStatus.Seed => "Seeding",
        TorrentStatus.Stopped => "Stopped",
        TorrentStatus.Finished => "Finished",
        _ => "Unknown"
    });

    internal readonly SpeedHistory DownHistory = new();
    internal readonly SpeedHistory UpHistory = new();
}

/// <summary>Averages the last samples to smooth out transfer speed fluctuations.</summary>
internal sealed class SpeedHistory
{
    private const int Capacity = 20;
    private readonly int[] _samples = new int[Capacity];
    private int _count;
    private DateTime _last;

    public int Add(int speed, DateTime now, TimeSpan interval)
    {
        if (_count == 0 && speed == 0) return 0;
        // A late refresh counts as several samples so that the window stays time based.
        var n = _count == 0 ? 1 : (int)Math.Clamp(Math.Round((now - _last) / interval), 1, Capacity);
        _last = now;
        Array.Copy(_samples, 0, _samples, n, Capacity - n);
        Array.Fill(_samples, speed, 0, n);
        _count = Math.Min(Capacity, _count + n);
        long sum = 0;
        for (var i = 0; i < _count; i++) sum += _samples[i];
        var avg = (int)(sum / _count);
        if (avg == 0) _count = 0;
        return avg;
    }
}
