using System.Globalization;

namespace TransGui.Core;

/// <summary>Display formatting rules shared by the lists, details and tray.</summary>
public static class Fmt
{
    public const string Infinity = "\u221E";

    public static string Size(double size, int decimals = 0, string empty = "-")
    {
        if (size < 0 || double.IsNaN(size)) return empty;
        ReadOnlySpan<string> units = ["b", "KB", "MB", "GB", "TB"];
        var i = 0;
        if (decimals > 0) { i++; size /= 1024; }
        while (i < units.Length - 1 && size >= 1024) { size /= 1024; i++; }
        if (decimals == 0 && i > 2) decimals = i - 1;
        return size.ToString("F" + decimals, CultureInfo.CurrentCulture) + " " + Loc.T(units[i]);
    }

    public static string Speed(double bytesPerSecond) => Size(bytesPerSecond, 1) + Loc.T("/s");

    public static string SpeedOrEmpty(double bytesPerSecond) => bytesPerSecond > 0 ? Speed(bytesPerSecond) : "";

    public static string Percent(double value) => value.ToString("F1", CultureInfo.CurrentCulture) + "%";

    public static string Seconds(long s)
    {
        if (s < 60) return Loc.F("%ds", s);
        if (s < 3600) return Join(Loc.F("%dm", s / 60), s % 60, "%ds");
        var m = (s + 30) / 60;
        if (m < 60 * 24) return Join(Loc.F("%dh", m / 60), m % 60, "%dm");
        var h = (m + 30) / 60;
        return Join(Loc.F("%dd", h / 24), h % 24, "%dh");

        static string Join(string first, long rest, string format) =>
            rest > 0 ? first + ", " + Loc.F(format, rest) : first;
    }

    public static string Eta(long eta)
    {
        if (eta < 0 || eta == int.MaxValue) return "";
        var step = eta switch { > 7200 => 3600, > 1800 => 300, > 120 => 60, _ => 1 };
        return Seconds((eta + step / 2) / step * step);
    }

    public static string Ratio(double? ratio) => ratio switch
    {
        null or -1 => "",
        -2 or int.MaxValue => Infinity,
        _ => ratio.Value.ToString("F3", CultureInfo.CurrentCulture)
    };

    public static string Seeds(int seeds, int total) => total != -1 ? $"{seeds}/{total}" : $"{seeds}";

    public static string Peers(int peers, int leechers) => leechers != -1 ? $"{peers}/{leechers}" : $"{peers}";

    public static string Date(double unixTime, bool fromNow = false)
    {
        if (unixTime <= 0) return "";
        DateTime local;
        try { local = DateTimeOffset.FromUnixTimeSeconds((long)unixTime).LocalDateTime; }
        catch (ArgumentOutOfRangeException) { return ""; }
        return fromNow ? Age(DateTime.Now, local) : local.ToString("G", CultureInfo.CurrentCulture);
    }

    public static string Age(DateTime now, DateTime then)
    {
        var (from, to) = then <= now ? (then, now) : (now, then);
        var months = (to.Year - from.Year) * 12 + to.Month - from.Month;
        if (from.AddMonths(months) > to) months--;
        var rest = to - from.AddMonths(months);
        if (months >= 12) return Loc.F("%dy", months / 12) + " " + Loc.F("%dmo", months % 12);
        if (months > 0) return Loc.F("%dmo", months) + " " + Loc.F("%dd", rest.Days);
        if (rest.Days > 0) return Loc.F("%dd", rest.Days) + " " + Loc.F("%dh", rest.Hours);
        if (rest.Hours > 0) return Loc.F("%dh", rest.Hours) + " " + Loc.F("%dm", rest.Minutes);
        if (rest.Minutes > 0) return Loc.F("%dm", rest.Minutes) + " " + Loc.F("%ds", rest.Seconds);
        return Loc.F("%ds", rest.Seconds);
    }

    public static string Priority(int priority) => priority switch
    {
        FilePriority.Mixed => "",
        FilePriority.Skip => Loc.T("skip"),
        FilePriority.Low => Loc.T("low"),
        FilePriority.Normal => Loc.T("normal"),
        FilePriority.High => Loc.T("high"),
        _ => "???"
    };
}

public static class FilePriority
{
    public const int Mixed = -1001;
    public const int Skip = -1000;
    public const int Low = -1;
    public const int Normal = 0;
    public const int High = 1;
}
