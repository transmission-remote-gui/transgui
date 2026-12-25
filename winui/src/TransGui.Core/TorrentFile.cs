using System.Buffers.Text;
using System.Security.Cryptography;
using System.Text;

namespace TransGui.Core;

/// <summary>Reads the announce URLs and the info hash of a .torrent file.</summary>
public sealed class TorrentFile
{
    public IReadOnlyList<string> Trackers { get; }
    public string InfoHash { get; }

    private TorrentFile(List<string> trackers, string hash) => (Trackers, InfoHash) = (trackers, hash);

    public static TorrentFile Parse(byte[] data)
    {
        var r = new Reader(data);
        if (r.Read(0) is not Dictionary<string, object> root || r.Info is not { } info)
            throw new FormatException(Loc.T("Invalid torrent file."));
        var trackers = new List<string>();
        if (root.GetValueOrDefault("announce-list") is List<object> tiers)
            foreach (var url in tiers.OfType<List<object>>().SelectMany(t => t).OfType<byte[]>())
                trackers.Add(Encoding.UTF8.GetString(url));
        if (trackers.Count == 0 && root.GetValueOrDefault("announce") is byte[] a) trackers.Add(Encoding.UTF8.GetString(a));
        return new TorrentFile(trackers.Distinct().ToList(), Convert.ToHexStringLower(SHA1.HashData(data.AsSpan(info))));
    }

    private sealed class Reader(byte[] d)
    {
        private int _pos;
        public Range? Info { get; private set; }

        private static FormatException Bad() => new(Loc.T("Invalid torrent file."));
        private byte Peek() => _pos < d.Length ? d[_pos] : throw Bad();

        public object Read(int depth)
        {
            if (depth > 64) throw Bad();
            switch (Peek())
            {
                case (byte)'i':
                    _pos++;
                    if (!Utf8Parser.TryParse(d.AsSpan(_pos), out long n, out var used)) throw Bad();
                    _pos += used;
                    if (Peek() != 'e') throw Bad();
                    _pos++;
                    return n;
                case (byte)'l':
                    _pos++;
                    var list = new List<object>();
                    while (Peek() != 'e') list.Add(Read(depth + 1));
                    _pos++;
                    return list;
                case (byte)'d':
                    _pos++;
                    var dict = new Dictionary<string, object>();
                    while (Peek() != 'e')
                    {
                        var key = Encoding.UTF8.GetString(ReadString());
                        var start = _pos;
                        dict[key] = Read(depth + 1);
                        if (depth == 0 && key == "info") Info = start.._pos;
                    }
                    _pos++;
                    return dict;
                default:
                    return ReadString();
            }
        }

        private byte[] ReadString()
        {
            if (!Utf8Parser.TryParse(d.AsSpan(_pos), out int len, out var used) || len < 0) throw Bad();
            _pos += used;
            if (Peek() != ':' || len > d.Length - _pos - 1) throw Bad();
            _pos++;
            var s = d[_pos..(_pos + len)];
            _pos += len;
            return s;
        }
    }
}

public static class TorrentLink
{
    public static bool IsUrl(string s) =>
        s.StartsWith("http:", StringComparison.OrdinalIgnoreCase) ||
        s.StartsWith("https:", StringComparison.OrdinalIgnoreCase) || IsMagnet(s);

    public static bool IsMagnet(string s) => s.StartsWith("magnet:", StringComparison.OrdinalIgnoreCase);

    /// <summary>Accepts a 40 digit hex or 32 character Base32 info hash.</summary>
    public static bool IsHash(string s) =>
        s.Length == 40 && s.All(char.IsAsciiHexDigit) || s.Length == 32 && FromBase32(s) is not null;

    /// <summary>Turns a bare info hash into a magnet link and leaves anything else unchanged.</summary>
    public static string Normalize(string s)
    {
        s = s.Trim();
        return IsHash(s) ? "magnet:?xt=urn:btih:" + s : s;
    }

    /// <summary>Clipboard text counts only if it is a single magnet link, hash or .torrent URL.</summary>
    public static string? FromClipboard(string text)
    {
        var s = text.Trim();
        if (s.Length == 0 || s.AsSpan().IndexOfAny('\n', '\r', '\0') >= 0) return null;
        s = Normalize(s);
        return IsMagnet(s) || IsUrl(s) && s.EndsWith(".torrent", StringComparison.OrdinalIgnoreCase) ? s : null;
    }

    public static (string Hash, List<string> Trackers) ParseMagnet(string link)
    {
        var hash = "";
        var trackers = new List<string>();
        foreach (var part in link[(link.IndexOf('?') + 1)..].Split('&'))
        {
            var p = part.IndexOf('=');
            if (p < 0) continue;
            var value = Uri.UnescapeDataString(part[(p + 1)..].Replace('+', ' '));
            switch (part[..p].ToLowerInvariant())
            {
                case "tr": trackers.Add(value); break;
                case "xt" when hash.Length == 0 && value.StartsWith("urn:btih:", StringComparison.OrdinalIgnoreCase):
                    hash = value[9..];
                    hash = (hash.Length == 32 ? FromBase32(hash) ?? hash : hash).ToLowerInvariant();
                    break;
            }
        }
        return (hash, trackers);
    }

    private static string? FromBase32(string s)
    {
        var bytes = new List<byte>();
        int buffer = 0, bits = 0;
        foreach (var c in s.ToUpperInvariant())
        {
            var v = c switch { >= 'A' and <= 'Z' => c - 'A', >= '2' and <= '7' => c - '2' + 26, _ => -1 };
            if (v < 0) return null;
            buffer = (buffer << 5 | v) & 0xFFFF;
            bits += 5;
            if (bits >= 8) { bits -= 8; bytes.Add((byte)(buffer >> bits)); }
        }
        return Convert.ToHexStringLower(bytes.ToArray());
    }
}
