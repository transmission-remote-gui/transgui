using System.Net;
using System.Net.Sockets;

namespace TransGui.Core;

/// <summary>Country lookup in a legacy MaxMind GeoIP.dat (country edition, IPv4) file.</summary>
public sealed class GeoIp
{
    private const int CountryBegin = 16776960;
    private const int RecordLength = 3;
    private readonly byte[] _data;

    public GeoIp(string fileName) : this(File.ReadAllBytes(fileName)) { }

    public GeoIp(byte[] data) => _data = data;

    public (string Code, string Name)? Lookup(string address)
    {
        if (!IPAddress.TryParse(address, out var ip)) return null;
        if (ip.IsIPv4MappedToIPv6) ip = ip.MapToIPv4();
        if (ip.AddressFamily != AddressFamily.InterNetwork) return null;
        var b = ip.GetAddressBytes();
        var num = (uint)(b[0] << 24 | b[1] << 16 | b[2] << 8 | b[3]);

        var offset = 0;
        for (var depth = 31; depth >= 0; depth--)
        {
            var p = 2 * RecordLength * offset + ((num >> depth & 1) != 0 ? RecordLength : 0);
            if (p + RecordLength > _data.Length) return null;
            var next = _data[p] | _data[p + 1] << 8 | _data[p + 2] << 16;
            if (next >= CountryBegin)
            {
                var i = next - CountryBegin;
                return i > 0 && i < GeoIpCountries.All.Length ? GeoIpCountries.All[i] : null;
            }
            offset = next;
        }
        return null;
    }
}
