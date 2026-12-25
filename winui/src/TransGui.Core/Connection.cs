using System.Runtime.InteropServices;
using System.Runtime.Versioning;
using System.Text;

namespace TransGui.Core;

/// <summary>
/// Protects stored passwords with Windows DPAPI for the current user. Plain Base64 values
/// written by the original application are still understood.
/// </summary>
public static partial class Secret
{
    private const string Prefix = "dpapi:";

    public static string Encode(string value)
    {
        if (value.Length == 0) return "";
        var data = Encoding.UTF8.GetBytes(value);
        return OperatingSystem.IsWindows() ? Prefix + Convert.ToBase64String(Crypt(data, true)) : Convert.ToBase64String(data);
    }

    /// <summary>Returns null if the value was protected by another user or computer.</summary>
    public static string? Decode(string stored)
    {
        if (stored.Length == 0) return "";
        try
        {
            if (stored.StartsWith(Prefix, StringComparison.Ordinal))
                return OperatingSystem.IsWindows()
                    ? Encoding.UTF8.GetString(Crypt(Convert.FromBase64String(stored[Prefix.Length..]), false)) : null;
            return Encoding.UTF8.GetString(Convert.FromBase64String(stored));
        }
        catch (Exception e) when (e is FormatException or ExternalException)
        {
            return null;
        }
    }

    [StructLayout(LayoutKind.Sequential)]
    private struct Blob { public int Size; public nint Data; }

    [LibraryImport("crypt32.dll", SetLastError = true)]
    [return: MarshalAs(UnmanagedType.Bool)]
    private static partial bool CryptProtectData(in Blob input, nint description, nint entropy, nint reserved, nint prompt, int flags, out Blob output);

    [LibraryImport("crypt32.dll", SetLastError = true)]
    [return: MarshalAs(UnmanagedType.Bool)]
    private static partial bool CryptUnprotectData(in Blob input, nint description, nint entropy, nint reserved, nint prompt, int flags, out Blob output);

    [LibraryImport("kernel32.dll")]
    private static partial nint LocalFree(nint handle);

    [SupportedOSPlatform("windows")]
    private static byte[] Crypt(byte[] data, bool protect)
    {
        const int uiForbidden = 1;
        var pin = GCHandle.Alloc(data, GCHandleType.Pinned);
        try
        {
            var input = new Blob { Size = data.Length, Data = pin.AddrOfPinnedObject() };
            Blob output;
            var ok = protect
                ? CryptProtectData(input, 0, 0, 0, 0, uiForbidden, out output)
                : CryptUnprotectData(input, 0, 0, 0, 0, uiForbidden, out output);
            if (!ok) throw new ExternalException("DPAPI", Marshal.GetLastPInvokeError());
            try
            {
                var result = new byte[output.Size];
                Marshal.Copy(output.Data, result, 0, output.Size);
                return result;
            }
            finally { LocalFree(output.Data); }
        }
        finally { pin.Free(); }
    }
}

/// <summary>One [Connection.name] section of the settings file.</summary>
public sealed record Connection
{
    public const string DefaultSpeeds = "0,10,25,50,100,250,500,750,1000,2500,5000,7000";
    public const string AskPassword = "-";

    public string Host { get; init; } = "";
    public int Port { get; init; } = 9091;
    public bool UseSsl { get; init; }
    public bool AllowInvalidCertificate { get; init; }
    public string CertFile { get; init; } = "";
    /// <summary>Encoded secrets; see <see cref="Secret"/>.</summary>
    public string CertPass { get; init; } = "";
    public bool AutoReconnect { get; init; }
    public string UserName { get; init; } = "";
    public string Password { get; init; } = "";
    public string RpcPath { get; init; } = RpcClient.DefaultRpcPath;
    public bool UseProxy { get; init; }
    public bool UseSocks5 { get; init; }
    public string ProxyHost { get; init; } = "";
    public int ProxyPort { get; init; } = 8080;
    public string ProxyUser { get; init; } = "";
    public string ProxyPass { get; init; } = "";
    public string PathMap { get; init; } = "";
    public string DownSpeeds { get; init; } = DefaultSpeeds;
    public string UpSpeeds { get; init; } = DefaultSpeeds;

    public static string SectionOf(string name) => "Connection." + name;

    public static Connection Load(IniFile ini, string name)
    {
        var s = SectionOf(name);
        if (name.Length > 0 && !ini.SectionExists(s)) s = "Connection";
        return new Connection
        {
            Host = ini.ReadString(s, "Host"),
            Port = ini.ReadInt(s, "Port", 9091),
            UseSsl = ini.ReadBool(s, "UseSSL"),
            AllowInvalidCertificate = ini.ReadBool(s, "AllowInvalidCertificate"),
            CertFile = ini.ReadString(s, "CertFile"),
            CertPass = ini.ReadString(s, "CertPass"),
            AutoReconnect = ini.ReadBool(s, "Autoreconnect"),
            UserName = ini.ReadString(s, "UserName"),
            Password = ini.ReadString(s, "Password"),
            RpcPath = ini.ReadString(s, "RpcPath", RpcClient.DefaultRpcPath),
            UseProxy = ini.ReadBool(s, "UseProxy"),
            UseSocks5 = ini.ReadBool(s, "UseSockProxy"),
            ProxyHost = ini.ReadString(s, "ProxyHost"),
            ProxyPort = ini.ReadInt(s, "ProxyPort", 8080),
            ProxyUser = ini.ReadString(s, "ProxyUser"),
            ProxyPass = ini.ReadString(s, "ProxyPass"),
            PathMap = ini.ReadString(s, "PathMap"),
            DownSpeeds = ini.ReadString(s, "DownSpeeds", DefaultSpeeds),
            UpSpeeds = ini.ReadString(s, "UpSpeeds", DefaultSpeeds)
        };
    }

    public void Save(IniFile ini, string name)
    {
        var s = SectionOf(name);
        ini.Write(s, "Host", Host);
        ini.Write(s, "Port", Port);
        ini.Write(s, "UseSSL", UseSsl);
        ini.Write(s, "AllowInvalidCertificate", AllowInvalidCertificate);
        ini.Write(s, "CertFile", CertFile);
        ini.Write(s, "CertPass", CertPass);
        ini.Write(s, "Autoreconnect", AutoReconnect);
        ini.Write(s, "UserName", UserName);
        ini.Write(s, "Password", Password);
        if (RpcPath is "" or RpcClient.DefaultRpcPath) ini.DeleteKey(s, "RpcPath");
        else ini.Write(s, "RpcPath", RpcPath);
        ini.Write(s, "UseProxy", UseProxy);
        ini.Write(s, "UseSockProxy", UseSocks5);
        ini.Write(s, "ProxyHost", ProxyHost);
        ini.Write(s, "ProxyPort", ProxyPort);
        ini.Write(s, "ProxyUser", ProxyUser);
        ini.Write(s, "ProxyPass", ProxyPass);
        ini.Write(s, "PathMap", PathMap);
        ini.Write(s, "DownSpeeds", DownSpeeds);
        ini.Write(s, "UpSpeeds", UpSpeeds);
    }

    public RpcEndpoint ToEndpoint(IniFile ini, string password)
    {
        var timeout = ini.ReadInt("NetWork", "HttpTimeout", 30);
        if (timeout is < 2 or > 999) timeout = 30;
        var connect = ini.ReadInt("NetWork", "ConnectTimeout");
        if (connect is < 1 or > 999) connect = timeout;
        return new RpcEndpoint
        {
            Host = Host, Port = Port, UseSsl = UseSsl, AllowInvalidCertificate = AllowInvalidCertificate,
            CertificateFile = CertFile, CertificatePassword = Secret.Decode(CertPass) ?? "",
            RpcPath = RpcPath, UserName = UserName, Password = password,
            ProxyUrl = UseProxy && ProxyHost.Length > 0 ? $"{(UseSocks5 ? "socks5" : "http")}://{ProxyHost}:{ProxyPort}" : null,
            ProxyUser = ProxyUser, ProxyPassword = Secret.Decode(ProxyPass) ?? "",
            Timeout = TimeSpan.FromSeconds(timeout), ConnectTimeout = TimeSpan.FromSeconds(connect)
        };
    }

    public static List<string> Names(IniFile ini)
    {
        var count = Math.Clamp(ini.ReadInt("Hosts", "Count"), 0, 1000);
        return Enumerable.Range(1, count).Select(i => ini.ReadString("Hosts", "Host" + i))
            .Where(s => s.Length > 0).Distinct().ToList();
    }

    public static void SaveNames(IniFile ini, IReadOnlyList<string> names, string current)
    {
        var old = ini.ReadInt("Hosts", "Count");
        ini.Write("Hosts", "CurHost", current);
        ini.Write("Hosts", "Count", names.Count);
        for (var i = 0; i < names.Count; i++) ini.Write("Hosts", "Host" + (i + 1), names[i]);
        for (var i = names.Count; i < old && i < 1000; i++) ini.DeleteKey("Hosts", "Host" + (i + 1));
    }
}
