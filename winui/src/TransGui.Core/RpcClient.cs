using System.Net;
using System.Net.Http.Headers;
using System.Net.Security;
using System.Security.Cryptography.X509Certificates;
using System.Text;
using System.Text.Json;
using System.Text.Json.Nodes;
using System.Text.RegularExpressions;

namespace TransGui.Core;

/// <param name="isTransport">True when the daemon could not be reached, so a reconnect makes sense.</param>
public sealed class RpcException(string message, bool isTransport = false, Exception? inner = null)
    : Exception(message, inner)
{
    public bool IsTransport { get; } = isTransport;
}

public sealed record RpcEndpoint
{
    public required string Host { get; init; }
    public int Port { get; init; } = 9091;
    public bool UseSsl { get; init; }
    public bool AllowInvalidCertificate { get; init; }
    public string RpcPath { get; init; } = RpcClient.DefaultRpcPath;
    public string UserName { get; init; } = "";
    public string Password { get; init; } = "";
    public string CertificateFile { get; init; } = "";
    public string CertificatePassword { get; init; } = "";
    public string? ProxyUrl { get; init; }
    public string ProxyUser { get; init; } = "";
    public string ProxyPassword { get; init; } = "";
    public TimeSpan Timeout { get; init; } = TimeSpan.FromSeconds(30);
    public TimeSpan ConnectTimeout { get; init; } = TimeSpan.FromSeconds(30);
}

/// <summary>Transmission RPC transport: session id handshake, authentication, proxy and TLS.</summary>
public sealed partial class RpcClient : IDisposable
{
    public const string DefaultRpcPath = "/transmission/rpc";
    private const string SessionHeader = "X-Transmission-Session-Id";

    private readonly HttpClient _http;
    private readonly TimeSpan _timeout;
    private readonly Uri _base;
    private readonly AuthenticationHeaderValue? _auth;
    private volatile string _path;
    private volatile string? _sessionId;
    private int _active;
    private long _activeSince;

    public RpcEndpoint Endpoint { get; }

    public RpcClient(RpcEndpoint endpoint)
    {
        Endpoint = endpoint;
        _timeout = endpoint.Timeout;
        try
        {
            _base = new UriBuilder(endpoint.UseSsl ? "https" : "http", endpoint.Host.Trim('[', ']') is var h && h.Contains(':') ? $"[{h}]" : h, endpoint.Port).Uri;
        }
        catch (UriFormatException e)
        {
            throw new RpcException(e.Message, false, e);
        }
        _path = string.IsNullOrWhiteSpace(endpoint.RpcPath) ? DefaultRpcPath : "/" + endpoint.RpcPath.Trim().TrimStart('/');
        if (endpoint.UserName.Length > 0)
            _auth = new("Basic", Convert.ToBase64String(Encoding.UTF8.GetBytes(endpoint.UserName + ":" + endpoint.Password)));

        var handler = new SocketsHttpHandler
        {
            AllowAutoRedirect = false,
            AutomaticDecompression = DecompressionMethods.All,
            ConnectTimeout = endpoint.ConnectTimeout,
            UseCookies = false,
            // The original never used the system proxy; only an explicit per-connection one.
            UseProxy = endpoint.ProxyUrl is not null
        };
        if (endpoint.ProxyUrl is not null)
        {
            handler.Proxy = new WebProxy(endpoint.ProxyUrl)
            {
                Credentials = endpoint.ProxyUser.Length > 0
                    ? new NetworkCredential(endpoint.ProxyUser, endpoint.ProxyPassword) : null
            };
        }
        if (endpoint.UseSsl)
        {
            var ssl = new SslClientAuthenticationOptions();
            if (endpoint.AllowInvalidCertificate)
                ssl.RemoteCertificateValidationCallback = static (_, _, _, _) => true;
            if (endpoint.CertificateFile.Length > 0)
            {
                try
                {
                    ssl.ClientCertificates = [X509CertificateLoader.LoadPkcs12FromFile(
                        endpoint.CertificateFile, endpoint.CertificatePassword)];
                }
                catch (Exception e)
                {
                    handler.Dispose();
                    throw new RpcException(e.Message, false, e);
                }
            }
            handler.SslOptions = ssl;
        }
        _http = new HttpClient(handler) { Timeout = System.Threading.Timeout.InfiniteTimeSpan };
    }

    /// <summary>How long the oldest pending request has been running; zero when idle.</summary>
    public TimeSpan PendingFor =>
        Volatile.Read(ref _active) == 0 ? TimeSpan.Zero : TimeSpan.FromMilliseconds(Environment.TickCount64 - Volatile.Read(ref _activeSince));

    public async Task<JsonElement> SendAsync(string method, JsonObject? arguments = null,
        TimeSpan? timeout = null, CancellationToken ct = default)
    {
        var request = new JsonObject { ["method"] = method };
        if (arguments is not null) request["arguments"] = arguments;
        var body = Encoding.UTF8.GetBytes(request.ToJsonString());

        if (Interlocked.Increment(ref _active) == 1) Volatile.Write(ref _activeSince, Environment.TickCount64);
        try
        {
            return await SendCoreAsync(body, timeout ?? _timeout, ct).ConfigureAwait(false);
        }
        finally
        {
            Interlocked.Decrement(ref _active);
        }
    }

    private async Task<JsonElement> SendCoreAsync(byte[] body, TimeSpan timeout, CancellationToken ct)
    {
        using var cts = CancellationTokenSource.CreateLinkedTokenSource(ct);
        cts.CancelAfter(timeout);
        try
        {
            var redirected = false;
            for (var attempt = 1; ; attempt++)
            {
                using var msg = new HttpRequestMessage(HttpMethod.Post, new Uri(_base, _path));
                msg.Content = new ByteArrayContent(body);
                msg.Content.Headers.ContentType = new("application/json");
                msg.Headers.Authorization = _auth;
                if (_sessionId is { } id) msg.Headers.TryAddWithoutValidation(SessionHeader, id);

                using var resp = await _http.SendAsync(msg, HttpCompletionOption.ResponseHeadersRead, cts.Token).ConfigureAwait(false);

                if (resp.StatusCode == HttpStatusCode.Conflict && resp.Headers.TryGetValues(SessionHeader, out var ids))
                {
                    _sessionId = ids.First();
                    if (attempt < 3) continue;
                    throw new RpcException(Loc.T("Session ID error."), true);
                }

                // Follow only same-host relative redirects such as /custom/web/ to /custom/rpc.
                if (resp.StatusCode is HttpStatusCode.MovedPermanently or HttpStatusCode.Found && !redirected &&
                    resp.Headers.Location?.OriginalString is { } loc && loc.StartsWith('/') && !loc.StartsWith("//"))
                {
                    if (loc.EndsWith("/web/")) loc = loc[..^4];
                    else if (loc.EndsWith("/web")) loc = loc[..^3];
                    _path = loc + (loc.EndsWith('/') ? "rpc" : "/rpc");
                    redirected = true;
                    attempt--;
                    continue;
                }

                if (resp.StatusCode != HttpStatusCode.OK)
                {
                    var text = HtmlToText(await resp.Content.ReadAsStringAsync(cts.Token).ConfigureAwait(false));
                    throw new RpcException(text.Length > 0 ? text : Loc.F("HTTP error: %d", (int)resp.StatusCode));
                }

                await using var stream = await resp.Content.ReadAsStreamAsync(cts.Token).ConfigureAwait(false);
                return await ParseAsync(stream, cts.Token).ConfigureAwait(false);
            }
        }
        catch (OperationCanceledException e) when (!ct.IsCancellationRequested)
        {
            throw new RpcException(Loc.T("Connection timed out"), true, e);
        }
        catch (HttpRequestException e)
        {
            throw new RpcException((e.InnerException ?? e).Message, true, e);
        }
        catch (IOException e)
        {
            throw new RpcException(e.Message, true, e);
        }
        catch (JsonException e)
        {
            throw new RpcException(Loc.T("Invalid server response."), false, e);
        }
    }

    private static async Task<JsonElement> ParseAsync(Stream stream, CancellationToken ct)
    {
        using var doc = await JsonDocument.ParseAsync(stream, default, ct).ConfigureAwait(false);
        var root = doc.RootElement;
        if (root.ValueKind != JsonValueKind.Object || !root.TryGetProperty("result", out var result) ||
            result.ValueKind != JsonValueKind.String)
            throw new RpcException(Loc.T("Invalid server response."));
        var s = result.GetString()!;
        if (!s.Equals("success", StringComparison.OrdinalIgnoreCase))
            throw new RpcException(s.Trim().Length == 0 ? Loc.T("Unknown error.") : s);
        return root.TryGetProperty("arguments", out var args) && args.ValueKind == JsonValueKind.Object
            ? args.Clone() : JsonSerializer.SerializeToElement(new JsonObject());
    }

    [GeneratedRegex(@"<br\s*/?>|</p>|</h1>", RegexOptions.IgnoreCase)] private static partial Regex BreakTags();
    [GeneratedRegex("<[^>]*>")] private static partial Regex AnyTag();
    [GeneratedRegex("[ \t]+")] private static partial Regex Blanks();
    [GeneratedRegex(@"\s*\n\s*")] private static partial Regex Lines();

    internal static string HtmlToText(string html)
    {
        var p = html.IndexOf("<body", StringComparison.OrdinalIgnoreCase);
        if (p > 0) html = html[p..];
        html = html.Replace("\r", "").Replace('\n', ' ');
        html = AnyTag().Replace(BreakTags().Replace(html, "\n"), "");
        html = Lines().Replace(Blanks().Replace(WebUtility.HtmlDecode(html), " "), "\n").Trim();
        return html.Length > 600 ? html[..600] + "\u2026" : html;
    }

    public void Dispose() => _http.Dispose();
}
