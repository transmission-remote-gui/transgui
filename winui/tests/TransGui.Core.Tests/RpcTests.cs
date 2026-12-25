using System.Net;
using System.Net.Sockets;
using System.Text.Json.Nodes;
using MockDaemon;
using TransGui.Core;

namespace TransGui.Core.Tests;

[TestClass]
public sealed class RpcTests
{
    private static int FreePort()
    {
        using var l = new TcpListener(IPAddress.Loopback, 0);
        l.Start();
        return ((IPEndPoint)l.LocalEndpoint).Port;
    }

    private static RpcEndpoint Endpoint(int port) => new() { Host = "127.0.0.1", Port = port, Timeout = TimeSpan.FromSeconds(10) };

    private sealed class Sink : ISessionSink
    {
        public readonly TorrentStore Store = new();
        public readonly TaskCompletionSource<RpcObject?> Details = new(TaskCreationOptions.RunContinuationsAsynchronously);
        public readonly TaskCompletionSource<RpcException> Error = new(TaskCreationOptions.RunContinuationsAsynchronously);
        public readonly TaskCompletionSource Torrents = new(TaskCreationOptions.RunContinuationsAsynchronously);
        public void OnSession(RpcObject session) { }
        public void OnTorrents(IReadOnlyList<RpcObject> t) { Store.Apply(t, 17, false, TimeSpan.FromSeconds(1)); Torrents.TrySetResult(); }
        public void OnDetails(DetailsKind kind, int id, RpcObject? data) { if (kind == DetailsKind.Files) Details.TrySetResult(data); }
        public void OnFatalError(RpcException error) => Error.TrySetResult(error);
    }

    [TestMethod]
    [Timeout(20000)]
    public async Task SessionPollsTorrentsAndDetails()
    {
        var port = FreePort();
        using var daemon = new Daemon(port, 9);
        var sink = new Sink();
        using var session = new DaemonSession(new RpcClient(Endpoint(port)), sink) { RefreshInterval = TimeSpan.FromMilliseconds(200) };
        var run = session.RunAsync();
        await sink.Torrents.Task;
        Assert.AreEqual(17, session.RpcVersion);
        Assert.HasCount(9, sink.Store.Items);
        Assert.IsFalse(sink.Store.NeedsFullInfo);
        session.SetDetails(DetailsKind.Files, 2);
        var files = await sink.Details.Task;
        Assert.HasCount(6, files!.Value.Objects("files"));
        session.Dispose();
        await run;
        Assert.IsFalse(sink.Error.Task.IsCompleted);
    }

    [TestMethod]
    public async Task AuthenticationAndErrors()
    {
        var port = FreePort();
        using var daemon = new Daemon(port, 1, "user:päss");
        using var bad = new RpcClient(Endpoint(port));
        var e = await Assert.ThrowsExactlyAsync<RpcException>(() => bad.SendAsync("session-get"));
        Assert.AreEqual("401: Unauthorized", e.Message);
        Assert.IsFalse(e.IsTransport);
        using var good = new RpcClient(Endpoint(port) with { UserName = "user", Password = "päss" });
        Assert.AreEqual(17, new RpcObject(await good.SendAsync("session-get")).Int("rpc-version"));
        e = await Assert.ThrowsExactlyAsync<RpcException>(() => good.SendAsync("bogus"));
        Assert.AreEqual("no such method", e.Message);
    }

    [TestMethod]
    public async Task FollowsWebRedirect()
    {
        var port = FreePort();
        using var daemon = new Daemon(port, 0);
        using var client = new RpcClient(Endpoint(port) with { RpcPath = "/wrong" });
        await client.SendAsync("session-get");
    }

    [TestMethod]
    [Timeout(20000)]
    public async Task RefusedConnectionIsTransportError()
    {
        var sink = new Sink();
        using var session = new DaemonSession(new RpcClient(Endpoint(FreePort())), sink);
        await session.RunAsync();
        Assert.IsTrue((await sink.Error.Task).IsTransport);
    }

    [TestMethod]
    public async Task ChangesReachTheDaemon()
    {
        var port = FreePort();
        using var daemon = new Daemon(port, 3);
        using var client = new RpcClient(Endpoint(port));
        await client.SendAsync("torrent-set", new JsonObject { ["ids"] = new JsonArray(2), ["files-unwanted"] = new JsonArray(1, 2), ["labels"] = new JsonArray("x") });
        var list = RpcObject.ParseTorrents(await client.SendAsync("torrent-get",
            new JsonObject { ["ids"] = new JsonArray(2), ["fields"] = new JsonArray("id", "wanted", "labels") }));
        Assert.AreEqual(4, list[0].Arr("wanted").Count(w => RpcObject.ToBool(w)));
        Assert.AreEqual("x", list[0].Arr("labels")[0].GetString());
    }
}
