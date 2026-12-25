using System.Globalization;
using System.Text;
using System.Text.Json;
using TransGui.Core;

namespace TransGui.Core.Tests;

[TestClass]
public sealed class CoreTests
{
    private static readonly string LangDir = Path.Combine(FindRepo(), "lang");
    private string _dir = "";

    private static string FindRepo()
    {
        var d = new DirectoryInfo(AppContext.BaseDirectory);
        while (d is not null && !File.Exists(Path.Combine(d.FullName, "transgui.lpi"))) d = d.Parent;
        return d?.FullName ?? throw new DirectoryNotFoundException("repository root");
    }

    [TestInitialize]
    public void Init()
    {
        CultureInfo.CurrentCulture = CultureInfo.InvariantCulture;
        Loc.Reset();
        _dir = Directory.CreateTempSubdirectory("transgui-test").FullName;
    }

    [TestCleanup]
    public void Cleanup() { Loc.Reset(); Directory.Delete(_dir, true); }

    private static RpcObject Obj(string json) => new(JsonDocument.Parse(json).RootElement.Clone());

    [TestMethod]
    [DataRow(-1d, 0, "-")]
    [DataRow(1000d, 0, "1000 b")]
    [DataRow(1536d, 1, "1.5 KB")]
    [DataRow(5368709120d, 0, "5.00 GB")]
    [DataRow(1099511627776d, 0, "1.000 TB")]
    public void HumanSize(double size, int decimals, string expected) => Assert.AreEqual(expected, Fmt.Size(size, decimals));

    [TestMethod]
    public void Durations()
    {
        Assert.AreEqual("45s", Fmt.Seconds(45));
        Assert.AreEqual("2m, 5s", Fmt.Seconds(125));
        Assert.AreEqual("1h, 30m", Fmt.Seconds(5400));
        Assert.AreEqual("1d, 2h", Fmt.Seconds(93784));
        Assert.AreEqual("", Fmt.Eta(int.MaxValue));
        Assert.AreEqual("3h", Fmt.Eta(10_000));
        Assert.AreEqual("1y 2mo", Fmt.Age(new(2026, 3, 15), new(2025, 1, 10)));
        Assert.AreEqual("1mo 1d", Fmt.Age(new(2026, 3, 1), new(2026, 1, 31)));
    }

    [TestMethod]
    public void IniRoundTrip()
    {
        var file = Path.Combine(_dir, "a.ini");
        File.WriteAllText(file, "[Hosts]\r\n; note\r\nCount=1\r\nHost1=домашний\r\n\r\n[Bool]\r\nA=1\r\nB=0\r\n");
        var ini = new IniFile(file);
        Assert.AreEqual("домашний", ini.ReadString("hosts", "host1"));
        Assert.IsTrue(ini.ReadBool("Bool", "A"));
        Assert.IsFalse(ini.ReadBool("Bool", "B", true));
        ini.Write("Bool", "Text", " padded ");
        ini.Write("Bool", "Evil", "x\r\n[Injected]");
        ini.Save();
        var again = new IniFile(file);
        Assert.AreEqual(" padded ", again.ReadString("Bool", "Text"));
        Assert.IsFalse(again.SectionExists("Injected"));
        StringAssert.Contains(File.ReadAllText(file), "; note");
    }

    [TestMethod]
    public void SecretsRoundTripAndReadLegacyBase64()
    {
        var s = Secret.Encode("pässword");
        Assert.AreEqual("pässword", Secret.Decode(s));
        Assert.AreEqual("secret", Secret.Decode(Convert.ToBase64String("secret"u8)));
        Assert.IsNull(Secret.Decode("dpapi:AAAA"));
        Assert.IsNull(Secret.Decode("not base64!"));
    }

    [TestMethod]
    public void EveryTranslationLoads()
    {
        var all = Loc.Available(LangDir);
        Assert.IsGreaterThan(25, all.Count);
        foreach (var (language, file) in all)
        {
            Assert.IsTrue(Loc.Load(Path.Combine(LangDir, file)), file);
            Assert.AreEqual(language, Loc.Language);
        }
    }

    [TestMethod]
    public void TranslatesFormatsAndStripsAccessKeys()
    {
        Assert.IsTrue(Loc.Load(Path.Combine(LangDir, "transgui.de")));
        Assert.AreEqual("Über", Loc.T("About"));
        Assert.AreEqual("Torrent hinzufügen", Loc.T("Add torrent"));
        Assert.AreEqual("Torrent hinzufügen...", Loc.T("Add torrent..."));
        Assert.AreEqual("5 x 1 MB (3 geladen)", Loc.F("%d x %s (have %d)", 5, "1 MB", 3));
        Assert.AreEqual("untranslated %", Loc.F("untranslated %"));
    }

    [TestMethod]
    public void LanguageFollowsCulture()
    {
        Assert.IsTrue(Loc.LoadForCulture(LangDir, new CultureInfo("pt-BR")));
        StringAssert.Contains(Loc.Language, "Brasil");
        Assert.IsTrue(Loc.LoadForCulture(LangDir, new CultureInfo("de-AT")));
        Assert.AreEqual("German", Loc.Language);
    }

    [TestMethod]
    public void PathMapping()
    {
        var m = new PathMapper(@"/share=\\pch\share|/var/downloads/music=Z:\music|junk");
        Assert.AreEqual(@"\\pch\share\a\b.txt", m.ToLocal("/share/a/b.txt"));
        Assert.AreEqual(@"Z:\music", m.ToLocal("/var/downloads/music"));
        Assert.IsNull(m.ToLocal("/shared/x"));
        Assert.AreEqual("/var/downloads/music/rock", m.ToRemote(@"z:\music\rock"));
        Assert.AreEqual("/share", m.ToRemote(@"\\pch\share\"));
        Assert.IsNull(m.ToRemote(@"C:\other"));
    }

    [TestMethod]
    public void Links()
    {
        var hex = "0123456789abcdef0123456789abcdef01234567";
        Assert.AreEqual("magnet:?xt=urn:btih:" + hex, TorrentLink.FromClipboard($" {hex} "));
        Assert.IsNull(TorrentLink.FromClipboard("https://example.com/"));
        Assert.IsNull(TorrentLink.FromClipboard("magnet:?a\nmagnet:?b"));
        Assert.AreEqual("https://e.com/a.torrent", TorrentLink.FromClipboard("https://e.com/a.torrent"));
        var (hash, trackers) = TorrentLink.ParseMagnet($"magnet:?xt=urn:btih:AAAQEAYEAUDAOCAJBIFQYDIOB4IBCEQT&dn=x&tr=http%3A%2F%2Ft%2Fa&tr=udp%3A%2F%2Fu");
        Assert.AreEqual("000102030405060708090a0b0c0d0e0f10111213", hash);
        CollectionAssert.AreEqual(new[] { "http://t/a", "udp://u" }, trackers);
    }

    [TestMethod]
    public void TorrentFileTrackersAndHash()
    {
        const string info = "d6:lengthi5e4:name1:xe";
        var t = TorrentFile.Parse(Encoding.ASCII.GetBytes($"d8:announce3:a:113:announce-listll3:a:1el3:b:2ee4:info{info}e"));
        CollectionAssert.AreEqual(new[] { "a:1", "b:2" }, t.Trackers.ToArray());
        Assert.AreEqual(Convert.ToHexStringLower(System.Security.Cryptography.SHA1.HashData(Encoding.ASCII.GetBytes(info))), t.InfoHash);
        Assert.ThrowsExactly<FormatException>(() => TorrentFile.Parse("garbage"u8.ToArray()));
        Assert.ThrowsExactly<FormatException>(() => TorrentFile.Parse("d4:info999999:xe"u8.ToArray()));
    }

    [TestMethod]
    public void FileTreeBuildsAndSelects()
    {
        var tree = new FileTree();
        var data = Obj("""{"files":[{"name":"T/b/2.mkv","length":300,"bytesCompleted":150},{"name":"T/a.txt","length":100,"bytesCompleted":100},{"name":"T/b/1.mkv","length":100,"bytesCompleted":0}],"priorities":[0,1,0],"wanted":[1,1,0]}""");
        Assert.IsTrue(tree.Load(7, data));
        Assert.IsFalse(tree.Load(7, data));
        var rows = tree.Rows(FileSort.Name, false);
        CollectionAssert.AreEqual(new[] { "T", "b", "1.mkv", "2.mkv", "a.txt" }, rows.Select(r => r.Name).ToArray());
        Assert.AreEqual(500, rows[0].Size);
        Assert.AreEqual(50, rows[0].Progress);
        Assert.IsNull(rows[0].IsChecked);
        Assert.AreEqual(FilePriority.Mixed, rows[1].Priority);
        rows[1].IsExpanded = false;
        Assert.HasCount(3, tree.Rows(FileSort.Name, false));
        Assert.HasCount(3, tree.Rows(FileSort.Size, true));
        Assert.AreEqual("2.mkv", tree.Rows(FileSort.Size, true)[0].Name);
        tree.SetChecked(rows[1], true);
        var (wanted, unwanted) = tree.PendingChanges();
        CollectionAssert.AreEqual(new[] { 2 }, wanted);
        Assert.IsEmpty(unwanted);
        Assert.IsTrue(rows[0].IsChecked);
        tree.DownloadDir = "/downloads";
        Assert.AreEqual("/downloads/T/b/1.mkv", tree.FullPath(rows[2]));
        Assert.AreEqual("T", FileTree.TopLevelPath(["T/a", "T/b/c"]));
    }

    [TestMethod]
    public void FolderHistoryPersistsAndMatches()
    {
        var ini = new IniFile(Path.Combine(_dir, "h.ini"));
        ini.Write("Interface", "MaxFoldersHistory", 10);
        var h = new FolderHistory(ini, "c");
        for (var i = 0; i < 12; i++) h.Touch("/d" + i + "/");
        h.Touch("/video", "*.avi *.mkv");
        h.Save("LastDownloadDir", "/video");
        var again = new FolderHistory(ini, "c");
        Assert.HasCount(10, again.Items);
        Assert.AreEqual("/video", again.Last("LastDownloadDir"));
        Assert.AreEqual("/video", again.BestMatch([("T/Movie.MKV", 10), ("T/x.txt", 1)])?.Path);
        Assert.IsNull(again.BestMatch([("x.txt", 1)]));
        Assert.IsTrue(FolderHistory.MatchesTemplate("a/tom and jerry 1.avi", "tom*jerry*.avi"));
    }

    [TestMethod]
    public void TorrentStatesAndErrors()
    {
        var store = new TorrentStore();
        List<RpcObject> List(int status, long left, string stats = "[]", string error = "") =>
            [Obj($$"""{"id":1,"name":"n","status":{{status}},"sizeWhenDone":1000,"leftUntilDone":{{left}},"rateDownload":100,"rateUpload":0,"eta":5,"errorString":"{{error}}","trackerStats":{{stats}},"downloadDir":"/d/"}""")];
        Assert.IsEmpty(store.Apply(List(4, 500), 17, true, TimeSpan.FromSeconds(5)));
        var t = store.Find(1)!;
        Assert.AreEqual(50, t.Done);
        Assert.AreEqual(5, t.Eta);
        Assert.AreEqual("/d", t.Path);
        Assert.HasCount(1, store.Apply(List(6, 0), 17, true, TimeSpan.FromSeconds(5)));
        store.Apply(List(0, 0), 17, true, TimeSpan.FromSeconds(5));
        Assert.AreEqual(TorrentStatus.Finished, t.Status);
        Assert.IsTrue(new TorrentFilter(FilterKind.Completed).Matches(t));
        const string bad = """[{"announce":"http://bt1.x.org:80/a","hasAnnounced":true,"lastAnnounceSucceeded":false,"lastAnnounceResult":"boom","seederCount":3}]""";
        store.Apply(List(4, 500, bad, "boom"), 17, true, TimeSpan.FromSeconds(5));
        Assert.AreEqual("Tracker: boom", t.Error);
        Assert.AreEqual("x.org", t.Tracker);
        Assert.IsTrue(t.HasError);
        store.Apply([], 17, true, TimeSpan.FromSeconds(5));
        Assert.IsNull(store.Find(1));
        Assert.AreEqual(TorrentStatus.Stopped, TorrentStore.ParseStatus(16, 13));
    }

    [TestMethod]
    public void GeoIpWalksTree()
    {
        // One node: addresses with the top bit clear are DE, the rest is unknown.
        var de = 16776960 + 56;
        var db = new GeoIp([(byte)de, (byte)(de >> 8), (byte)(de >> 16), 0, 0xFF, 0xFF]);
        Assert.AreEqual(("DE", "Germany"), db.Lookup("10.0.0.1"));
        Assert.IsNull(db.Lookup("200.0.0.1"));
        Assert.IsNull(db.Lookup("2001:db8::1"));
    }
}
