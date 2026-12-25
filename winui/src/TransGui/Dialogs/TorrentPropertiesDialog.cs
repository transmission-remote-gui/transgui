using System.Text.Json.Nodes;
using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Controls;
using TransGui.Controls;
using TransGui.Core;

namespace TransGui.Dialogs;

internal sealed partial class TorrentPropertiesDialog : AppDialog
{
    public static readonly string[] Fields =
        ["id", "name", "maxConnectedPeers", "downloadLimited", "downloadLimit", "uploadLimited", "uploadLimit",
         "seedRatioMode", "seedRatioLimit", "seedIdleMode", "seedIdleLimit", "trackers"];

    public TorrentPropertiesDialog(RpcObject t, IReadOnlyList<int> ids, DaemonSession session, bool showTrackers) :
        base("Torrent properties", 600, 480)
    {
        var rpc = session.RpcVersion;
        var name = ids.Count > 1 ? Loc.F("%d torrents", ids.Count) : t.Str("name");
        var downOn = Ui.Check("Maximum download speed:", t.Bool("downloadLimited"));
        var down = Ui.Number(Math.Max(0, t.Int("downloadLimit")));
        var upOn = Ui.Check("Maximum upload speed:", t.Bool("uploadLimited"));
        var up = Ui.Number(Math.Max(0, t.Int("uploadLimit")));
        var ratioOn = TriState("Seed ratio:", t.Int("seedRatioMode"));
        var ratio = Ui.Number(t.Dbl("seedRatioLimit"), 0, 9999, 0.1);
        var idleOn = TriState("Stop seeding when inactive for:", t.Int("seedIdleMode"));
        var idle = Ui.Number(t.Int("seedIdleLimit"), 0, 99999);
        var peers = Ui.Number(t.Int("maxConnectedPeers"), 1, 65535);
        var old = t.Objects("trackers").Select(x => (Id: x.Int("id"), Url: x.Str("announce"))).ToList();
        var trackers = new TextBox { AcceptsReturn = true, Height = 260, Text = string.Join('\r', old.Select(o => o.Url)) };
        Update();
        foreach (var c in new[] { downOn, upOn, ratioOn, idleOn }) c.Click += (_, _) => Update();

        List<(object?, FrameworkElement)> rows =
        [
            ("Name:", new TextBlock { Text = name, TextTrimming = TextTrimming.CharacterEllipsis }),
            (downOn, Ui.Row(down, Ui.Label("KB/s"))), (upOn, Ui.Row(up, Ui.Label("KB/s")))
        ];
        if (rpc >= 5) rows.Add((ratioOn, ratio));
        if (rpc >= 10) rows.Add((idleOn, Ui.Row(idle, Ui.Label("minutes"))));
        rows.Add(("Peer limit:", peers));
        if (rpc >= 5) rows.Add((null, Ui.Raw("A mixed check box means that the global setting is used.")));
        List<(string, FrameworkElement)> tabs = [("General", Ui.Form([.. rows]))];
        // The trackers of several torrents cannot be edited together.
        if (rpc >= 10 && ids.Count == 1) tabs.Add(("Trackers", Ui.Column(Ui.Label("Trackers:"), trackers)));
        var view = Ui.Tabs([.. tabs]);
        if (showTrackers && tabs.Count > 1) ((SelectorBar)view.Children[0]).SelectedItem = ((SelectorBar)view.Children[0]).Items[1];
        SetBody(view);

        OnPrimary("OK", async () =>
        {
            var a = new JsonObject
            {
                ["ids"] = DaemonSession.IdArray(ids), ["peer-limit"] = peers.Int(),
                [rpc >= 5 ? "downloadLimited" : "speed-limit-down-enabled"] = downOn.On(),
                [rpc >= 5 ? "uploadLimited" : "speed-limit-up-enabled"] = upOn.On()
            };
            if (downOn.On()) a[rpc >= 5 ? "downloadLimit" : "speed-limit-down"] = down.Int();
            if (upOn.On()) a[rpc >= 5 ? "uploadLimit" : "speed-limit-up"] = up.Int();
            if (rpc >= 5)
            {
                a["seedRatioMode"] = Mode(ratioOn);
                if (ratioOn.On()) a["seedRatioLimit"] = ratio.Real();
            }
            if (rpc >= 10)
            {
                a["seedIdleMode"] = Mode(idleOn);
                if (idleOn.On()) a["seedIdleLimit"] = idle.Int();
                if (ids.Count == 1) AddTrackerChanges(a, old, trackers.Text);
            }
            await session.Client.SendAsync("torrent-set", a, ct: session.Token);
            session.Refresh();
            return true;
        });

        void Update()
        {
            down.IsEnabled = downOn.On();
            up.IsEnabled = upOn.On();
            ratio.IsEnabled = ratioOn.On();
            idle.IsEnabled = idleOn.On();
        }
    }

    // Transmission modes: 0 = global setting, 1 = own limit, 2 = unlimited.
    private static CheckBox TriState(string text, int mode) =>
        new() { Content = Loc.T(text), IsThreeState = true, IsChecked = mode switch { 1 => true, 2 => false, _ => null } };

    private static int Mode(CheckBox c) => c.IsChecked switch { true => 1, false => 2, _ => 0 };

    internal static void AddTrackerChanges(JsonObject a, List<(int Id, string Url)> old, string text)
    {
        var urls = text.Split(['\r', '\n'], StringSplitOptions.RemoveEmptyEntries | StringSplitOptions.TrimEntries).Distinct().ToList();
        var added = urls.Where(u => !old.Exists(o => o.Url == u)).ToList();
        var removed = old.Where(o => !urls.Contains(o.Url)).ToList();
        // Pair edits into replacements, so that the tracker keeps its tier.
        var replace = new JsonArray();
        while (added.Count > 0 && removed.Count > 0)
        {
            replace.Add(removed[0].Id);
            replace.Add(added[0]);
            removed.RemoveAt(0);
            added.RemoveAt(0);
        }
        if (replace.Count > 0) a["trackerReplace"] = replace;
        if (added.Count > 0) a["trackerAdd"] = new JsonArray([.. added.Select(u => (JsonNode)u)]);
        if (removed.Count > 0) a["trackerRemove"] = DaemonSession.IdArray(removed.Select(r => r.Id));
    }
}
