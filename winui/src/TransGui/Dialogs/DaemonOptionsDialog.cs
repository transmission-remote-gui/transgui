using System.Text.Json.Nodes;
using Microsoft.UI.Xaml.Controls;
using TransGui.Controls;
using TransGui.Core;

namespace TransGui.Dialogs;

internal sealed partial class DaemonOptionsDialog : AppDialog
{
    public DaemonOptionsDialog(RpcObject s, DaemonSession session) : base("Transmission options", 640, 560)
    {
        var rpc = session.RpcVersion;
        var a = new JsonObject();

        var dir = Ui.Text(s.Str("download-dir"));
        var incompleteOn = Ui.Check("Directory for incomplete files:", s.Bool("incomplete-dir-enabled"));
        var incomplete = Ui.Text(s.Str("incomplete-dir"));
        var part = Ui.Check("Add .part extension to incomplete files", s.Bool("rename-partial-files"));
        var ratioOn = Ui.Check("Seed ratio:", s.Bool("seedRatioLimited"));
        var ratio = Ui.Number(s.Dbl("seedRatioLimit"), 0, 9999, 0.1);
        var idleOn = Ui.Check("Stop seeding when inactive for:", s.Bool("idle-seeding-limit-enabled"));
        var idle = Ui.Number(s.Int("idle-seeding-limit"), 0, 99999);
        var cache = Ui.Number(s.Int("cache-size-mb"), 0, 100000);
        Bind(incompleteOn, incomplete);
        Bind(ratioOn, ratio);
        Bind(idleOn, idle);

        var port = Ui.Number(s.Int(rpc >= 5 ? "peer-port" : "port", 51413), 1, 65535);
        var random = Ui.Check("Pick random port on Transmission launch", s.Bool("peer-port-random-on-start"));
        var forward = Ui.Check("Enable port forwarding", s.Bool("port-forwarding-enabled"));
        var encryption = new ComboBox { MinWidth = 220 };
        string[] modes = ["tolerated", "preferred", "required"];
        foreach (var m in new[] { "Encryption disabled", "Encryption enabled", "Encryption required" }) encryption.Items.Add(Loc.T(m));
        encryption.SelectedIndex = Math.Max(0, Array.IndexOf(modes, s.Str("encryption")));
        var peers = Ui.Number(s.Int(rpc >= 5 ? "peer-limit-global" : "peer-limit"), 1, 65535);
        var pex = Ui.Check("Enable Peer Exchange", s.Bool(rpc >= 5 ? "pex-enabled" : "pex-allowed"));
        var dht = Ui.Check("Enable DHT", s.Bool("dht-enabled"));
        var lpd = Ui.Check("Enable Local Peer Discovery", s.Bool("lpd-enabled"));
        var utp = Ui.Check("Enable µTP", s.Bool("utp-enabled"));
        var blockOn = Ui.Check("Enable blocklist:", s.Bool("blocklist-enabled"));
        var block = Ui.Text(s.Str("blocklist-url"));
        Bind(blockOn, block);
        random.Click += (_, _) => port.IsEnabled = !random.On();
        port.IsEnabled = !random.On();
        Button test = null!;
        test = Ui.Button("Test port", async () =>
        {
            test.IsEnabled = false;
            try
            {
                // The daemon tests the port it uses now, so an edited port has to be applied first.
                await session.Client.SendAsync("session-set", new JsonObject { ["peer-port"] = port.Int() }, ct: session.Token);
                var r = new RpcObject(await session.Client.SendAsync("port-test", ct: session.Token));
                if (r.Bool("port-is-open")) ShowMessage(Loc.T("Incoming port tested successfully."), InfoBarSeverity.Success);
                else ShowMessage(Loc.T("Incoming port is closed. Check your firewall settings."), InfoBarSeverity.Warning);
            }
            catch (RpcException e) { ShowMessage(e.Message); }
            catch (OperationCanceledException) { }
            finally { test.IsEnabled = true; }
        });
        test.IsEnabled = rpc >= 5;

        var downOn = Ui.Check("Maximum download speed:", s.Bool("speed-limit-down-enabled"));
        var down = Ui.Number(s.Int("speed-limit-down"));
        var upOn = Ui.Check("Maximum upload speed:", s.Bool("speed-limit-up-enabled"));
        var up = Ui.Number(s.Int("speed-limit-up"));
        Bind(downOn, down);
        Bind(upOn, up);
        var altOn = Ui.Check("Use alternate bandwidth settings", s.Bool("alt-speed-enabled"));
        var altDown = Ui.Number(s.Int("alt-speed-down"));
        var altUp = Ui.Number(s.Int("alt-speed-up"));
        var auto = Ui.Check("Apply alternate bandwidth settings automatically", s.Bool("alt-speed-time-enabled"));
        var from = Ui.Text(Time(s.Int("alt-speed-time-begin")), 80);
        var to = Ui.Text(Time(s.Int("alt-speed-time-end")), 80);
        var mask = s.Int("alt-speed-time-day");
        var names = System.Globalization.CultureInfo.CurrentUICulture.DateTimeFormat;
        var first = (int)names.FirstDayOfWeek;
        var days = Enumerable.Range(0, 7).Select(i => (first + i) % 7)
            .Select(d => (Bit: 1 << d, Box: new CheckBox { Content = names.AbbreviatedDayNames[d], IsChecked = (mask & 1 << d) != 0, MinWidth = 74 })).ToList();
        Bind(auto, [from, to, .. days.Select(d => d.Box)]);

        var dlQueueOn = Ui.Check("Download queue size:", s.Bool("download-queue-enabled"));
        var dlQueue = Ui.Number(s.Int("download-queue-size"));
        var ulQueueOn = Ui.Check("Upload queue size:", s.Bool("seed-queue-enabled"));
        var ulQueue = Ui.Number(s.Int("seed-queue-size"));
        var stalledOn = Ui.Check("Consider active torrents as stalled when idle for:", s.Bool("queue-stalled-enabled"));
        var stalled = Ui.Number(s.Int("queue-stalled-minutes"), 1);
        Bind(dlQueueOn, dlQueue);
        Bind(ulQueueOn, ulQueue);
        Bind(stalledOn, stalled);

        List<(object?, Microsoft.UI.Xaml.FrameworkElement)> download = [("Default download folder on remote host:", dir)];
        if (rpc >= 7) download.AddRange([(incompleteOn, incomplete), (null, part)]);
        if (rpc >= 5) download.Add((ratioOn, ratio));
        if (rpc >= 10) download.AddRange([(idleOn, Unit(idle, "minutes")), ("Disk cache size:", Unit(cache, "MB"))]);

        List<(object?, Microsoft.UI.Xaml.FrameworkElement)> network =
        [
            ("Incoming port:", Ui.Row(port, test)), (null, random), (null, forward), ("Encryption:", encryption), ("Global peer limit:", peers), (null, pex)
        ];
        if (rpc >= 6) network.Add((null, dht));
        if (rpc >= 9) network.Add((null, lpd));
        if (rpc >= 13) network.Add((null, utp));
        if (rpc >= 5) network.Add((blockOn, block));
        block.Visibility = rpc >= 11 ? Microsoft.UI.Xaml.Visibility.Visible : Microsoft.UI.Xaml.Visibility.Collapsed;

        var bandwidth = Ui.Column(Ui.Heading("Global bandwidth settings"), Ui.Form((downOn, Unit(down, "KB/s")), (upOn, Unit(up, "KB/s"))));
        if (rpc >= 5)
        {
            bandwidth.Children.Add(Ui.Heading("Alternate bandwidth settings"));
            bandwidth.Children.Add(Ui.Form((null, altOn), ("Maximum download speed:", Unit(altDown, "KB/s")), ("Maximum upload speed:", Unit(altUp, "KB/s")), (null, auto)));
            bandwidth.Children.Add(Ui.Row(Ui.Label("From:"), from, Ui.Label("to:"), to));
            bandwidth.Children.Add(Ui.Label("Days:"));
            var grid = new VariableSizedWrapGrid { Orientation = Orientation.Horizontal, MaximumRowsOrColumns = 4 };
            foreach (var d in days) grid.Children.Add(d.Box);
            bandwidth.Children.Add(grid);
        }

        List<(string, Microsoft.UI.Xaml.FrameworkElement)> tabs =
            [("Download", Ui.Form([.. download])), ("Network (WAN)", Ui.Form([.. network])), ("Bandwidth", bandwidth)];
        if (rpc >= 14)
            tabs.Add(("Queue", Ui.Form((dlQueueOn, dlQueue), (ulQueueOn, ulQueue), (stalledOn, Unit(stalled, "minutes")),
                (null, Ui.Label("Torrents that are idle for N minutes aren't counted toward the Download queue or Upload queue")))));
        SetBody(Ui.Tabs([.. tabs]));

        OnPrimary("OK", async () =>
        {
            if (dir.Text.Trim().Length == 0) return Fail("The downloads directory was not specified.");
            if (incompleteOn.On() && incomplete.Text.Trim().Length == 0) return Fail("The directory for incomplete files was not specified.");
            if (!TryTime(from.Text, out var begin) || !TryTime(to.Text, out var end)) return Fail("The invalid time value was entered.");

            a = new JsonObject
            {
                ["download-dir"] = dir.Text.Trim(), ["port-forwarding-enabled"] = forward.On(), ["encryption"] = modes[encryption.SelectedIndex],
                [rpc >= 5 ? "peer-port" : "port"] = port.Int(), [rpc >= 5 ? "peer-limit-global" : "peer-limit"] = peers.Int(),
                [rpc >= 5 ? "pex-enabled" : "pex-allowed"] = pex.On(),
                ["speed-limit-down-enabled"] = downOn.On(), ["speed-limit-up-enabled"] = upOn.On()
            };
            if (downOn.On()) a["speed-limit-down"] = down.Int();
            if (upOn.On()) a["speed-limit-up"] = up.Int();
            if (rpc >= 5)
            {
                a["peer-port-random-on-start"] = random.On();
                a["seedRatioLimited"] = ratioOn.On();
                if (ratioOn.On()) a["seedRatioLimit"] = ratio.Real();
                a["blocklist-enabled"] = blockOn.On();
                a["alt-speed-enabled"] = altOn.On();
                a["alt-speed-down"] = altDown.Int();
                a["alt-speed-up"] = altUp.Int();
                a["alt-speed-time-enabled"] = auto.On();
                if (auto.On())
                {
                    a["alt-speed-time-begin"] = begin;
                    a["alt-speed-time-end"] = end;
                    a["alt-speed-time-day"] = days.Where(d => d.Box.On()).Sum(d => d.Bit);
                }
            }
            if (rpc >= 6) a["dht-enabled"] = dht.On();
            if (rpc >= 7)
            {
                a["incomplete-dir-enabled"] = incompleteOn.On();
                if (incompleteOn.On()) a["incomplete-dir"] = incomplete.Text.Trim();
                a["rename-partial-files"] = part.On();
            }
            if (rpc >= 9) a["lpd-enabled"] = lpd.On();
            if (rpc >= 10)
            {
                a["idle-seeding-limit-enabled"] = idleOn.On();
                if (idleOn.On()) a["idle-seeding-limit"] = idle.Int();
                a["cache-size-mb"] = cache.Int();
            }
            if (rpc >= 11 && blockOn.On()) a["blocklist-url"] = block.Text.Trim();
            if (rpc >= 13) a["utp-enabled"] = utp.On();
            if (rpc >= 14)
            {
                a["download-queue-enabled"] = dlQueueOn.On();
                if (dlQueueOn.On()) a["download-queue-size"] = dlQueue.Int();
                a["seed-queue-enabled"] = ulQueueOn.On();
                if (ulQueueOn.On()) a["seed-queue-size"] = ulQueue.Int();
                a["queue-stalled-enabled"] = stalledOn.On();
                if (stalledOn.On()) a["queue-stalled-minutes"] = stalled.Int();
            }
            await session.Client.SendAsync("session-set", a, ct: session.Token);
            session.Refresh(false, false, true);
            return true;
        });

        bool Fail(string text) { ShowMessage(Loc.T(text)); return false; }
    }

    private static void Bind(CheckBox box, params Control[] targets)
    {
        void Apply() { foreach (var t in targets) t.IsEnabled = box.On(); }
        box.Click += (_, _) => Apply();
        Apply();
    }

    private static StackPanel Unit(NumberBox n, string unit) => Ui.Row(n, Ui.Label(unit));

    private static string Time(int minutes) => $"{minutes / 60 % 24:00}:{minutes % 60:00}";

    private static bool TryTime(string text, out int minutes)
    {
        minutes = 0;
        var p = text.Trim().Split(':');
        if (p.Length != 2 || !int.TryParse(p[0], out var h) || !int.TryParse(p[1], out var m) || h is < 0 or > 23 || m is < 0 or > 59) return false;
        minutes = h * 60 + m;
        return true;
    }
}
