using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Controls;
using TransGui.Controls;
using TransGui.Core;
using TransGui.Services;

namespace TransGui.Dialogs;

internal sealed partial class OptionsDialog : AppDialog
{
    public bool RestartNeeded { get; private set; }

    public OptionsDialog(IniFile ini) : base("Application options", 600, 520)
    {
        const string s = "Interface";
        var refresh = Ui.Number(ini.ReadInt(s, "RefreshInterval", 5), 1, 9999);
        var refreshMin = Ui.Number(ini.ReadInt(s, "RefreshIntervalMin", 20), 1, 9999);
        var average = Ui.Check("Average out transfer speeds to eliminate fluctuations", ini.ReadBool(s, "CalcAvg", true));
        var prompt = Ui.Check("Prompt for download options when adding a new torrent", ini.ReadBool(s, "ShowAddTorrentWindow", true));
        var delete = Ui.Check("Delete a .torrent file after a successful addition", ini.ReadBool(s, "DeleteTorrentFile"));
        var clipboard = Ui.Check("Automatically add torrent links from the clipboard", ini.ReadBool(s, "LinksFromClipboard", true));
        var watch = Ui.Text(ini.ReadString(s, "WatchLocalFolder"));
        var watchTo = Ui.Text(ini.ReadString(s, "WatchDestinationFolder"));
        var watchEvery = Ui.Number(Math.Max(1, ini.ReadInt(s, "WatchInterval", 1)), 1, 1440);

        var language = new ComboBox { MinWidth = 260 };
        var files = new List<string> { "", "-" };
        language.Items.Add(Loc.T("Default"));
        language.Items.Add("English");
        foreach (var (name, file) in Loc.Available(AppEnvironment.LangDir))
        {
            if (file.EndsWith(".en", StringComparison.OrdinalIgnoreCase)) continue;
            language.Items.Add(name);
            files.Add(file);
        }
        var oldFile = ini.ReadString(s, "TranslationFile");
        language.SelectedIndex = Math.Max(0, files.FindIndex(f => f.Equals(oldFile, StringComparison.OrdinalIgnoreCase)));
        var oldRtl = ini.ReadInt(s, "IgnoreRightLeft") is 2 or 3 or 4;
        var rtl = Ui.Check("Right->Left", oldRtl);
        var font = Ui.Number(ini.ReadInt(s, "Scaling", 100), 70, 250, 5);

        var trayAlways = Ui.Check("Tray icon always visible", ini.ReadBool(s, "TrayIconAlways", true));
        var trayMin = Ui.Check("Minimize to tray", ini.ReadBool(s, "TrayMinimize", true));
        var trayClose = Ui.Check("Close to tray", ini.ReadBool(s, "TrayClose"));
        var notify = Ui.Check("Show notifications in tray icon", ini.ReadBool(s, "TrayNotify", true));
        var torrents = Ui.Check("", Shell.HandlesTorrents);
        torrents.Content = Loc.F("Handle .torrent files by %s", AppEnvironment.AppName);
        var magnets = Ui.Check("", Shell.HandlesMagnets);
        magnets.Content = Loc.F("Handle magnet links by %s", AppEnvironment.AppName);
        var check = Ui.Check("Check for new version every:", ini.ReadBool(s, "CheckNewVersion"));
        var days = Ui.Number(ini.ReadInt(s, "CheckNewVersionDays", 5), 1, 999);

        SetBody(Ui.Tabs(
            ("General", Ui.Column(
                Ui.Heading("Add torrent"), prompt, delete, clipboard,
                Ui.Heading("Data display"),
                Ui.Form(("Data refresh interval:", Ui.Row(refresh, Ui.Label("seconds"))),
                    ("Data refresh interval when minimized:", Ui.Row(refreshMin, Ui.Label("seconds"))),
                    ("Font size:", Ui.Row(font, Ui.Raw("%")))),
                average)),
            ("Advanced", Ui.Column(
                Ui.Form(("Language:", language), (null, rtl)),
                Ui.Heading("Tray icon"), trayAlways, trayMin, trayClose, notify,
                Ui.Heading("System integration"), torrents, magnets,
                Ui.Row(check, days, Ui.Label("days")))),
            ("Watch folder", Ui.Column(
                Ui.Label("Torrent files that appear in this local folder are added automatically and then deleted from it."),
                Ui.Form(("Local folder:", Ui.Fill(watch, Ui.Button("Browse...", async () => { if (await Shell.PickFolderAsync() is { } f) watch.Text = f; }))),
                    ("Destination folder:", watchTo),
                    ("Check every:", Ui.Row(watchEvery, Ui.Label("minutes"))))))));

        OnPrimary("OK", () =>
        {
            if (watch.Text.Trim().Length > 0 && !Directory.Exists(watch.Text.Trim()))
            {
                ShowMessage(Loc.T("The watch folder does not exist."));
                return false;
            }
            Shell.HandlesTorrents = torrents.On();
            Shell.HandlesMagnets = magnets.On();
            ini.Write(s, "RefreshInterval", refresh.Int());
            ini.Write(s, "RefreshIntervalMin", refreshMin.Int());
            ini.Write(s, "CalcAvg", average.On());
            ini.Write(s, "ShowAddTorrentWindow", prompt.On());
            ini.Write(s, "DeleteTorrentFile", delete.On());
            ini.Write(s, "LinksFromClipboard", clipboard.On());
            ini.Write(s, "WatchLocalFolder", watch.Text.Trim());
            ini.Write(s, "WatchDestinationFolder", watchTo.Text.Trim());
            ini.Write(s, "WatchInterval", watchEvery.Int());
            ini.Write(s, "TranslationFile", files[language.SelectedIndex]);
            ini.Write(s, "IgnoreRightLeft", rtl.On() ? 2 : 0);
            ini.Write(s, "Scaling", font.Int());
            ini.Write(s, "TrayIconAlways", trayAlways.On());
            ini.Write(s, "TrayMinimize", trayMin.On());
            ini.Write(s, "TrayClose", trayClose.On());
            ini.Write(s, "TrayNotify", notify.On());
            ini.Write(s, "CheckNewVersion", check.On());
            ini.Write(s, "CheckNewVersionDays", days.Int());
            ini.Save();
            RestartNeeded = files[language.SelectedIndex] != oldFile || rtl.On() != oldRtl;
            return true;
        });
    }
}
