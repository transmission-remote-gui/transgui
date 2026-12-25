using System.ComponentModel;
using System.Diagnostics;
using System.IO.Compression;
using Microsoft.UI.Xaml.Media.Imaging;
using Microsoft.Win32;
using Microsoft.Windows.Storage.Pickers;
using TransGui.Core;

namespace TransGui.Services;

/// <summary>Integration with Explorer, file pickers and per-user file associations.</summary>
internal static class Shell
{
    private const string ProgId = "TransGuiWinUI.torrent";
    private const string Classes = @"Software\Classes\";

    public static void OpenUrl(string url)
    {
        if (Uri.TryCreate(url, UriKind.Absolute, out var u) && u.Scheme is "http" or "https") Execute(url, "");
    }

    public static void Execute(string file, string arguments)
    {
        try { Process.Start(new ProcessStartInfo(file, arguments) { UseShellExecute = true })?.Dispose(); }
        catch (Exception e) when (e is Win32Exception or FileNotFoundException or InvalidOperationException)
        {
            throw new IOException(Loc.F("Unable to execute \"%s\".", file) + "\n" + e.Message, e);
        }
    }

    public static async Task<string?> PickFileAsync(params string[] extensions)
    {
        var picker = new FileOpenPicker(App.Window.AppWindow.Id);
        foreach (var e in extensions) picker.FileTypeFilter.Add(e);
        return (await picker.PickSingleFileAsync())?.Path;
    }

    public static async Task<IReadOnlyList<string>> PickFilesAsync(params string[] extensions)
    {
        var picker = new FileOpenPicker(App.Window.AppWindow.Id);
        foreach (var e in extensions) picker.FileTypeFilter.Add(e);
        return (await picker.PickMultipleFilesAsync()).Select(f => f.Path).ToList();
    }

    public static async Task<string?> PickFolderAsync() =>
        (await new FolderPicker(App.Window.AppWindow.Id).PickSingleFolderAsync())?.Path;

    public static async Task<string?> PickSaveAsync(string name, string extension)
    {
        var picker = new FileSavePicker(App.Window.AppWindow.Id) { SuggestedFileName = name, DefaultFileExtension = extension };
        picker.FileTypeChoices.Add(extension.TrimStart('.').ToUpperInvariant(), [extension]);
        return (await picker.PickSaveFileAsync())?.Path;
    }

    private static string Command => $"\"{Environment.ProcessPath}\" \"%1\"";

    private static bool Has(string key, string command)
    {
        using var k = Registry.CurrentUser.OpenSubKey(Classes + key + @"\shell\open\command");
        return string.Equals(k?.GetValue("") as string, command, StringComparison.OrdinalIgnoreCase);
    }

    private static void SetCommand(string key)
    {
        using (var icon = Registry.CurrentUser.CreateSubKey(Classes + key + @"\DefaultIcon")) icon.SetValue("", $"\"{Environment.ProcessPath}\",0");
        using var k = Registry.CurrentUser.CreateSubKey(Classes + key + @"\shell\open\command");
        k.SetValue("", Command);
    }

    public static bool HandlesTorrents
    {
        get
        {
            using var ext = Registry.CurrentUser.OpenSubKey(Classes + ".torrent");
            return ext?.GetValue("") as string == ProgId && Has(ProgId, Command);
        }
        set
        {
            if (value == HandlesTorrents) return;
            if (value)
            {
                using var ext = Registry.CurrentUser.CreateSubKey(Classes + ".torrent");
                ext.SetValue("", ProgId);
                using (var open = ext.CreateSubKey("OpenWithProgids")) open.SetValue(ProgId, "");
                using (var id = Registry.CurrentUser.CreateSubKey(Classes + ProgId)) id.SetValue("", "Torrent");
                SetCommand(ProgId);
            }
            else
            {
                using (var ext = Registry.CurrentUser.OpenSubKey(Classes + ".torrent", true))
                {
                    if (ext?.GetValue("") as string == ProgId) ext.DeleteValue("", false);
                    using var open = ext?.OpenSubKey("OpenWithProgids", true);
                    open?.DeleteValue(ProgId, false);
                }
                Registry.CurrentUser.DeleteSubKeyTree(Classes + ProgId, false);
            }
        }
    }

    public static bool HandlesMagnets
    {
        get => Has("magnet", Command);
        set
        {
            if (value == HandlesMagnets) return;
            if (value)
            {
                using (var k = Registry.CurrentUser.CreateSubKey(Classes + "magnet"))
                {
                    k.SetValue("", "URL:Magnet link");
                    k.SetValue("URL Protocol", "");
                }
                SetCommand("magnet");
            }
            else Registry.CurrentUser.DeleteSubKeyTree(Classes + "magnet", false);
        }
    }

    private static Dictionary<string, BitmapImage>? _flags;

    /// <summary>Country flag from the bundled archive of the original application.</summary>
    public static BitmapImage? Flag(string countryCode)
    {
        if (_flags is null)
        {
            _flags = new(StringComparer.OrdinalIgnoreCase);
            var file = Path.Combine(AppEnvironment.AssetsDir, "flags.zip");
            if (File.Exists(file))
            {
                using var zip = ZipFile.OpenRead(file);
                foreach (var e in zip.Entries.Where(e => e.Name.EndsWith(".png", StringComparison.OrdinalIgnoreCase)))
                {
                    var ms = new MemoryStream();
                    using (var s = e.Open()) s.CopyTo(ms);
                    ms.Position = 0;
                    var image = new BitmapImage();
                    _ = image.SetSourceAsync(ms.AsRandomAccessStream());
                    _flags[Path.GetFileNameWithoutExtension(e.Name)] = image;
                }
            }
        }
        return _flags.GetValueOrDefault(countryCode);
    }
}
