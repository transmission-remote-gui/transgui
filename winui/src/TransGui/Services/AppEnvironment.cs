using System.Globalization;
using TransGui.Core;

namespace TransGui.Services;

/// <summary>Home directory, settings file and language, resolved once at startup.</summary>
internal static class AppEnvironment
{
    public const string AppName = "Transmission Remote GUI";

    public static string HomeDir { get; private set; } = "";
    public static IniFile Ini { get; private set; } = null!;
    public static bool StartHidden { get; private set; }
    public static string LangDir { get; } = Path.Combine(AppContext.BaseDirectory, "lang");
    public static string AssetsDir { get; } = Path.Combine(AppContext.BaseDirectory, "Assets");
    public static string GeoIpFile => Path.Combine(HomeDir, "GeoIP.dat");
    public static bool RightToLeft { get; private set; }

    public static string Version { get; } =
        typeof(AppEnvironment).Assembly.GetName().Version is { } v ? $"{v.Major}.{v.Minor}.{v.Build}" : "";

    /// <summary>Consumes the options and returns the remaining arguments: files and links.</summary>
    public static string[] Initialize(string[] args)
    {
        var rest = new List<string>();
        string? home = null;
        foreach (var a in args)
        {
            if (a.StartsWith("--home=", StringComparison.OrdinalIgnoreCase)) home = a[7..].Trim('"');
            else if (a.Equals("--hidden", StringComparison.OrdinalIgnoreCase)) StartHidden = true;
            // Relative paths must be resolved before they reach the first instance.
            else rest.Add(File.Exists(a) ? Path.GetFullPath(a) : a);
        }

        var portable = Path.ChangeExtension(Environment.ProcessPath!, ".ini");
        var localData = Environment.GetFolderPath(Environment.SpecialFolder.LocalApplicationData);
        string iniFile;
        if (!string.IsNullOrEmpty(home))
        {
            HomeDir = Path.GetFullPath(home);
            iniFile = Path.Combine(HomeDir, "transgui.ini");
        }
        else if (File.Exists(portable))
        {
            HomeDir = Path.GetDirectoryName(portable)!;
            iniFile = portable;
        }
        else
        {
            HomeDir = Path.Combine(localData, "TransGuiWinUI");
            iniFile = Path.Combine(HomeDir, "transgui.ini");
            // Take over the connections and preferences of the original application once.
            var original = Path.Combine(localData, "transgui", "transgui.ini");
            if (!File.Exists(iniFile) && File.Exists(original))
            {
                Directory.CreateDirectory(HomeDir);
                File.Copy(original, iniFile);
            }
        }
        Directory.CreateDirectory(HomeDir);
        Ini = new IniFile(iniFile);
        LoadLanguage();
        return [.. rest];
    }

    private static void LoadLanguage()
    {
        var file = Ini.ReadString("Interface", "TranslationFile");
        if (file == "-") return;
        if (file.Length == 0 || !Loc.Load(Path.Combine(LangDir, Path.GetFileName(file))))
            Loc.LoadForCulture(LangDir, CultureInfo.CurrentUICulture);
        RightToLeft = Ini.ReadInt("Interface", "IgnoreRightLeft") is 2 or 3 or 4;
    }

    public static void LogError(Exception? e)
    {
        try { File.AppendAllText(Path.Combine(HomeDir, "error.log"), $"{DateTime.Now:s} {e}{Environment.NewLine}"); }
        catch (Exception x) when (x is IOException or UnauthorizedAccessException) { }
    }
}
