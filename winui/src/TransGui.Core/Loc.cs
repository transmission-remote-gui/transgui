using System.Globalization;
using System.Text;
using System.Text.RegularExpressions;

namespace TransGui.Core;

/// <summary>
/// Runtime localization that reads the existing lang/transgui.* files. English source
/// strings are the keys; printf-style placeholders are kept as they are in those files.
/// </summary>
public static partial class Loc
{
    private static Dictionary<string, string> _map = new(StringComparer.Ordinal);

    public static string Language { get; private set; } = "English";

    [GeneratedRegex(@"\s*\(&.\)")]
    private static partial Regex AccessKeySuffix();

    private static string Strip(string s) =>
        AccessKeySuffix().Replace(s, "").Replace("&&", "\u0001").Replace("&", "").Replace('\u0001', '&');

    public static void Reset()
    {
        _map = new(StringComparer.Ordinal);
        Language = "English";
    }

    public static bool Load(string fileName)
    {
        if (!File.Exists(fileName)) return false;
        var map = new Dictionary<string, string>(StringComparer.Ordinal);
        var language = "";
        foreach (var line in File.ReadLines(fileName, Encoding.UTF8))
        {
            if (!TryParse(line, out var key, out var value)) continue;
            if (key == "TranslationLanguage") { language = value; continue; }
            if (value.Length == 0) continue;
            map.TryAdd(Strip(key).Replace("~", "\n"), Strip(value).Replace("~", "\n"));
        }
        if (language.Length == 0) return false;
        _map = map;
        Language = language;
        return true;
    }

    private static bool TryParse(string line, out string key, out string value)
    {
        key = value = "";
        int p;
        if (line.StartsWith('"') && (p = line.IndexOf("\"=", 1, StringComparison.Ordinal)) > 0)
        {
            key = line[1..p];
            value = line[(p + 2)..];
            if (value.Length >= 2 && value[0] == '"' && value[^1] == '"') value = value[1..^1];
            return true;
        }
        p = line.IndexOf('=');
        if (p <= 0) return false;
        key = line[..p];
        value = line[(p + 1)..];
        return true;
    }

    /// <summary>Lists available translations as language name and file name pairs.</summary>
    public static IReadOnlyList<(string Language, string File)> Available(string directory)
    {
        var result = new List<(string, string)>();
        if (!Directory.Exists(directory)) return result;
        foreach (var file in Directory.EnumerateFiles(directory, "transgui.*"))
        {
            if (file.EndsWith(".template", StringComparison.OrdinalIgnoreCase)) continue;
            var name = File.ReadLines(file, Encoding.UTF8).Take(5)
                .FirstOrDefault(l => l.StartsWith("TranslationLanguage=", StringComparison.Ordinal));
            if (name is not null) result.Add((name[(name.IndexOf('=') + 1)..].Trim(), Path.GetFileName(file)));
        }
        return result.OrderBy(r => r.Item1, StringComparer.CurrentCulture).ToList();
    }

    /// <summary>Loads the translation matching the UI culture, e.g. pt_br and then pt.</summary>
    public static bool LoadForCulture(string directory, CultureInfo culture)
    {
        var name = culture.Name.ToLowerInvariant().Replace('-', '_');
        if (name.StartsWith("zh", StringComparison.Ordinal))
            name = name.Contains("hant") || name.EndsWith("tw") || name.EndsWith("hk") ? "zh_tw" : "zh";
        if (name is "nb_no" or "nn_no" or "nb" or "nn") name = "no";
        return Load(Path.Combine(directory, "transgui." + name)) ||
               Load(Path.Combine(directory, "transgui." + name.Split('_')[0]));
    }

    /// <summary>Translates a string. Trailing punctuation is not part of the keys in the language files.</summary>
    public static string T(string text)
    {
        if (_map.TryGetValue(text, out var v)) return v;
        var trimmed = text.TrimEnd('.', ':', ' ');
        return trimmed.Length != text.Length && _map.TryGetValue(trimmed, out v) ? v + text[trimmed.Length..] : text;
    }

    /// <summary>Translates a printf-style format string and substitutes %s and %d in order.</summary>
    public static string F(string format, params object?[] args)
    {
        format = T(format);
        var sb = new StringBuilder(format.Length + 32);
        var arg = 0;
        for (var i = 0; i < format.Length; i++)
        {
            if (format[i] != '%' || i + 1 >= format.Length) { sb.Append(format[i]); continue; }
            switch (format[++i])
            {
                case 's' or 'd':
                    sb.Append(arg < args.Length ? Convert.ToString(args[arg++], CultureInfo.CurrentCulture) : "");
                    break;
                case '%': sb.Append('%'); break;
                default: sb.Append('%').Append(format[i]); break;
            }
        }
        return sb.ToString();
    }
}
