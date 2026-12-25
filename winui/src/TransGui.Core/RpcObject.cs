using System.Text.Json;

namespace TransGui.Core;

/// <summary>
/// Tolerant view over a torrent record. Transmission returns either plain objects or, for
/// RPC 16+, a compact table whose first row holds the field names.
/// </summary>
public readonly struct RpcObject
{
    private readonly JsonElement _element;
    private readonly Dictionary<string, int>? _columns;

    public RpcObject(JsonElement element, Dictionary<string, int>? columns = null)
    {
        _element = element;
        _columns = columns;
    }

    public static List<RpcObject> ParseTorrents(JsonElement args)
    {
        var result = new List<RpcObject>();
        if (!args.TryGetProperty("torrents", out var list) || list.ValueKind != JsonValueKind.Array) return result;
        Dictionary<string, int>? columns = null;
        foreach (var e in list.EnumerateArray())
        {
            if (e.ValueKind == JsonValueKind.Object) result.Add(new RpcObject(e));
            else if (e.ValueKind == JsonValueKind.Array)
            {
                if (columns is null)
                {
                    columns = new(StringComparer.Ordinal);
                    var i = 0;
                    foreach (var name in e.EnumerateArray()) columns[name.GetString() ?? ""] = i++;
                }
                else result.Add(new RpcObject(e, columns));
            }
        }
        return result;
    }

    public bool TryGet(string name, out JsonElement value)
    {
        value = default;
        if (_columns is not null)
        {
            if (!_columns.TryGetValue(name, out var i) || i >= _element.GetArrayLength()) return false;
            value = _element[i];
        }
        else if (_element.ValueKind != JsonValueKind.Object || !_element.TryGetProperty(name, out value)) return false;
        return value.ValueKind is not (JsonValueKind.Null or JsonValueKind.Undefined);
    }

    public bool Has(string name) => TryGet(name, out _);

    public string Str(string name, string def = "") => TryGet(name, out var v)
        ? v.ValueKind == JsonValueKind.String ? v.GetString() ?? def : v.ToString() : def;

    public double Dbl(string name, double def = 0) =>
        TryGet(name, out var v) && v.ValueKind == JsonValueKind.Number && v.TryGetDouble(out var d) ? d : def;

    public int Int(string name, int def = 0) =>
        TryGet(name, out var v) && v.ValueKind == JsonValueKind.Number
            ? (int)Math.Clamp(v.GetDouble(), int.MinValue, int.MaxValue) : def;

    public bool Bool(string name, bool def = false) => TryGet(name, out var v) ? ToBool(v, def) : def;

    public static bool ToBool(JsonElement v, bool def = false) => v.ValueKind switch
    {
        JsonValueKind.True => true,
        JsonValueKind.False => false,
        JsonValueKind.Number => v.GetDouble() != 0,
        _ => def
    };

    public IReadOnlyList<JsonElement> Arr(string name) =>
        TryGet(name, out var v) && v.ValueKind == JsonValueKind.Array ? [.. v.EnumerateArray()] : [];

    public IReadOnlyList<RpcObject> Objects(string name) =>
        Arr(name).Where(e => e.ValueKind == JsonValueKind.Object).Select(e => new RpcObject(e)).ToList();

    public RpcObject? Obj(string name) =>
        TryGet(name, out var v) && v.ValueKind == JsonValueKind.Object ? new RpcObject(v) : null;
}
