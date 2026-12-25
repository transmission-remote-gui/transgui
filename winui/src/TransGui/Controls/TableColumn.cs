using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Controls;
using TransGui.Core;

namespace TransGui.Controls;

public enum CellAlign { Left, Center, Right }

/// <summary>Describes a column of a <see cref="TableView"/>.</summary>
public sealed class TableColumn(int id, string title, double width, Func<object, string> text)
{
    public int Id { get; } = id;
    public string Title { get; set; } = Loc.T(title);
    public double Width { get; set; } = width;
    public bool Visible { get; set; } = true;
    public CellAlign Align { get; set; }
    public Func<object, string> Text { get; } = text;
    /// <summary>Sort value; the text is used when it is missing.</summary>
    public Func<object, IComparable>? Sort { get; set; }
    /// <summary>Custom cell element; a text block is used when it is missing.</summary>
    public Func<FrameworkElement>? CreateCell { get; set; }
    public Action<FrameworkElement, object>? UpdateCell { get; set; }

    /// <summary>Typed shorthand for the common case.</summary>
    public static TableColumn For<T>(int id, string title, double width, Func<T, string> text,
        Func<T, IComparable>? sort = null, CellAlign align = CellAlign.Left, bool visible = true,
        Func<FrameworkElement>? create = null, Action<FrameworkElement, T>? update = null) =>
        new(id, title, width, o => text((T)o))
        {
            Visible = visible, Align = align,
            Sort = sort is null ? null : o => sort((T)o),
            CreateCell = create,
            UpdateCell = update is null ? null : (e, o) => update(e, (T)o)
        };
}
