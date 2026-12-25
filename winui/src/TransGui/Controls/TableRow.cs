using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Controls;
using Windows.Foundation;

namespace TransGui.Controls;

/// <summary>Lays out the cells of one table row and updates them in place.</summary>
public sealed partial class TableRow : Panel
{
    private readonly List<(TableColumn Column, FrameworkElement Cell)> _cells = [];
    private TableView? _table;
    private int _version = -1;

    public void Bind(TableView table, object item)
    {
        if (_table != table || _version != table.LayoutVersion)
        {
            (_table, _version) = (table, table.LayoutVersion);
            Children.Clear();
            _cells.Clear();
            foreach (var c in table.Columns.Where(c => c.Visible))
            {
                var cell = c.CreateCell?.Invoke() ?? new TextBlock
                {
                    TextTrimming = TextTrimming.CharacterEllipsis, TextWrapping = TextWrapping.NoWrap,
                    VerticalAlignment = VerticalAlignment.Center, Margin = new Thickness(8, 0, 8, 0),
                    TextAlignment = c.Align switch { CellAlign.Right => TextAlignment.Right, CellAlign.Center => TextAlignment.Center, _ => TextAlignment.Left }
                };
                _cells.Add((c, cell));
                Children.Add(cell);
            }
        }
        foreach (var (column, cell) in _cells)
        {
            if (cell is TextBlock t && column.CreateCell is null)
            {
                var text = column.Text(item);
                if (t.Text != text) t.Text = text;
                if (t.FontSize != table.RowFontSize) t.FontSize = table.RowFontSize;
            }
            column.UpdateCell?.Invoke(cell, item);
        }
    }

    protected override Size MeasureOverride(Size availableSize)
    {
        if (_table is null) return new Size(0, 0);
        double width = 0;
        foreach (var (column, cell) in _cells)
        {
            cell.Measure(new Size(column.Width, _table.RowHeight));
            width += column.Width;
        }
        return new Size(width, _table.RowHeight);
    }

    protected override Size ArrangeOverride(Size finalSize)
    {
        double x = 0;
        foreach (var (column, cell) in _cells)
        {
            cell.Arrange(new Rect(x, 0, column.Width, finalSize.Height));
            x += column.Width;
        }
        return finalSize;
    }
}
