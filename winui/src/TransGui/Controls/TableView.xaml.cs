using System.Collections.ObjectModel;
using Microsoft.UI.Input;
using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Automation;
using Microsoft.UI.Xaml.Controls;
using Microsoft.UI.Xaml.Controls.Primitives;
using Microsoft.UI.Xaml.Input;
using Microsoft.UI.Xaml.Media;
using TransGui.Core;
using Windows.Foundation;
using Windows.System;

namespace TransGui.Controls;

/// <summary>
/// Report-style list: sortable, resizable and reorderable columns over a virtualized ListView.
/// Rows are plain objects compared by reference; refreshing keeps selection and scroll position.
/// </summary>
public sealed partial class TableView : UserControl
{
    private const double MinColumnWidth = 24;
    private ObservableCollection<object> _items = [];
    private IReadOnlyList<object> _source = [];
    private ScrollViewer? _scroll;
    private bool _syncing;
    private string _typed = "";
    private DateTime _typedAt;

    public TableView()
    {
        InitializeComponent();
        List.ItemsSource = _items;
        List.ContainerContentChanging += OnContainerContentChanging;
        List.SelectionChanged += (_, _) => { if (!_syncing) SelectionChanged?.Invoke(); };
        List.DoubleTapped += (_, e) => { if (RowAt(e.OriginalSource) is { } r) RowInvoked?.Invoke(r); };
        List.RightTapped += OnRightTapped;
        List.ContextRequested += OnContextRequested;
        List.CharacterReceived += OnCharacterReceived;
        List.PreviewKeyDown += (_, e) => RowKeyDown?.Invoke(e);
        List.Loaded += (_, _) => AttachScroll();
        HeaderHost.SizeChanged += (_, e) =>
            HeaderHost.Clip = new RectangleGeometry { Rect = new Rect(0, 0, e.NewSize.Width, e.NewSize.Height) };
        HeaderHost.RightTapped += (_, e) => { e.Handled = true; HeaderMenuRequested?.Invoke(HeaderHost, e.GetPosition(HeaderHost)); };
    }

    public List<TableColumn> Columns { get; private set; } = [];
    public int SortColumn { get; private set; }
    public bool SortDescending { get; private set; }
    /// <summary>When set, rows are shown in the order given to <see cref="SetRows"/>.</summary>
    public bool ExternalSort { get; set; }
    public double RowFontSize { get; private set; } = 13;
    public double RowHeight => Math.Ceiling(RowFontSize * 1.6 + 5);
    internal int LayoutVersion { get; private set; }

    public event Action? SelectionChanged;
    public event Action? SortChanged;
    public event Action<object>? RowInvoked;
    public event Action<FrameworkElement, Point>? RowMenuRequested;
    public event Action<FrameworkElement, Point>? HeaderMenuRequested;
    public event Action<KeyRoutedEventArgs>? RowKeyDown;

    public ListViewSelectionMode SelectionMode { get => List.SelectionMode; set => List.SelectionMode = value; }
    public IReadOnlyList<object> Rows => _items;
    public IEnumerable<object> SelectedRows => List.SelectedItems;

    /// <summary>The focused row if it is selected, otherwise the first selected one.</summary>
    public object? CurrentRow
    {
        get
        {
            if (List.SelectedItems.Count == 0) return null;
            if (List.SelectedItems.Count > 1 && XamlRoot is not null &&
                FocusManager.GetFocusedElement(XamlRoot) is ListViewItem c &&
                List.ItemFromContainer(c) is { } item && List.SelectedItems.Contains(item)) return item;
            return List.SelectedItems[0];
        }
    }

    public void SetColumns(IEnumerable<TableColumn> columns)
    {
        Columns = [.. columns];
        RebuildHeader();
    }

    public void SetFontSize(double size)
    {
        if (RowFontSize == size) return;
        RowFontSize = size;
        LayoutVersion++;
        RefreshVisible();
        InvalidateRows();
    }

    // ---- Rows -------------------------------------------------------------------------

    public void SetRows(IReadOnlyList<object> rows)
    {
        _source = rows;
        Sync(ExternalSort ? rows : Sorted(rows));
        RefreshVisible();
    }

    private List<object> Sorted(IReadOnlyList<object> rows)
    {
        var list = rows.ToList();
        if (Columns.Count == 0) return list;
        var column = Columns.Find(c => c.Id == SortColumn) ?? Columns[0];
        var name = Columns.MinBy(c => c.Id)!;
        var sign = SortDescending ? -1 : 1;
        // Keys are computed once, and the name keeps equal rows from jumping around.
        var keys = list.ToDictionary(r => r, r => (Key: column.Sort?.Invoke(r), Text: column.Sort is null ? column.Text(r) : "", Name: name.Text(r)),
            ReferenceEqualityComparer.Instance);
        list.Sort((a, b) =>
        {
            var (x, y) = (keys[a], keys[b]);
            var c = x.Key is not null ? x.Key.CompareTo(y.Key) : string.Compare(x.Text, y.Text, StringComparison.CurrentCultureIgnoreCase);
            return c != 0 ? sign * c : string.Compare(x.Name, y.Name, StringComparison.CurrentCultureIgnoreCase);
        });
        return list;
    }

    private void Sync(IReadOnlyList<object> target)
    {
        var selected = List.SelectedItems.ToList();
        var wanted = new HashSet<object>(target, ReferenceEqualityComparer.Instance);
        _syncing = true;
        try
        {
            var moved = 0;
            for (var i = 0; i < Math.Min(target.Count, _items.Count); i++) if (!ReferenceEquals(target[i], _items[i])) moved++;
            moved += Math.Abs(target.Count - _items.Count);
            if (moved == 0) return;
            if (moved > 200)
            {
                // Rebuilding is cheaper than thousands of single change notifications.
                var offset = _scroll?.VerticalOffset ?? 0;
                List.ItemsSource = _items = new ObservableCollection<object>(target);
                if (offset > 0) { List.UpdateLayout(); _scroll?.ChangeView(null, offset, null, true); }
            }
            else
            {
                for (var i = _items.Count - 1; i >= 0; i--) if (!wanted.Contains(_items[i])) _items.RemoveAt(i);
                for (var i = 0; i < target.Count; i++)
                {
                    if (i < _items.Count && ReferenceEquals(_items[i], target[i])) continue;
                    var from = -1;
                    for (var j = i + 1; j < _items.Count; j++) if (ReferenceEquals(_items[j], target[i])) { from = j; break; }
                    if (from == i + 1 && i + 1 < target.Count && !ReferenceEquals(_items[i], target[i + 1]))
                    {
                        // The row at this position moves further down.
                        var row = _items[i];
                        _items.RemoveAt(i);
                        _items.Add(row);
                        continue;
                    }
                    if (from >= 0) _items.RemoveAt(from);
                    _items.Insert(i, target[i]);
                }
            }
            foreach (var s in selected)
                if (wanted.Contains(s) && !List.SelectedItems.Contains(s)) Select(s);
        }
        finally { _syncing = false; }
        if (selected.Any(s => !wanted.Contains(s))) SelectionChanged?.Invoke();
    }

    private void Select(object row)
    {
        if (List.SelectionMode == ListViewSelectionMode.Single) List.SelectedItem = row;
        else List.SelectedItems.Add(row);
    }

    public void SelectOnly(object row, bool scroll = true)
    {
        if (List.SelectedItems.Count != 1 || !ReferenceEquals(List.SelectedItems[0], row)) List.SelectedItem = row;
        if (scroll) List.ScrollIntoView(row);
    }

    public void SelectAll()
    {
        if (List.SelectionMode is ListViewSelectionMode.Extended or ListViewSelectionMode.Multiple) List.SelectAll();
    }

    public void FocusRows()
    {
        if (List.SelectedItem is { } s && List.ContainerFromItem(s) is Control c) c.Focus(FocusState.Programmatic);
        else List.Focus(FocusState.Programmatic);
    }

    /// <summary>Updates the visible cells in place.</summary>
    public void RefreshVisible()
    {
        if (List.ItemsPanelRoot is not { } panel) return;
        foreach (var child in panel.Children)
            if (child is ListViewItem c && List.ItemFromContainer(c) is { } item) BindContainer(c, item, List.IndexFromContainer(c));
    }

    private void BindContainer(SelectorItem container, object item, int index)
    {
        if (container.ContentTemplateRoot is not TableRow row) return;
        row.Bind(this, item);
        container.Background = index % 2 == 1 ? Ui.Brush("SubtleFillColorSecondaryBrush") : null;
        if (Columns.Count > 0) AutomationProperties.SetName(container, Columns.MinBy(c => c.Id)!.Text(item));
    }

    private void OnContainerContentChanging(ListViewBase sender, ContainerContentChangingEventArgs e)
    {
        if (!e.InRecycleQueue) BindContainer(e.ItemContainer, e.Item, e.ItemIndex);
        e.Handled = true;
    }

    private void InvalidateRows()
    {
        if (List.ItemsPanelRoot is not { } panel) return;
        foreach (var child in panel.Children)
            if (child is ListViewItem { ContentTemplateRoot: TableRow r }) r.InvalidateMeasure();
    }

    private object? RowAt(object source)
    {
        for (var e = source as DependencyObject; e is not null && !ReferenceEquals(e, List); e = VisualTreeHelper.GetParent(e))
            if (e is ListViewItem c) return List.ItemFromContainer(c);
        return null;
    }

    private void OnRightTapped(object sender, RightTappedRoutedEventArgs e)
    {
        if (RowAt(e.OriginalSource) is { } row && !List.SelectedItems.Contains(row)) SelectOnly(row, false);
    }

    private void OnContextRequested(UIElement sender, ContextRequestedEventArgs e)
    {
        e.Handled = true;
        if (!e.TryGetPosition(List, out var p)) p = new Point(24, 24);
        else if (RowAt(e.OriginalSource) is { } row && !List.SelectedItems.Contains(row)) SelectOnly(row, false);
        RowMenuRequested?.Invoke(List, p);
    }

    private void OnCharacterReceived(UIElement sender, CharacterReceivedRoutedEventArgs e)
    {
        if (char.IsControl(e.Character) || Columns.Count == 0) return;
        var now = DateTime.UtcNow;
        if (now - _typedAt > TimeSpan.FromSeconds(1)) _typed = "";
        _typedAt = now;
        if (_typed.Length == 0 && e.Character == ' ') return;
        _typed += e.Character;
        var name = Columns.MinBy(c => c.Id)!;
        if (_items.FirstOrDefault(r => name.Text(r).StartsWith(_typed, StringComparison.CurrentCultureIgnoreCase)) is { } hit)
        {
            SelectOnly(hit);
            e.Handled = true;
        }
    }

    private void AttachScroll()
    {
        if (_scroll is not null) return;
        _scroll = Find(List);
        if (_scroll is not null) _scroll.ViewChanged += (_, _) => HeaderShift.X = -_scroll.HorizontalOffset;

        static ScrollViewer? Find(DependencyObject e)
        {
            for (var i = 0; i < VisualTreeHelper.GetChildrenCount(e); i++)
            {
                var c = VisualTreeHelper.GetChild(e, i);
                if ((c as ScrollViewer ?? Find(c)) is { } s) return s;
            }
            return null;
        }
    }

    // ---- Header -----------------------------------------------------------------------

    public void SortBy(int column, bool descending)
    {
        (SortColumn, SortDescending) = (column, descending);
        RebuildHeader();
        if (!ExternalSort) SetRows(_source);
        SortChanged?.Invoke();
    }

    public void RebuildHeader()
    {
        LayoutVersion++;
        Header.Children.Clear();
        foreach (var c in Columns.Where(c => c.Visible)) Header.Children.Add(HeaderCell(c));
        RefreshVisible();
        InvalidateRows();
    }

    private Grid HeaderCell(TableColumn column)
    {
        var cell = new Grid { Width = column.Width, Background = new SolidColorBrush(Microsoft.UI.Colors.Transparent), Tag = column };
        cell.ColumnDefinitions.Add(new ColumnDefinition { Width = new GridLength(1, GridUnitType.Star) });
        cell.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
        var text = new TextBlock
        {
            Text = column.Title, FontSize = 12, VerticalAlignment = VerticalAlignment.Center, Margin = new Thickness(8, 0, 4, 0),
            TextTrimming = TextTrimming.CharacterEllipsis, Foreground = Ui.Brush("TextFillColorSecondaryBrush"),
            TextAlignment = column.Align switch { CellAlign.Right => TextAlignment.Right, CellAlign.Center => TextAlignment.Center, _ => TextAlignment.Left }
        };
        cell.Children.Add(text);
        if (column.Id == SortColumn)
        {
            var mark = new FontIcon { Glyph = SortDescending ? "\uE70D" : "\uE70E", FontSize = 8, Margin = new Thickness(0, 0, 8, 0) };
            Grid.SetColumn(mark, 1);
            cell.Children.Add(mark);
        }
        AutomationProperties.SetName(cell, column.Title);
        ToolTipService.SetToolTip(cell, column.Title);

        var grip = new CursorGrid(InputSystemCursorShape.SizeWestEast) { Width = 8, HorizontalAlignment = HorizontalAlignment.Right };
        grip.Children.Add(new Border { Width = 1, Margin = new Thickness(0, 7, 0, 7), HorizontalAlignment = HorizontalAlignment.Right, Background = Ui.Brush("DividerStrokeColorDefaultBrush") });
        Grid.SetColumnSpan(grip, 2);
        cell.Children.Add(grip);

        double startX = 0, startWidth = 0;
        bool resizing = false, pressed = false, moved = false;
        grip.PointerPressed += (_, e) =>
        {
            resizing = grip.CapturePointer(e.Pointer);
            startX = e.GetCurrentPoint(HeaderHost).Position.X;
            startWidth = column.Width;
            e.Handled = true;
        };
        grip.PointerMoved += (_, e) =>
        {
            if (!resizing) return;
            cell.Width = column.Width = Math.Max(MinColumnWidth, startWidth + e.GetCurrentPoint(HeaderHost).Position.X - startX);
            InvalidateRows();
            e.Handled = true;
        };
        grip.PointerReleased += (_, e) => { grip.ReleasePointerCapture(e.Pointer); e.Handled = true; };
        grip.PointerCaptureLost += (_, _) => resizing = false;

        cell.PointerPressed += (_, e) =>
        {
            if (!e.GetCurrentPoint(cell).Properties.IsLeftButtonPressed) return;
            pressed = cell.CapturePointer(e.Pointer);
            moved = false;
            startX = e.GetCurrentPoint(HeaderHost).Position.X;
        };
        cell.PointerMoved += (_, e) =>
        {
            if (!pressed) return;
            var dx = e.GetCurrentPoint(HeaderHost).Position.X - startX;
            if (!moved && Math.Abs(dx) < 6) return;
            moved = true;
            cell.Opacity = 0.6;
            cell.RenderTransform = new TranslateTransform { X = dx };
        };
        cell.PointerReleased += (_, e) =>
        {
            if (!pressed) return;
            pressed = false;
            var x = e.GetCurrentPoint(Header).Position.X;
            cell.ReleasePointerCapture(e.Pointer);
            if (moved) MoveColumn(column, x);
            else SortBy(column.Id, column.Id == SortColumn && !SortDescending);
        };
        cell.PointerCaptureLost += (_, _) => { pressed = false; cell.Opacity = 1; cell.RenderTransform = null; };
        return cell;
    }

    private void MoveColumn(TableColumn column, double x)
    {
        TableColumn? before = null;
        double left = 0;
        foreach (var c in Columns.Where(c => c.Visible))
        {
            if (x < left + c.Width / 2) { before = c; break; }
            left += c.Width;
        }
        if (before == column) return;
        Columns.Remove(column);
        Columns.Insert(before is null ? Columns.Count : Columns.IndexOf(before), column);
        RebuildHeader();
    }

    // ---- Settings (same keys as the original application) ---------------------------------

    public void LoadLayout(IniFile ini, string section)
    {
        var order = new List<(int Index, TableColumn Column)>();
        for (var i = 0; i < Columns.Count; i++)
        {
            var id = ini.ReadInt(section, "Id" + i, -1);
            if (Columns.Find(c => c.Id == id) is not { } c) continue;
            var width = ini.ReadInt(section, "Width" + i);
            if (width >= MinColumnWidth) c.Width = Math.Min(width, 4000);
            c.Visible = ini.ReadBool(section, "Visible" + i, c.Visible);
            order.Add((ini.ReadInt(section, "Index" + i, i), c));
        }
        var known = order.OrderBy(o => o.Index).Select(o => o.Column).Distinct().ToList();
        Columns = [.. known, .. Columns.Where(c => !known.Contains(c))];
        if (Columns.TrueForAll(c => !c.Visible)) Columns[0].Visible = true;
        var sort = ini.ReadInt(section, "SortColumn", SortColumn);
        if (Columns.Exists(c => c.Id == sort)) SortColumn = sort;
        SortDescending = ini.ReadInt(section, "SortOrder", SortDescending ? 1 : 0) == 1;
        RebuildHeader();
    }

    public void SaveLayout(IniFile ini, string section)
    {
        for (var i = 0; i < Columns.Count; i++)
        {
            ini.Write(section, "Id" + i, Columns[i].Id);
            ini.Write(section, "Width" + i, (int)Columns[i].Width);
            ini.Write(section, "Index" + i, i);
            ini.Write(section, "Visible" + i, Columns[i].Visible);
        }
        ini.Write(section, "SortColumn", SortColumn);
        ini.Write(section, "SortOrder", SortDescending ? 1 : 0);
    }
}
