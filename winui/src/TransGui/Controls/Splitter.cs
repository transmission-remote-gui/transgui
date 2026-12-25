using Microsoft.UI.Input;
using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Controls;
using Microsoft.UI.Xaml.Input;
using Microsoft.UI.Xaml.Media;

namespace TransGui.Controls;

/// <summary>A panel whose pointer cursor can be set; ProtectedCursor is not public.</summary>
public partial class CursorGrid : Grid
{
    public CursorGrid(InputSystemCursorShape shape)
    {
        Background = new SolidColorBrush(Microsoft.UI.Colors.Transparent);
        ProtectedCursor = InputSystemCursor.Create(shape);
    }
}

/// <summary>Drag handle that reports the pointer movement along one axis.</summary>
public sealed partial class Splitter : CursorGrid
{
    private readonly bool _vertical;
    private double _last;
    private bool _dragging;

    /// <param name="vertical">True for a vertical bar that resizes columns.</param>
    public Splitter(bool vertical) : base(vertical ? InputSystemCursorShape.SizeWestEast : InputSystemCursorShape.SizeNorthSouth)
    {
        _vertical = vertical;
        if (vertical) Width = 6; else Height = 6;
        PointerPressed += OnPressed;
        PointerMoved += OnMoved;
        PointerReleased += (_, e) => ReleasePointerCapture(e.Pointer);
        PointerCaptureLost += (_, _) => _dragging = false;
    }

    public event Action<double>? Dragged;

    private double Position(PointerRoutedEventArgs e)
    {
        var p = e.GetCurrentPoint((UIElement)Parent).Position;
        return _vertical ? p.X : p.Y;
    }

    private void OnPressed(object sender, PointerRoutedEventArgs e)
    {
        _dragging = CapturePointer(e.Pointer);
        _last = Position(e);
        e.Handled = true;
    }

    private void OnMoved(object sender, PointerRoutedEventArgs e)
    {
        if (!_dragging) return;
        var p = Position(e);
        Dragged?.Invoke(p - _last);
        _last = p;
    }
}
