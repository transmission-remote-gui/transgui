using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Automation;
using Microsoft.UI.Xaml.Controls;
using Microsoft.UI.Xaml.Media;
using TransGui.Core;

namespace TransGui.Controls;

/// <summary>Icon followed by text.</summary>
public sealed partial class IconCell : Grid
{
    private readonly FontIcon _icon = new() { FontSize = 13, Margin = new Thickness(6, 0, 0, 0) };
    private readonly TextBlock _text = new() { TextTrimming = TextTrimming.CharacterEllipsis, VerticalAlignment = VerticalAlignment.Center, Margin = new Thickness(6, 0, 8, 0) };

    public IconCell()
    {
        ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
        ColumnDefinitions.Add(new ColumnDefinition { Width = new GridLength(1, GridUnitType.Star) });
        SetColumn(_text, 1);
        Children.Add(_icon);
        Children.Add(_text);
    }

    public void Set(string glyph, string brush, string text, double fontSize, bool strikeout = false)
    {
        if (_icon.Glyph != glyph) _icon.Glyph = glyph;
        _icon.Foreground = Ui.Brush(brush);
        if (_text.Text != text) _text.Text = text;
        _text.FontSize = fontSize;
        _text.TextDecorations = strikeout ? Windows.UI.Text.TextDecorations.Strikethrough : Windows.UI.Text.TextDecorations.None;
    }
}

/// <summary>Bar that fills a share of its width. It is arranged directly, without extra layout passes.</summary>
public sealed partial class FillBar : Panel
{
    private readonly Border _bar = new();
    private double _share;

    public FillBar(string brush, double opacity = 1)
    {
        _bar.Background = Ui.Brush(brush);
        _bar.Opacity = opacity;
        Children.Add(_bar);
    }

    public void Set(double percent)
    {
        var share = Math.Clamp(percent, 0, 100) / 100;
        if (share == _share) return;
        _share = share;
        InvalidateArrange();
    }

    protected override Windows.Foundation.Size MeasureOverride(Windows.Foundation.Size availableSize)
    {
        _bar.Measure(availableSize);
        return new Windows.Foundation.Size(0, 0);
    }

    protected override Windows.Foundation.Size ArrangeOverride(Windows.Foundation.Size finalSize)
    {
        _bar.Arrange(new Windows.Foundation.Rect(0, 0, finalSize.Width * _share, finalSize.Height));
        return finalSize;
    }
}

/// <summary>Percentage drawn over a bar.</summary>
public sealed partial class ProgressCell : Grid
{
    private readonly FillBar _bar = new("AccentFillColorSecondaryBrush", 0.45);
    private readonly TextBlock _text = new() { HorizontalAlignment = HorizontalAlignment.Center, VerticalAlignment = VerticalAlignment.Center };

    public ProgressCell()
    {
        Margin = new Thickness(4, 3, 4, 3);
        CornerRadius = new CornerRadius(3);
        Background = Ui.Brush("ControlFillColorSecondaryBrush");
        BorderBrush = Ui.Brush("ControlStrokeColorDefaultBrush");
        BorderThickness = new Thickness(1);
        Children.Add(_bar);
        Children.Add(_text);
    }

    public void Set(double percent, double fontSize)
    {
        var text = Fmt.Percent(percent);
        if (_text.Text != text) _text.Text = text;
        _text.FontSize = fontSize - 1;
        _bar.Set(percent);
    }
}

/// <summary>Country flag followed by the country name.</summary>
public sealed partial class FlagCell : Grid
{
    private readonly Image _image = new() { Width = 16, Height = 11, Margin = new Thickness(8, 0, 0, 0) };
    private readonly TextBlock _text = new() { TextTrimming = TextTrimming.CharacterEllipsis, VerticalAlignment = VerticalAlignment.Center, Margin = new Thickness(6, 0, 8, 0) };

    public FlagCell()
    {
        ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
        ColumnDefinitions.Add(new ColumnDefinition { Width = new GridLength(1, GridUnitType.Star) });
        SetColumn(_text, 1);
        Children.Add(_image);
        Children.Add(_text);
    }

    public void Set(ImageSource? flag, string text, double fontSize)
    {
        _image.Source = flag;
        _image.Visibility = flag is null ? Visibility.Collapsed : Visibility.Visible;
        _text.Text = text;
        _text.FontSize = fontSize;
    }
}

/// <summary>File or folder name with its expander, check box and icon.</summary>
public sealed partial class FileCell : Grid
{
    private readonly Border _expander = new() { Width = 20, Background = new SolidColorBrush(Microsoft.UI.Colors.Transparent) };
    private readonly FontIcon _chevron = new() { FontSize = 9 };
    private readonly CheckBox _check = new() { MinWidth = 0, MinHeight = 0, Padding = new Thickness(0), IsTabStop = false, VerticalAlignment = VerticalAlignment.Center, RenderTransformOrigin = new Windows.Foundation.Point(0.5, 0.5), RenderTransform = new ScaleTransform { ScaleX = 0.8, ScaleY = 0.8 } };
    private readonly FontIcon _icon = new() { FontSize = 13 };
    private readonly TextBlock _text = new() { TextTrimming = TextTrimming.CharacterEllipsis, VerticalAlignment = VerticalAlignment.Center, Margin = new Thickness(6, 0, 8, 0) };
    private FileNode? _node;

    public FileCell(Action<FileNode> toggleExpand, Action<FileNode, bool> toggleCheck)
    {
        for (var i = 0; i < 3; i++) ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
        ColumnDefinitions.Add(new ColumnDefinition { Width = new GridLength(1, GridUnitType.Star) });
        _expander.Child = _chevron;
        Children.Add(_expander);
        SetColumn(_check, 1);
        Children.Add(_check);
        SetColumn(_icon, 2);
        Children.Add(_icon);
        SetColumn(_text, 3);
        Children.Add(_text);
        _expander.Tapped += (_, e) => { e.Handled = true; if (_node is { IsFolder: true }) toggleExpand(_node); };
        _expander.DoubleTapped += (_, e) => e.Handled = true;
        _check.DoubleTapped += (_, e) => e.Handled = true;
        // A partially selected folder becomes fully selected.
        _check.Click += (_, _) => { if (_node is not null) toggleCheck(_node, _node.IsChecked != true); };
    }

    public void Set(FileNode node, bool tree, string name, double fontSize)
    {
        _node = node;
        Padding = new Thickness(tree ? node.Level * 18 : 0, 0, 0, 0);
        _expander.Visibility = tree ? Visibility.Visible : Visibility.Collapsed;
        _chevron.Glyph = !node.IsFolder ? "" : node.IsExpanded ? "\uE70D" : "\uE76C";
        // Setting IsThreeState permanently would let a click cycle through the mixed state.
        _check.IsThreeState = node.IsChecked is null;
        _check.IsChecked = node.IsChecked;
        AutomationProperties.SetName(_check, node.Name);
        _icon.Glyph = node.IsFolder ? "\uE8B7" : "\uE8A5";
        if (_text.Text != name) _text.Text = name;
        _text.FontSize = fontSize;
    }
}
