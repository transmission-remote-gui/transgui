using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Controls;
using Microsoft.UI.Xaml.Media;
using TransGui.Core;

namespace TransGui.Controls;

/// <summary>Small factory helpers for the code-built dialogs. All captions are localized here.</summary>
internal static class Ui
{
    public static Brush Brush(string key) => (Brush)Application.Current.Resources[key];

    public static TextBlock Label(string text) => new() { Text = Loc.T(text), VerticalAlignment = VerticalAlignment.Center, TextWrapping = TextWrapping.Wrap };

    public static TextBlock Raw(string text) => new() { Text = text, VerticalAlignment = VerticalAlignment.Center, TextWrapping = TextWrapping.Wrap };

    public static TextBlock Heading(string text) => new() { Text = Loc.T(text), Style = (Style)Application.Current.Resources["BodyStrongTextBlockStyle"], Margin = new Thickness(0, 8, 0, 0) };

    public static CheckBox Check(string text, bool value, Action? changed = null)
    {
        var c = new CheckBox { Content = Loc.T(text), IsChecked = value };
        if (changed is not null) c.Click += (_, _) => changed();
        return c;
    }

    public static TextBox Text(string value, double width = double.NaN) => new() { Text = value, Width = width };

    public static NumberBox Number(double value, double min = 0, double max = int.MaxValue, double step = 1) => new()
    {
        Value = value, Minimum = min, Maximum = max, SmallChange = step, Width = 130,
        SpinButtonPlacementMode = NumberBoxSpinButtonPlacementMode.Compact, HorizontalAlignment = HorizontalAlignment.Left
    };

    public static int Int(this NumberBox n) => (int)n.Real();

    public static double Real(this NumberBox n) => double.IsNaN(n.Value) ? n.Minimum : n.Value;

    public static bool On(this CheckBox c) => c.IsChecked == true;

    public static Button Button(string text, Action click)
    {
        var b = new Button { Content = Loc.T(text) };
        b.Click += (_, _) => click();
        return b;
    }

    public static StackPanel Column(params UIElement[] items) => Stack(Orientation.Vertical, 8, items);

    public static StackPanel Row(params UIElement[] items) => Stack(Orientation.Horizontal, 8, items);

    private static StackPanel Stack(Orientation o, double spacing, UIElement[] items)
    {
        var p = new StackPanel { Orientation = o, Spacing = spacing };
        foreach (var i in items) p.Children.Add(i);
        return p;
    }

    /// <summary>One stretched element followed by fixed ones.</summary>
    public static Grid Fill(FrameworkElement main, params FrameworkElement[] rest)
    {
        var g = new Grid { ColumnSpacing = 8 };
        g.ColumnDefinitions.Add(new ColumnDefinition { Width = new GridLength(1, GridUnitType.Star) });
        g.Children.Add(main);
        foreach (var r in rest)
        {
            g.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto });
            Grid.SetColumn(r, g.ColumnDefinitions.Count - 1);
            g.Children.Add(r);
        }
        return g;
    }

    /// <summary>Two-column form; a null label makes the field span both columns.</summary>
    public static Grid Form(params (object? Label, FrameworkElement Field)[] rows)
    {
        var g = new Grid { ColumnSpacing = 12, RowSpacing = 8 };
        g.ColumnDefinitions.Add(new ColumnDefinition { Width = GridLength.Auto, MaxWidth = 300 });
        g.ColumnDefinitions.Add(new ColumnDefinition { Width = new GridLength(1, GridUnitType.Star) });
        foreach (var (label, field) in rows)
        {
            var row = g.RowDefinitions.Count;
            g.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
            if (label is null) Grid.SetColumnSpan(field, 2);
            else
            {
                var l = label as FrameworkElement ?? Label((string)label);
                Grid.SetRow(l, row);
                g.Children.Add(l);
                Grid.SetColumn(field, 1);
                if (label is string s) Microsoft.UI.Xaml.Automation.AutomationProperties.SetName(field, Loc.T(s));
            }
            Grid.SetRow(field, row);
            g.Children.Add(field);
        }
        return g;
    }

    /// <summary>Tabbed content for dialogs. Every page scrolls on its own.</summary>
    public static Grid Tabs(params (string Title, FrameworkElement Page)[] pages)
    {
        var bar = new SelectorBar();
        var host = new Grid();
        foreach (var (title, page) in pages)
        {
            var view = new ScrollViewer { Content = page, Padding = new Thickness(0, 8, 14, 0), Visibility = Visibility.Collapsed };
            host.Children.Add(view);
            bar.Items.Add(new SelectorBarItem { Text = Loc.T(title), Tag = view });
        }
        bar.SelectionChanged += (_, _) =>
        {
            foreach (var i in bar.Items)
                ((UIElement)i.Tag).Visibility = i == bar.SelectedItem ? Visibility.Visible : Visibility.Collapsed;
        };
        bar.SelectedItem = bar.Items[0];
        var g = new Grid();
        g.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
        g.RowDefinitions.Add(new RowDefinition());
        Grid.SetRow(host, 1);
        g.Children.Add(bar);
        g.Children.Add(host);
        return g;
    }
}
