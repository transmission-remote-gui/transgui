using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Automation;
using Microsoft.UI.Xaml.Controls;
using Microsoft.UI.Xaml.Input;
using TransGui.Core;
using Windows.System;

namespace TransGui.Controls;

/// <summary>A command shared by the menus, the toolbar and the keyboard shortcuts.</summary>
public sealed class AppAction(string id, string caption, Action execute, string shortcut = "", string glyph = "",
    Func<bool>? canExecute = null, Func<bool>? isChecked = null)
{
    private readonly List<Control> _controls = [];

    public string Id { get; } = id;
    public string Caption { get; } = Loc.T(caption);
    /// <summary>Extra shortcuts may follow the displayed one, separated by a vertical bar.</summary>
    public string Shortcut { get; set; } = shortcut;
    public bool Enabled => canExecute?.Invoke() ?? true;
    private string Displayed => Shortcut.Split('|')[0];

    public void Execute()
    {
        if (!Enabled) return;
        execute();
        Update();
    }

    public MenuFlyoutItem MenuItem()
    {
        var item = isChecked is null ? new MenuFlyoutItem() : new ToggleMenuFlyoutItem();
        item.Text = Caption;
        item.KeyboardAcceleratorTextOverride = Displayed;
        if (glyph.Length > 0) item.Icon = new FontIcon { Glyph = glyph };
        item.Click += (_, _) => { Execute(); Update(); };
        _controls.Add(item);
        Update();
        return item;
    }

    /// <summary>Flat toolbar button; toggles for actions that have a checked state.</summary>
    public Control ToolbarButton()
    {
        Microsoft.UI.Xaml.Controls.Primitives.ButtonBase b =
            isChecked is null ? new Button() : new Microsoft.UI.Xaml.Controls.Primitives.ToggleButton();
        b.Content = new FontIcon { Glyph = glyph, FontSize = 16 };
        b.Background = new Microsoft.UI.Xaml.Media.SolidColorBrush(Microsoft.UI.Colors.Transparent);
        b.BorderThickness = new Thickness(0);
        b.Padding = new Thickness(9, 7, 9, 7);
        var tip = Caption.TrimEnd('.');
        ToolTipService.SetToolTip(b, Displayed.Length > 0 ? $"{tip} ({Displayed})" : tip);
        AutomationProperties.SetName(b, tip);
        b.Click += (_, _) => { Execute(); Update(); };
        _controls.Add(b);
        Update();
        return b;
    }

    public void Update()
    {
        var enabled = Enabled;
        foreach (var c in _controls)
        {
            if (c.IsEnabled != enabled) c.IsEnabled = enabled;
            if (isChecked is null) continue;
            if (c is ToggleMenuFlyoutItem t) t.IsChecked = isChecked();
            else if (c is Microsoft.UI.Xaml.Controls.Primitives.ToggleButton b) b.IsChecked = isChecked();
        }
    }

    public IEnumerable<(VirtualKey Key, VirtualKeyModifiers Modifiers)> Keys()
    {
        foreach (var s in Shortcut.Split('|', StringSplitOptions.RemoveEmptyEntries))
            if (TryParse(s, out var k, out var m)) yield return (k, m);
    }

    public static bool TryParse(string text, out VirtualKey key, out VirtualKeyModifiers modifiers)
    {
        key = VirtualKey.None;
        modifiers = VirtualKeyModifiers.None;
        foreach (var part in text.Split('+', StringSplitOptions.TrimEntries | StringSplitOptions.RemoveEmptyEntries))
        {
            switch (part.ToLowerInvariant())
            {
                case "ctrl": modifiers |= VirtualKeyModifiers.Control; break;
                case "shift": modifiers |= VirtualKeyModifiers.Shift; break;
                case "alt": modifiers |= VirtualKeyModifiers.Menu; break;
                case "ins": key = VirtualKey.Insert; break;
                case "del": key = VirtualKey.Delete; break;
                case "esc": key = VirtualKey.Escape; break;
                case "bksp": key = VirtualKey.Back; break;
                case [>= '0' and <= '9'] digit: key = VirtualKey.Number0 + (digit[0] - '0'); break;
                default:
                    if (!Enum.TryParse(part, true, out key) || char.IsDigit(part[0])) return false;
                    break;
            }
        }
        return key != VirtualKey.None;
    }
}
