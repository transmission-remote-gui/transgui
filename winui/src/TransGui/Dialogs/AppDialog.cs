using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Controls;
using Microsoft.UI.Xaml.Media;
using TransGui.Controls;
using TransGui.Core;
using TransGui.Services;

namespace TransGui.Dialogs;

/// <summary>
/// Base for all dialogs. Only one ContentDialog may be open per window, so they are queued,
/// and problems found inside a dialog are shown in its own message bar.
/// </summary>
internal partial class AppDialog : ContentDialog
{
    private static readonly SemaphoreSlim Gate = new(1, 1);
    private readonly InfoBar _message = new() { IsClosable = true, Severity = InfoBarSeverity.Error };
    private readonly Grid _root = new() { RowSpacing = 8 };

    public static bool IsOpen { get; private set; }

    public AppDialog(string title, double width = 420, double height = double.NaN)
    {
        Style = (Style)Application.Current.Resources["DefaultContentDialogStyle"];
        Title = Loc.T(title);
        Resources["ContentDialogMaxWidth"] = 1100.0;
        Resources["ContentDialogMaxHeight"] = 1000.0;
        CloseButtonText = Loc.T("Cancel");
        DefaultButton = ContentDialogButton.Primary;
        _root.RowDefinitions.Add(new RowDefinition { Height = GridLength.Auto });
        _root.RowDefinitions.Add(new RowDefinition { Height = new GridLength(1, GridUnitType.Star) });
        _root.Children.Add(_message);
        // Leave room for the dialog frame in small windows.
        var available = App.Window.ContentSize;
        _root.Width = Math.Min(width, Math.Max(280, available.Width - 80));
        if (!double.IsNaN(height)) _root.Height = Math.Min(height, Math.Max(200, available.Height - 210));
        Content = _root;
    }

    protected void SetBody(FrameworkElement body)
    {
        Grid.SetRow(body, 1);
        _root.Children.Add(body);
    }

    protected void ShowMessage(string text, InfoBarSeverity severity = InfoBarSeverity.Error)
    {
        _message.Message = text;
        _message.Severity = severity;
        _message.IsOpen = text.Length > 0;
    }

    /// <summary>Runs work behind the primary button; the dialog stays open if it returns false.</summary>
    protected void OnPrimary(string caption, Func<Task<bool>> work)
    {
        PrimaryButtonText = Loc.T(caption);
        PrimaryButtonClick += async (_, e) =>
        {
            var deferral = e.GetDeferral();
            IsPrimaryButtonEnabled = false;
            try
            {
                ShowMessage("");
                e.Cancel = !await work();
            }
            catch (Exception x) when (x is RpcException or IOException or UnauthorizedAccessException)
            {
                e.Cancel = true;
                ShowMessage(x.Message);
            }
            finally
            {
                IsPrimaryButtonEnabled = true;
                deferral.Complete();
            }
        };
    }

    protected void OnPrimary(string caption, Func<bool> work) => OnPrimary(caption, () => Task.FromResult(work()));

    public new async Task<ContentDialogResult> ShowAsync()
    {
        await Gate.WaitAsync();
        try
        {
            await App.Window.WhenLoadedAsync();
            IsOpen = true;
            XamlRoot = App.Window.Content.XamlRoot;
            RequestedTheme = ((FrameworkElement)App.Window.Content).RequestedTheme;
            FlowDirection = ((FrameworkElement)App.Window.Content).FlowDirection;
            return await base.ShowAsync();
        }
        finally
        {
            IsOpen = false;
            Gate.Release();
        }
    }

    public async Task<bool> ConfirmAsync() => await ShowAsync() == ContentDialogResult.Primary;
}

internal static class Message
{
    public static async Task ShowAsync(string text, string? title = null)
    {
        var d = new TextDialog(title ?? AppEnvironment.AppName, text) { CloseButtonText = Loc.T("OK"), DefaultButton = ContentDialogButton.Close };
        await d.ShowAsync();
    }

    public static Task<bool> AskAsync(string text, string yes = "Yes", string no = "No", string title = "Confirmation") =>
        new TextDialog(Loc.T(title), text) { PrimaryButtonText = Loc.T(yes), CloseButtonText = Loc.T(no) }.ConfirmAsync();

    private sealed partial class TextDialog : AppDialog
    {
        public TextDialog(string title, string text) : base(title) =>
            SetBody(new ScrollViewer
            {
                Content = new TextBlock { Text = text, TextWrapping = TextWrapping.Wrap, IsTextSelectionEnabled = true }
            });
    }
}

/// <summary>Single line input, with optional validation.</summary>
internal sealed partial class InputDialog : AppDialog
{
    private readonly TextBox _box;

    public InputDialog(string title, string prompt, string value, string ok = "OK", Func<string, string?>? validate = null,
        int selectionLength = -1) : base(title, 480)
    {
        _box = Ui.Text(value);
        SetBody(Ui.Column(Ui.Label(prompt), _box));
        OnPrimary(ok, () =>
        {
            var error = validate?.Invoke(_box.Text.Trim());
            if (error is null) return true;
            ShowMessage(Loc.T(error));
            return false;
        });
        _box.Loaded += (_, _) =>
        {
            _box.Focus(FocusState.Programmatic);
            if (selectionLength < 0) _box.SelectAll(); else _box.Select(0, selectionLength);
        };
    }

    public async Task<string?> AskAsync() => await ConfirmAsync() ? _box.Text.Trim() : null;
}

internal sealed partial class PasswordDialog : AppDialog
{
    private readonly PasswordBox _box = new();

    public PasswordDialog(string host) : base("Authentication required")
    {
        SetBody(Ui.Column(Ui.Raw(Loc.F("Please enter a password to connect to %s:", host)), _box));
        OnPrimary("OK", () => true);
        _box.Loaded += (_, _) => _box.Focus(FocusState.Programmatic);
    }

    public async Task<string?> AskAsync() => await ConfirmAsync() ? _box.Password : null;
}

internal sealed partial class ColumnsDialog : AppDialog
{
    public ColumnsDialog(TableView table) : base("Columns setup", 380, 460)
    {
        var columns = table.Columns.ToList();
        var checks = columns.ToDictionary(c => c, c => Ui.Check(c.Title, c.Visible));
        var list = new ListView { SelectionMode = ListViewSelectionMode.Single };
        foreach (var c in columns) list.Items.Add(checks[c]);
        list.SelectedIndex = 0;
        var buttons = Ui.Column(Ui.Button("Up", () => Move(-1)), Ui.Button("Down", () => Move(1)));
        SetBody(Ui.Fill(list, buttons));
        OnPrimary("OK", () =>
        {
            var order = list.Items.Select(i => columns.First(c => ReferenceEquals(checks[c], i))).ToList();
            if (!checks.Values.Any(c => c.On())) return false;
            foreach (var c in order) c.Visible = checks[c].On();
            table.Columns.Clear();
            table.Columns.AddRange(order);
            table.RebuildHeader();
            return true;
        });

        void Move(int by)
        {
            var (from, to) = (list.SelectedIndex, list.SelectedIndex + by);
            if (from < 0 || to < 0 || to >= list.Items.Count) return;
            var item = list.Items[from];
            list.Items.RemoveAt(from);
            list.Items.Insert(to, item);
            list.SelectedIndex = to;
        }
    }
}

internal sealed partial class AboutDialog : AppDialog
{
    public AboutDialog() : base("About", 520)
    {
        CloseButtonText = Loc.T("Close");
        DefaultButton = ContentDialogButton.Close;
        var home = new HyperlinkButton { Content = Loc.T("Home page"), NavigateUri = new Uri(MainWindow.HomePage) };
        SetBody(Ui.Column(
            new TextBlock { Text = AppEnvironment.AppName, Style = (Style)Application.Current.Resources["SubtitleTextBlockStyle"] },
            Ui.Raw(Loc.F("Version %s", AppEnvironment.Version) + " · WinUI 3 · .NET " + Environment.Version.ToString(2)),
            Ui.Raw("Based on Transmission Remote GUI\nCopyright (c) 2008-2019 by Yury Sidorov and Transmission Remote GUI working group"),
            Ui.Raw("This program is free software; you can redistribute it and/or modify it under the terms of the GNU General Public License as published by the Free Software Foundation; either version 2 of the License, or (at your option) any later version. It comes with ABSOLUTELY NO WARRANTY."),
            home));
    }
}
