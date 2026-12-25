using System.Runtime.CompilerServices;
using System.Runtime.InteropServices;

namespace TransGui.Services;

internal sealed record TrayMenuItem(string Text, Action? Invoke = null, bool Enabled = true, bool Checked = false,
    IReadOnlyList<TrayMenuItem>? Children = null)
{
    public static readonly TrayMenuItem Separator = new("-");
}

/// <summary>Notification area icon, plus the hidden window that also receives the global hotkey.</summary>
internal sealed unsafe partial class TrayIcon : IDisposable
{
    private const int CallbackMessage = 0x8001;
    private const int HotkeyId = 1;
    private static TrayIcon? _instance;
    private static uint _taskbarCreated;

    private readonly nint _window;
    private readonly nint _icon;
    private string _tip = "";
    private bool _visible;

    public event Action? Clicked;
    public event Action? HotkeyPressed;
    public event Action? SessionEnding;
    public Func<IReadOnlyList<TrayMenuItem>>? BuildMenu { get; set; }

    public TrayIcon(string iconFile)
    {
        _instance = this;
        var module = GetModuleHandle(null);
        fixed (char* name = "TransGuiTrayWindow")
        {
            var wc = new WndClass { Size = sizeof(WndClass), WndProc = &WindowProc, Instance = module, ClassName = name };
            RegisterClassEx(wc);
        }
        // A hidden top-level window rather than a message-only one, to get broadcast messages.
        _window = CreateWindowEx(0, "TransGuiTrayWindow", "", unchecked((int)0x80000000), 0, 0, 0, 0, 0, 0, module, 0);
        _taskbarCreated = RegisterWindowMessage("TaskbarCreated");
        _icon = LoadImage(0, iconFile, 1, GetSystemMetrics(49), GetSystemMetrics(50), 0x10);
    }

    public bool Visible
    {
        get => _visible;
        set
        {
            if (_visible == value) return;
            _visible = value;
            Notify(value ? 0 : 2, 1 | 2 | 4);
        }
    }

    public string Tip
    {
        set
        {
            if (_tip == value) return;
            _tip = value;
            if (_visible) Notify(1, 4);
        }
    }

    public void Balloon(string title, string text)
    {
        if (_visible) Notify(1, 0x10, title, text);
    }

    public bool SetHotkey(uint modifiers, uint key) => key != 0 && RegisterHotKey(_window, HotkeyId, modifiers | 0x4000, key);

    private void Notify(int message, int flags, string title = "", string text = "")
    {
        // The guidelines ask for the taller tooltip flag to be repeated with every tip.
        var d = new NotifyIconData
        {
            Size = sizeof(NotifyIconData), Window = _window, Id = 1, Flags = flags,
            CallbackMessage = CallbackMessage, Icon = _icon, InfoFlags = 1
        };
        Copy(_tip, new Span<char>(d.Tip, 128));
        Copy(text, new Span<char>(d.Info, 256));
        Copy(title, new Span<char>(d.InfoTitle, 64));
        ShellNotifyIcon(message, d);

        static void Copy(string s, Span<char> target) => s.AsSpan(0, Math.Min(s.Length, target.Length - 1)).CopyTo(target);
    }

    private void ShowMenu()
    {
        if (BuildMenu?.Invoke() is not { Count: > 0 } items) return;
        var actions = new List<Action>();
        var menu = Build(items);
        GetCursorPos(out var p);
        SetForegroundWindow(_window);
        var id = TrackPopupMenuEx(menu, 0x100 | 0x2, p.X, p.Y, _window, 0);
        PostMessage(_window, 0, 0, 0);
        DestroyMenu(menu);
        if (id > 0) actions[id - 1]();

        nint Build(IReadOnlyList<TrayMenuItem> list)
        {
            var m = CreatePopupMenu();
            foreach (var i in list)
            {
                if (ReferenceEquals(i, TrayMenuItem.Separator)) { AppendMenu(m, 0x800, 0, null); continue; }
                var flags = (i.Enabled ? 0u : 1u) | (i.Checked ? 8u : 0u);
                var text = i.Text.Replace("&", "&&");
                if (i.Children is not null) AppendMenu(m, flags | 0x10, Build(i.Children), text);
                else
                {
                    actions.Add(i.Invoke ?? (() => { }));
                    AppendMenu(m, flags, actions.Count, text);
                }
            }
            return m;
        }
    }

    [UnmanagedCallersOnly(CallConvs = [typeof(CallConvStdcall)])]
    private static nint WindowProc(nint window, uint message, nint wParam, nint lParam)
    {
        try
        {
            if (_instance is { } t)
            {
                switch (message)
                {
                    case CallbackMessage:
                        switch ((int)lParam)
                        {
                            case 0x202 or 0x405: t.Clicked?.Invoke(); break;
                            case 0x205: t.ShowMenu(); break;
                        }
                        return 0;
                    case 0x312: t.HotkeyPressed?.Invoke(); return 0;
                    case 0x16 when wParam != 0: t.SessionEnding?.Invoke(); return 0;
                }
                if (message == _taskbarCreated && _taskbarCreated != 0 && t._visible) t.Notify(0, 1 | 2 | 4);
            }
        }
        catch (Exception e) { AppEnvironment.LogError(e); }
        return DefWindowProc(window, message, wParam, lParam);
    }

    public void Dispose()
    {
        Visible = false;
        UnregisterHotKey(_window, HotkeyId);
        _instance = null;
        DestroyWindow(_window);
        DestroyIcon(_icon);
    }

    [StructLayout(LayoutKind.Sequential)]
    private struct WndClass
    {
        public int Size, Style;
        public delegate* unmanaged[Stdcall]<nint, uint, nint, nint, nint> WndProc;
        public int ClassExtra, WindowExtra;
        public nint Instance, Icon, Cursor, Background;
        public char* MenuName, ClassName;
        public nint IconSmall;
    }

    [StructLayout(LayoutKind.Sequential, CharSet = CharSet.Unicode)]
    private struct NotifyIconData
    {
        public int Size;
        public nint Window;
        public int Id, Flags, CallbackMessage;
        public nint Icon;
        public fixed char Tip[128];
        public int State, StateMask;
        public fixed char Info[256];
        public int Version;
        public fixed char InfoTitle[64];
        public int InfoFlags;
        public Guid Item;
        public nint BalloonIcon;
    }

    [StructLayout(LayoutKind.Sequential)]
    private struct Point { public int X, Y; }

    [LibraryImport("kernel32.dll", EntryPoint = "GetModuleHandleW", StringMarshalling = StringMarshalling.Utf16)]
    private static partial nint GetModuleHandle(string? name);
    [LibraryImport("user32.dll", EntryPoint = "RegisterClassExW")]
    private static partial ushort RegisterClassEx(in WndClass c);
    [LibraryImport("user32.dll", EntryPoint = "CreateWindowExW", StringMarshalling = StringMarshalling.Utf16)]
    private static partial nint CreateWindowEx(int exStyle, string className, string title, int style, int x, int y, int w, int h, nint parent, nint menu, nint instance, nint param);
    [LibraryImport("user32.dll", EntryPoint = "DefWindowProcW")]
    private static partial nint DefWindowProc(nint window, uint message, nint wParam, nint lParam);
    [LibraryImport("user32.dll")]
    [return: MarshalAs(UnmanagedType.Bool)]
    private static partial bool DestroyWindow(nint window);
    [LibraryImport("user32.dll", EntryPoint = "RegisterWindowMessageW", StringMarshalling = StringMarshalling.Utf16)]
    private static partial uint RegisterWindowMessage(string name);
    [LibraryImport("user32.dll", EntryPoint = "LoadImageW", StringMarshalling = StringMarshalling.Utf16)]
    private static partial nint LoadImage(nint instance, string name, uint type, int cx, int cy, uint flags);
    [LibraryImport("user32.dll")]
    [return: MarshalAs(UnmanagedType.Bool)]
    private static partial bool DestroyIcon(nint icon);
    [LibraryImport("user32.dll")]
    private static partial int GetSystemMetrics(int index);
    [LibraryImport("shell32.dll", EntryPoint = "Shell_NotifyIconW")]
    [return: MarshalAs(UnmanagedType.Bool)]
    private static partial bool ShellNotifyIcon(int message, in NotifyIconData data);
    [LibraryImport("user32.dll")]
    [return: MarshalAs(UnmanagedType.Bool)]
    private static partial bool RegisterHotKey(nint window, int id, uint modifiers, uint key);
    [LibraryImport("user32.dll")]
    [return: MarshalAs(UnmanagedType.Bool)]
    private static partial bool UnregisterHotKey(nint window, int id);
    [LibraryImport("user32.dll")]
    private static partial nint CreatePopupMenu();
    [LibraryImport("user32.dll", EntryPoint = "AppendMenuW", StringMarshalling = StringMarshalling.Utf16)]
    [return: MarshalAs(UnmanagedType.Bool)]
    private static partial bool AppendMenu(nint menu, uint flags, nint id, string? text);
    [LibraryImport("user32.dll")]
    [return: MarshalAs(UnmanagedType.Bool)]
    private static partial bool DestroyMenu(nint menu);
    [LibraryImport("user32.dll")]
    private static partial int TrackPopupMenuEx(nint menu, uint flags, int x, int y, nint window, nint rect);
    [LibraryImport("user32.dll")]
    [return: MarshalAs(UnmanagedType.Bool)]
    private static partial bool GetCursorPos(out Point p);
    [LibraryImport("user32.dll")]
    [return: MarshalAs(UnmanagedType.Bool)]
    internal static partial bool SetForegroundWindow(nint window);
    [LibraryImport("user32.dll", EntryPoint = "PostMessageW")]
    [return: MarshalAs(UnmanagedType.Bool)]
    private static partial bool PostMessage(nint window, uint message, nint wParam, nint lParam);
}
