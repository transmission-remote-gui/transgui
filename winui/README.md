# Transmission Remote GUI for Windows 11 (WinUI 3)

A native Windows port of Transmission Remote GUI, written in C# with .NET 11 and WinUI 3.
It lives beside the Lazarus sources and shares their `lang/` files and `flags.zip`.

## Requirements

- Windows 11 (build 22000) or later, x64 or ARM64
- .NET SDK 11; Visual Studio 2026 with the WinUI workload is optional

## Build and run

Run these from the `winui` folder:

```powershell
dotnet run --project src/TransGui
dotnet test tests/TransGui.Core.Tests
dotnet publish src/TransGui -c Release -r win-x64 --self-contained -o artifacts/win-x64
```

The published folder needs no installation and no .NET runtime. For ARM64 use `-r win-arm64 -p:Platform=ARM64`.
In Visual Studio open `TransGui.slnx` and choose the x64 or ARM64 platform.

## Layout

| Folder | Content |
| --- | --- |
| `src/TransGui.Core` | RPC client, polling session, torrent model, settings, localization. No UI. |
| `src/TransGui` | WinUI 3 application |
| `tests/TransGui.Core.Tests` | Unit tests, including RPC tests against the mock daemon |
| `tools/MockDaemon` | In-memory Transmission daemon: `dotnet run --project tools/MockDaemon -- [port] [torrents] [user:password]` |
| `tools/MakeIcon.ps1` | Draws `src/TransGui/Assets/transgui.ico` |

## Settings

The first match decides where `transgui.ini` is stored:

1. `--home=<dir>`
2. `TransGui.ini` next to the executable (portable mode)
3. `%LOCALAPPDATA%\TransGuiWinUI`. On first start the settings of the original application are copied here.

`--hidden` starts the application in the notification area. The original keys for `[Shortcuts]`, `[UserMenu]` and
`GlobalHotkey` are supported.

## Differences from the original

- **Certificates are verified** for HTTPS connections. For a self-signed daemon certificate, tick
  *Accept an invalid or self-signed certificate* in the connection settings.
- Client certificates are read from a PFX file instead of separate PEM certificate and key files.
- **Passwords are encrypted** for the current Windows user when a connection is saved. An exported settings file
  therefore does not carry usable passwords to another computer or user.
- Renaming (F2) uses a dialog instead of editing inside the list.
- The update check is off by default and reads `winui/VERSION.txt` from this fork.
- Strings that are new in this port are shown in English in every language.
- After switching Windows between light and dark mode, restart the application to refresh all colors.

## License

GNU GPL v2 or later, like the original application.
