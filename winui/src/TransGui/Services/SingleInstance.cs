using System.IO.Pipes;
using System.Runtime.InteropServices;
using System.Security.Cryptography;
using System.Text;
using System.Text.Json;

namespace TransGui.Services;

/// <summary>One instance per home directory; later ones pass their files and links to the first.</summary>
internal sealed partial class SingleInstance : IDisposable
{
    private readonly string _name;
    private readonly Mutex _mutex;
    private readonly CancellationTokenSource _cts = new();

    public bool IsFirst { get; }

    public SingleInstance(string homeDir)
    {
        var key = Encoding.UTF8.GetBytes(homeDir.TrimEnd('\\').ToUpperInvariant());
        _name = "TransGuiWinUI-" + Convert.ToHexString(SHA256.HashData(key))[..16];
        _mutex = new Mutex(false, @"Local\" + _name, out var created);
        IsFirst = created;
    }

    [LibraryImport("user32.dll")]
    [return: MarshalAs(UnmanagedType.Bool)]
    private static partial bool AllowSetForegroundWindow(int processId);

    public bool Forward(string[] args)
    {
        try
        {
            using var pipe = new NamedPipeClientStream(".", _name, PipeDirection.Out, PipeOptions.CurrentUserOnly);
            pipe.Connect(5000);
            AllowSetForegroundWindow(-1);
            pipe.Write(JsonSerializer.SerializeToUtf8Bytes(args));
            return true;
        }
        catch (Exception e) when (e is IOException or TimeoutException or UnauthorizedAccessException) { return false; }
    }

    public void Listen(Action<string[]> received) => _ = Task.Run(async () =>
    {
        while (!_cts.IsCancellationRequested)
        {
            try
            {
                await using var pipe = new NamedPipeServerStream(_name, PipeDirection.In, 1,
                    PipeTransmissionMode.Byte, PipeOptions.Asynchronous | PipeOptions.CurrentUserOnly);
                await pipe.WaitForConnectionAsync(_cts.Token);
                if (await JsonSerializer.DeserializeAsync<string[]>(pipe, cancellationToken: _cts.Token) is { } args) received(args);
            }
            catch (OperationCanceledException) { return; }
            catch (Exception e) when (e is IOException or JsonException) { await Task.Delay(200); }
        }
    });

    public void Dispose()
    {
        _cts.Cancel();
        _mutex.Dispose();
    }
}
