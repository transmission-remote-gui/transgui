using Microsoft.UI.Dispatching;
using Microsoft.UI.Xaml;
using TransGui.Services;

namespace TransGui;

public static class Program
{
    [STAThread]
    private static int Main(string[] args)
    {
        WinRT.ComWrappersSupport.InitializeComWrappers();
        var files = AppEnvironment.Initialize(args);
        using var instance = new SingleInstance(AppEnvironment.HomeDir);
        if (!instance.IsFirst) return instance.Forward(files) ? 0 : 1;

        Application.Start(p =>
        {
            var queue = DispatcherQueue.GetForCurrentThread();
            SynchronizationContext.SetSynchronizationContext(new DispatcherQueueSynchronizationContext(queue));
            instance.Listen(a => queue.TryEnqueue(() => App.Window?.HandleForwardedArguments(a)));
            _ = new App(files);
        });
        return 0;
    }
}
