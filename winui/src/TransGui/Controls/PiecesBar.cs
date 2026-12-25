using System.Runtime.InteropServices.WindowsRuntime;
using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Controls;
using Microsoft.UI.Xaml.Media;
using Microsoft.UI.Xaml.Media.Imaging;
using Windows.UI;

namespace TransGui.Controls;

/// <summary>Shows which pieces are present, above a plain progress strip.</summary>
public sealed partial class PiecesBar : Grid
{
    private readonly Image _image = new() { Stretch = Stretch.Fill };
    private readonly FillBar _progress = new("AccentFillColorDefaultBrush");
    private byte[] _bits = [];
    private int _count;
    private double _done;

    public PiecesBar()
    {
        Height = 18;
        CornerRadius = new CornerRadius(3);
        RowDefinitions.Add(new RowDefinition { Height = new GridLength(4) });
        RowDefinitions.Add(new RowDefinition());
        SetRow(_image, 1);
        Children.Add(_progress);
        Children.Add(_image);
        Background = Ui.Brush("ControlFillColorSecondaryBrush");
        SizeChanged += (_, _) => Draw();
        ActualThemeChanged += (_, _) => Draw();
    }

    public void Set(byte[] bits, int count, double donePercent)
    {
        (_bits, _count, _done) = (bits, count, donePercent);
        Draw();
    }

    private void Draw()
    {
        _progress.Set(_done);
        var width = (int)ActualWidth;
        if (width <= 0) return;
        var accent = ((SolidColorBrush)Ui.Brush("AccentFillColorDefaultBrush")).Color;
        var pixels = new byte[width * 4];
        for (var x = 0; x < width; x++)
        {
            // Each pixel column blends the pieces it covers.
            double share = _done >= 100 ? 1 : 0;
            if (_done < 100 && _count > 0 && _bits.Length * 8 >= _count)
            {
                var from = (int)((long)x * _count / width);
                var to = Math.Max(from + 1, (int)((long)(x + 1) * _count / width));
                var have = 0;
                for (var i = from; i < to; i++) if ((_bits[i / 8] & 0x80 >> i % 8) != 0) have++;
                share = (double)have / (to - from);
            }
            Put(pixels, x, accent, share);
        }
        var bmp = new WriteableBitmap(width, 1);
        using (var s = bmp.PixelBuffer.AsStream()) s.Write(pixels);
        bmp.Invalidate();
        _image.Source = bmp;
    }

    private static void Put(byte[] pixels, int x, Color c, double alpha)
    {
        // Premultiplied BGRA.
        pixels[x * 4] = (byte)(c.B * alpha);
        pixels[x * 4 + 1] = (byte)(c.G * alpha);
        pixels[x * 4 + 2] = (byte)(c.R * alpha);
        pixels[x * 4 + 3] = (byte)(255 * alpha);
    }
}
