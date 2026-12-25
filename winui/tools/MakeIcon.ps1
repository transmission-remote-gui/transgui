# Draws the application icon and writes src/TransGui/Assets/transgui.ico.
# Usage: pwsh tools/MakeIcon.ps1 [-Preview preview.png]
param([string]$Preview)
Add-Type -AssemblyName System.Drawing

function New-Arrow([float]$cx, [float]$tip, [float]$tail, [float]$head, [float]$stem) {
    # The arrow points from tail to tip; both are y coordinates.
    $dir = [Math]::Sign($tip - $tail)
    $neck = $tip - $dir * $head
    $points = @(
        [Drawing.PointF]::new($cx, $tip), [Drawing.PointF]::new($cx + $head, $neck),
        [Drawing.PointF]::new($cx + $stem, $neck), [Drawing.PointF]::new($cx + $stem, $tail),
        [Drawing.PointF]::new($cx - $stem, $tail), [Drawing.PointF]::new($cx - $stem, $neck),
        [Drawing.PointF]::new($cx - $head, $neck))
    $path = [Drawing.Drawing2D.GraphicsPath]::new()
    $path.AddPolygon([Drawing.PointF[]]$points)
    return $path
}

function New-Frame([int]$size) {
    $bitmap = [Drawing.Bitmap]::new($size, $size, [Drawing.Imaging.PixelFormat]::Format32bppArgb)
    $g = [Drawing.Graphics]::FromImage($bitmap)
    $g.SmoothingMode = 'AntiAlias'
    $g.PixelOffsetMode = 'HighQuality'
    # All coordinates below are on a 256 unit canvas.
    $g.ScaleTransform($size / 256, $size / 256)

    $margin = if ($size -le 24) { 0 } else { 8 }
    $side = 256 - 2 * $margin
    $d = 112
    $tile = [Drawing.Drawing2D.GraphicsPath]::new()
    $tile.AddArc($margin, $margin, $d, $d, 180, 90)
    $tile.AddArc($margin + $side - $d, $margin, $d, $d, 270, 90)
    $tile.AddArc($margin + $side - $d, $margin + $side - $d, $d, $d, 0, 90)
    $tile.AddArc($margin, $margin + $side - $d, $d, $d, 90, 90)
    $tile.CloseFigure()
    $fill = [Drawing.Drawing2D.LinearGradientBrush]::new([Drawing.PointF]::new(0, 0), [Drawing.PointF]::new(256, 256),
        [Drawing.Color]::FromArgb(38, 132, 255), [Drawing.Color]::FromArgb(74, 40, 190))
    $g.FillPath($fill, $tile)

    $down = New-Arrow 80 212 60 44 19
    $up = New-Arrow 176 44 196 44 19
    foreach ($arrow in @(@($down, [Drawing.Color]::White), @($up, [Drawing.Color]::FromArgb(110, 240, 200)))) {
        $brush = [Drawing.SolidBrush]::new($arrow[1])
        $g.FillPath($brush, $arrow[0])
        # A round-joined outline softens the corners.
        $pen = [Drawing.Pen]::new($arrow[1], 10)
        $pen.LineJoin = 'Round'
        $g.DrawPath($pen, $arrow[0])
    }
    $g.Dispose()
    return $bitmap
}

$sizes = 16, 20, 24, 32, 40, 48, 64, 128, 256
$images = foreach ($s in $sizes) {
    $stream = [IO.MemoryStream]::new()
    (New-Frame $s).Save($stream, [Drawing.Imaging.ImageFormat]::Png)
    , $stream.ToArray()
}
$out = [IO.MemoryStream]::new()
$w = [IO.BinaryWriter]::new($out)
$w.Write([uint16]0); $w.Write([uint16]1); $w.Write([uint16]$sizes.Count)
$offset = 6 + 16 * $sizes.Count
for ($i = 0; $i -lt $sizes.Count; $i++) {
    $w.Write([byte]($sizes[$i] % 256)); $w.Write([byte]($sizes[$i] % 256)); $w.Write([uint16]0)
    $w.Write([uint16]1); $w.Write([uint16]32); $w.Write([uint32]$images[$i].Length); $w.Write([uint32]$offset)
    $offset += $images[$i].Length
}
foreach ($image in $images) { $w.Write([byte[]]$image) }
[IO.File]::WriteAllBytes("$PSScriptRoot/../src/TransGui/Assets/transgui.ico", $out.ToArray())

if ($Preview) {
    $sheet = [Drawing.Bitmap]::new(720, 600)
    $g = [Drawing.Graphics]::FromImage($sheet)
    $g.Clear([Drawing.Color]::White)
    $g.FillRectangle([Drawing.Brushes]::Black, 0, 300, 720, 300)
    foreach ($y in 20, 320) {
        $x = 10
        foreach ($s in 256, 128, 64, 48, 32, 24, 16) { $g.DrawImage((New-Frame $s), $x, $y, $s, $s); $x += $s + 14 }
    }
    $sheet.Save($Preview)
}
