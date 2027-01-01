# Generates the 24x24 component palette bitmaps for the Intelligence components.
# The bottom-left pixel colour (fuchsia) is treated as transparent by the IDE.
# Rebuild the .dcr afterwards with:
#   brcc32 icons.rc  &&  move /Y icons.res ..\IntelligenceComponents.dcr
#   brcc32 voicechat.rc  &&  move /Y voicechat.res ..\IntelligenceVoiceChat.dcr

Add-Type -AssemblyName System.Drawing

$outDir = $PSScriptRoot
$transparent = [System.Drawing.Color]::FromArgb(255, 0, 255)
$ink        = [System.Drawing.Color]::FromArgb(38, 70, 83)     # dark slate
$accent     = [System.Drawing.Color]::FromArgb(42, 157, 143)   # teal
$accent2    = [System.Drawing.Color]::FromArgb(233, 196, 106)  # amber

function New-Canvas {
    $bmp = New-Object System.Drawing.Bitmap 24, 24, ([System.Drawing.Imaging.PixelFormat]::Format24bppRgb)
    $g = [System.Drawing.Graphics]::FromImage($bmp)
    $g.SmoothingMode = [System.Drawing.Drawing2D.SmoothingMode]::None
    $g.Clear($transparent)
    return @($bmp, $g)
}

function Save-Bmp([System.Drawing.Bitmap]$bmp, [string]$name) {
    $path = Join-Path $outDir $name
    $bmp.Save($path, [System.Drawing.Imaging.ImageFormat]::Bmp)
    Write-Host "wrote $path"
}

# --- TIntelligenceConnection: power plug ---
$bmp, $g = New-Canvas
$inkBrush = New-Object System.Drawing.SolidBrush $ink
$accentBrush = New-Object System.Drawing.SolidBrush $accent
$inkPen = New-Object System.Drawing.Pen $ink, 2
# prongs
$g.FillRectangle($inkBrush, 7, 1, 3, 6)
$g.FillRectangle($inkBrush, 14, 1, 3, 6)
# plug body
$g.FillRectangle($accentBrush, 4, 7, 16, 8)
$g.FillRectangle($accentBrush, 6, 15, 12, 3)
# cable
$g.DrawLine($inkPen, 12, 18, 12, 21)
$g.DrawLine($inkPen, 12, 21, 18, 21)
$g.Dispose(); Save-Bmp $bmp 'connection.bmp'; $bmp.Dispose()

# --- TIntelligenceChat: speech bubble with dots ---
$bmp, $g = New-Canvas
$accentBrush = New-Object System.Drawing.SolidBrush $accent
$inkBrush = New-Object System.Drawing.SolidBrush $ink
# bubble body (rounded-ish via overlapping rects)
$g.FillRectangle($accentBrush, 2, 4, 20, 12)
$g.FillRectangle($accentBrush, 4, 2, 16, 16)
# tail
$tail = [System.Drawing.Point[]]@(
    (New-Object System.Drawing.Point 6, 17),
    (New-Object System.Drawing.Point 12, 17),
    (New-Object System.Drawing.Point 6, 22))
$g.FillPolygon($accentBrush, $tail)
# dots
$g.FillRectangle($inkBrush, 6, 8, 3, 3)
$g.FillRectangle($inkBrush, 11, 8, 3, 3)
$g.FillRectangle($inkBrush, 16, 8, 3, 3)
$g.Dispose(); Save-Bmp $bmp 'chat.bmp'; $bmp.Dispose()

# --- TIntelligenceEmbeddings: vector dot grid ---
$bmp, $g = New-Canvas
$accentBrush = New-Object System.Drawing.SolidBrush $accent
$ambBrush = New-Object System.Drawing.SolidBrush $accent2
$inkBrush = New-Object System.Drawing.SolidBrush $ink
foreach ($row in 0..2) {
    foreach ($col in 0..2) {
        $x = 3 + $col * 7
        $y = 3 + $row * 7
        # vary the dots so it reads as a vector space, not a plain grid
        if (($row + $col) % 3 -eq 0) { $b = $inkBrush; $s = 4 }
        elseif (($row + $col) % 3 -eq 1) { $b = $accentBrush; $s = 5 }
        else { $b = $ambBrush; $s = 3 }
        $g.FillEllipse($b, $x, $y, $s, $s)
    }
}
$g.Dispose(); Save-Bmp $bmp 'embeddings.bmp'; $bmp.Dispose()

# --- TIntelligenceImageGen: framed picture (mountains + sun) ---
$bmp, $g = New-Canvas
$accentBrush = New-Object System.Drawing.SolidBrush $accent
$ambBrush = New-Object System.Drawing.SolidBrush $accent2
$inkBrush = New-Object System.Drawing.SolidBrush $ink
$inkPen = New-Object System.Drawing.Pen $ink, 2
# frame
$g.DrawRectangle($inkPen, 2, 3, 20, 18)
# sun
$g.FillEllipse($ambBrush, 14, 6, 5, 5)
# mountains
$m1 = [System.Drawing.Point[]]@(
    (New-Object System.Drawing.Point 3, 20),
    (New-Object System.Drawing.Point 9, 11),
    (New-Object System.Drawing.Point 15, 20))
$g.FillPolygon($accentBrush, $m1)
$m2 = [System.Drawing.Point[]]@(
    (New-Object System.Drawing.Point 11, 20),
    (New-Object System.Drawing.Point 16, 14),
    (New-Object System.Drawing.Point 21, 20))
$g.FillPolygon($inkBrush, $m2)
$g.Dispose(); Save-Bmp $bmp 'images.bmp'; $bmp.Dispose()

# --- TIntelligenceTextToSpeech: speaker with sound waves ---
$bmp, $g = New-Canvas
$accentBrush = New-Object System.Drawing.SolidBrush $accent
$inkPen = New-Object System.Drawing.Pen $ink, 2
# speaker cone
$cone = [System.Drawing.Point[]]@(
    (New-Object System.Drawing.Point 3, 9),
    (New-Object System.Drawing.Point 8, 9),
    (New-Object System.Drawing.Point 13, 4),
    (New-Object System.Drawing.Point 13, 20),
    (New-Object System.Drawing.Point 8, 15),
    (New-Object System.Drawing.Point 3, 15))
$g.FillPolygon($accentBrush, $cone)
# sound waves
$g.DrawArc($inkPen, 12, 6, 8, 12, -60, 120)
$g.DrawArc($inkPen, 9, 3, 14, 18, -60, 120)
$g.Dispose(); Save-Bmp $bmp 'texttospeech.bmp'; $bmp.Dispose()

# --- TIntelligenceSpeechToText: microphone ---
$bmp, $g = New-Canvas
$accentBrush = New-Object System.Drawing.SolidBrush $accent
$inkBrush = New-Object System.Drawing.SolidBrush $ink
$inkPen = New-Object System.Drawing.Pen $ink, 2
# capsule
$g.FillRectangle($accentBrush, 9, 2, 6, 11)
$g.FillEllipse($accentBrush, 9, 1, 6, 6)
$g.FillEllipse($accentBrush, 9, 9, 6, 6)
# cradle + stand
$g.DrawArc($inkPen, 5, 6, 14, 12, 20, 140)
$g.FillRectangle($inkBrush, 11, 17, 2, 4)
$g.FillRectangle($inkBrush, 8, 21, 8, 2)
$g.Dispose(); Save-Bmp $bmp 'speechtotext.bmp'; $bmp.Dispose()

# --- TIntelligenceMCPServer: server with a spanner's worth of tools plugged in ---
$bmp, $g = New-Canvas
$accentBrush = New-Object System.Drawing.SolidBrush $accent
$ambBrush = New-Object System.Drawing.SolidBrush $accent2
$inkBrush = New-Object System.Drawing.SolidBrush $ink
# two units of the server, each with a light
$g.FillRectangle($accentBrush, 2, 2, 20, 6)
$g.FillRectangle($accentBrush, 2, 10, 20, 6)
$g.FillRectangle($ambBrush, 17, 4, 2, 2)
$g.FillRectangle($ambBrush, 17, 12, 2, 2)
# the line to three tools
$g.FillRectangle($inkBrush, 11, 16, 2, 3)
$g.FillRectangle($inkBrush, 4, 18, 16, 2)
foreach ($x in 3, 10, 17) { $g.FillRectangle($inkBrush, $x, 19, 4, 4) }
$g.Dispose(); Save-Bmp $bmp 'mcpserver.bmp'; $bmp.Dispose()

# --- TIntelligenceVoiceChat: speech bubble with a sound wave ---
# In a package of its own: voicechat.rc, IntelligenceVoiceChat.dcr
$bmp, $g = New-Canvas
$accentBrush = New-Object System.Drawing.SolidBrush $accent
$inkBrush = New-Object System.Drawing.SolidBrush $ink
$g.FillRectangle($accentBrush, 2, 4, 20, 12)
$g.FillRectangle($accentBrush, 4, 2, 16, 16)
$tail = [System.Drawing.Point[]]@(
    (New-Object System.Drawing.Point 6, 17),
    (New-Object System.Drawing.Point 12, 17),
    (New-Object System.Drawing.Point 6, 22))
$g.FillPolygon($accentBrush, $tail)
# the wave, as (left, height)
foreach ($bar in @(@(5, 4), @(8, 8), @(11, 12), @(14, 6), @(17, 3))) {
    $g.FillRectangle($inkBrush, $bar[0], [int](10 - $bar[1] / 2), 2, $bar[1])
}
$g.Dispose(); Save-Bmp $bmp 'voicechat.bmp'; $bmp.Dispose()

# --- TIntelligenceLiveSpeechToText: microphone with lines of text ---
# Also in voicechat.rc
$bmp, $g = New-Canvas
$accentBrush = New-Object System.Drawing.SolidBrush $accent
$inkBrush = New-Object System.Drawing.SolidBrush $ink
$inkPen = New-Object System.Drawing.Pen $ink, 2
# microphone
$g.FillRectangle($accentBrush, 5, 4, 5, 9)
$g.FillEllipse($accentBrush, 5, 2, 5, 5)
$g.FillEllipse($accentBrush, 5, 10, 5, 5)
$g.DrawArc($inkPen, 2, 6, 11, 12, 20, 140)
$g.FillRectangle($inkBrush, 7, 17, 2, 4)
$g.FillRectangle($inkBrush, 4, 21, 8, 2)
# what was said
foreach ($line in @(@(5, 7), @(10, 5), @(15, 7), @(20, 4))) {
    $g.FillRectangle($inkBrush, 15, $line[0], $line[1], 2)
}
$g.Dispose(); Save-Bmp $bmp 'livespeechtotext.bmp'; $bmp.Dispose()

Write-Host 'done'
