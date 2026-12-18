# Minimal local HTTP server for the annotator (Windows PowerShell 5.1 compatible, ASCII only).
# Serves static files from the annotator folder and reads/writes annotation files.
param([switch]$NoBrowser)

$ErrorActionPreference = 'Stop'
$Root = [IO.Path]::GetFullPath((Join-Path $PSScriptRoot '..'))
$AnnotDir = Join-Path $Root 'annotations'
$Utf8Bom = New-Object System.Text.UTF8Encoding($true)
$Utf8NoBom = New-Object System.Text.UTF8Encoding($false)

$ContentTypes = @{
    '.html' = 'text/html; charset=utf-8'
    '.js'   = 'application/javascript; charset=utf-8'
    '.css'  = 'text/css; charset=utf-8'
    '.json' = 'application/json; charset=utf-8'
    '.jpg'  = 'image/jpeg'
    '.jpeg' = 'image/jpeg'
    '.png'  = 'image/png'
    '.csv'  = 'text/csv; charset=utf-8'
    '.txt'  = 'text/plain; charset=utf-8'
}

function Parse-Query([string]$query) {
    $result = @{}
    if (-not $query) { return $result }
    foreach ($pair in $query.TrimStart('?').Split('&')) {
        if (-not $pair) { continue }
        $kv = $pair.Split('=', 2)
        $k = [Uri]::UnescapeDataString($kv[0].Replace('+', ' '))
        $v = if ($kv.Length -gt 1) { [Uri]::UnescapeDataString($kv[1].Replace('+', ' ')) } else { '' }
        $result[$k] = $v
    }
    return $result
}

function Send-Bytes($res, [int]$status, [byte[]]$bytes, [string]$type, [bool]$noStore = $true) {
    $res.StatusCode = $status
    $res.ContentType = $type
    if ($noStore) { $res.Headers.Add('Cache-Control', 'no-store') }
    $res.ContentLength64 = $bytes.Length
    if ($bytes.Length -gt 0) { $res.OutputStream.Write($bytes, 0, $bytes.Length) }
}

function Send-Text($res, [int]$status, [string]$text, [string]$type = 'text/plain; charset=utf-8') {
    Send-Bytes $res $status ($Utf8NoBom.GetBytes($text)) $type
}

function Handle-Api($req, $res) {
    $q = Parse-Query $req.Url.Query
    $annotator = $q['annotator']
    $name = $q['name']
    if (-not $annotator -or $annotator -notmatch '^[\w\- ]{1,40}$' -or
        -not $name -or $name -notmatch '^[^\\/:*?"<>|]+\.(csv|json)$' -or $name.Contains('..')) {
        Send-Text $res 400 'bad annotator or name'; return
    }
    $dir = Join-Path $AnnotDir $annotator
    $path = Join-Path $dir $name
    if ($req.HttpMethod -eq 'GET') {
        if (-not (Test-Path -LiteralPath $path -PathType Leaf)) { Send-Text $res 404 'not found'; return }
        $text = [IO.File]::ReadAllText($path, [Text.Encoding]::UTF8)  # strips BOM if present
        Send-Text $res 200 $text
    }
    elseif ($req.HttpMethod -eq 'POST') {
        $reader = New-Object IO.StreamReader($req.InputStream, [Text.Encoding]::UTF8)
        $body = $reader.ReadToEnd()
        $reader.Close()
        if (-not (Test-Path -LiteralPath $dir)) { [void](New-Item -ItemType Directory -Path $dir -Force) }
        $enc = if ($name.ToLower().EndsWith('.csv')) { $Utf8Bom } else { $Utf8NoBom }
        [IO.File]::WriteAllText($path, $body, $enc)
        Send-Text $res 200 'ok'
    }
    else { Send-Text $res 405 'method not allowed' }
}

function Handle-Static($req, $res) {
    $rel = [Uri]::UnescapeDataString($req.Url.AbsolutePath)
    if ($rel -eq '/' -or $rel -eq '') {
        $res.StatusCode = 302
        $res.RedirectLocation = '/app/index.html'
        return
    }
    $full = [IO.Path]::GetFullPath((Join-Path $Root ($rel.TrimStart('/').Replace('/', '\'))))
    if (-not $full.StartsWith($Root.TrimEnd('\') + '\', [StringComparison]::OrdinalIgnoreCase)) {
        Send-Text $res 403 'forbidden'; return
    }
    if (-not (Test-Path -LiteralPath $full -PathType Leaf)) { Send-Text $res 404 'not found'; return }
    $ext = [IO.Path]::GetExtension($full).ToLower()
    $type = $ContentTypes[$ext]
    if (-not $type) { Send-Text $res 403 'forbidden file type'; return }
    $isImage = $type.StartsWith('image/')
    Send-Bytes $res 200 ([IO.File]::ReadAllBytes($full)) $type (-not $isImage)
}

# Start listener on the first free port
$listener = $null
$port = $null
foreach ($p in 8765..8785) {
    $l = New-Object System.Net.HttpListener
    $l.Prefixes.Add("http://localhost:$p/")
    try { $l.Start(); $listener = $l; $port = $p; break }
    catch { $l.Close() }
}
if (-not $listener) {
    Write-Host 'Could not start the server: ports 8765-8785 are all busy.' -ForegroundColor Red
    exit 1
}

$url = "http://localhost:$port/app/index.html"
Write-Host ''
Write-Host '  Annuaire de la presse - annotator (cleaned data)' -ForegroundColor Cyan
Write-Host "  Running at $url"
Write-Host '  Your browser should open automatically. If not, copy the address above.'
Write-Host '  Close this window to stop the annotator.' -ForegroundColor Yellow
Write-Host ''
if (-not $NoBrowser) { Start-Process $url }

while ($listener.IsListening) {
    $ctx = $listener.GetContext()
    $req = $ctx.Request
    $res = $ctx.Response
    try {
        if ($req.Url.AbsolutePath -eq '/api/file') { Handle-Api $req $res }
        elseif ($req.HttpMethod -eq 'GET') { Handle-Static $req $res }
        else { Send-Text $res 405 'method not allowed' }
    }
    catch {
        Write-Host "Error on $($req.HttpMethod) $($req.Url): $($_.Exception.Message)" -ForegroundColor Red
        try { Send-Text $res 500 ('server error: ' + $_.Exception.Message) } catch {}
    }
    finally {
        try { $res.Close() } catch {}
    }
}
