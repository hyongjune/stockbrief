# Windows PC(국내 IP)에서 아침 문자를 보내는 스크립트. send_sms.sh와 같은 동작.
# 솔라피는 2026-12-14 이후 발급 키의 해외 IP 문자 발송을 막기 때문에 국내 IP에서 보낸다.
# 설정: %USERPROFILE%\.stockbrief\config.xml (Export-Clixml, 시크릿은 Windows DPAPI로 이 계정에서만 풀림)
#   만들기: send_sms.ps1 -Setup    (값을 물어보고 저장, 화면에 시크릿을 남기지 않음)
# 사용:     send_sms.ps1           (예약 발송, 같은 날 두 번 보내지 않음)
#           send_sms.ps1 -Test     (시험 발송, [시험 발송] 표시)
param([switch]$Test, [switch]$Setup)
$ErrorActionPreference = 'Stop'
[Net.ServicePointManager]::SecurityProtocol = [Net.SecurityProtocolType]::Tls12
$dir = Join-Path $env:USERPROFILE '.stockbrief'
New-Item -ItemType Directory -Force -Path $dir | Out-Null
$cfgPath = Join-Path $dir 'config.xml'
$log = Join-Path $dir 'sms_log.txt'
function Write-Log($line) { $l = "$(Get-Date -Format 'yyyy-MM-dd HH:mm:ss') $line"; Add-Content -Path $log -Value $l -Encoding UTF8; Write-Output $l }

if ($Setup) {
  $cfg = @{
    Key       = Read-Host 'SOLAPI_API_KEY'
    Secret    = Read-Host 'SOLAPI_API_SECRET' -AsSecureString
    From      = (Read-Host 'SMS_FROM (발신번호)') -replace '\D', ''
    To        = (Read-Host 'SMS_TO (수신번호)') -replace '\D', ''
    LatestUrl = 'https://hyongjune.github.io/stockbrief/latest.json'
  }
  $cfg | Export-Clixml -Path $cfgPath
  Write-Output "saved $cfgPath"
  exit 0
}

$cfg = Import-Clixml -Path $cfgPath
$secret = [Runtime.InteropServices.Marshal]::PtrToStringAuto([Runtime.InteropServices.Marshal]::SecureStringToBSTR($cfg.Secret))
$kst = [TimeZoneInfo]::ConvertTimeBySystemTimeZoneId([DateTime]::UtcNow, 'Korea Standard Time')
$today = $kst.ToString('yyyy-MM-dd')
$sentFlag = Join-Path $dir "sent_$today"
if (-not $Test -and (Test-Path $sentFlag)) { Write-Output '오늘 이미 발송함'; exit 0 }

$wc = New-Object Net.WebClient
$wc.Encoding = [Text.Encoding]::UTF8
$latest = $wc.DownloadString("$($cfg.LatestUrl)?t=$([DateTimeOffset]::UtcNow.ToUnixTimeSeconds())") | ConvertFrom-Json
$text = $latest.message
if ($latest.date -ne $today) {
  $text = "[StockBrief] 오늘($today) 리포트 생성이 확인되지 않았습니다. 마지막 리포트($($latest.date)): $($latest.url)"
}
if ($Test) { $text = "[시험 발송] $text" }

$date = [DateTime]::UtcNow.ToString('yyyy-MM-ddTHH:mm:ssZ')
$salt = -join ((1..16) | ForEach-Object { '{0:x2}' -f (Get-Random -Maximum 256) })
$hmac = New-Object Security.Cryptography.HMACSHA256 (, [Text.Encoding]::UTF8.GetBytes($secret))
$sig = -join ($hmac.ComputeHash([Text.Encoding]::UTF8.GetBytes($date + $salt)) | ForEach-Object { $_.ToString('x2') })
$auth = "HMAC-SHA256 apiKey=$($cfg.Key), date=$date, salt=$salt, signature=$sig"
$body = @{ messages = @(@{ to = $cfg.To; from = $cfg.From; text = $text }) } | ConvertTo-Json -Depth 4 -Compress
$bytes = [Text.Encoding]::UTF8.GetBytes($body)
$masked = '***' + $cfg.To.Substring($cfg.To.Length - 4)
try {
  $resp = Invoke-WebRequest -UseBasicParsing -Method Post -Uri 'https://api.solapi.com/messages/v4/send-many/detail' `
    -Headers @{ Authorization = $auth } -ContentType 'application/json; charset=utf-8' -Body $bytes -TimeoutSec 30
  $out = [Text.Encoding]::UTF8.GetString($resp.RawContentStream.ToArray()) | ConvertFrom-Json
  if ($out.failedMessageList -and $out.failedMessageList.Count -gt 0) {
    $f = $out.failedMessageList[0]; Write-Log "failed $($f.statusCode) $($f.statusMessage)"; exit 1
  }
  if (-not $Test) { New-Item -ItemType File -Force -Path $sentFlag | Out-Null }
  Write-Log "sent $masked groupId $($out.groupInfo.groupId)"
} catch {
  $detail = $_.Exception.Message
  if ($_.Exception.Response) {
    $sr = New-Object IO.StreamReader($_.Exception.Response.GetResponseStream(), [Text.Encoding]::UTF8)
    $detail = "HTTP $([int]$_.Exception.Response.StatusCode) $($sr.ReadToEnd())"
  }
  Write-Log "failed $detail"
  exit 1
}
