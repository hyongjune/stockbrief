#!/usr/bin/env bash
# 고정 IP 서버(예: Oracle Cloud 무료 VM)에서 아침 문자를 보내는 중계 스크립트.
# GitHub Actions가 만든 docs/latest.json(오늘 문구와 리포트 링크)을 읽어 솔라피로 1회 발송한다.
# 키·번호는 이 서버의 /etc/stockbrief.env(권한 600)에만 둔다. 저장소에는 넣지 않는다.
#   SOLAPI_API_KEY=...  SOLAPI_API_SECRET=...  SMS_FROM=010...  SMS_TO=010...
#   LATEST_URL=https://<계정>.github.io/stockbrief/latest.json
# 사용: send_sms.sh          (예약 발송, 같은 날 두 번 보내지 않음)
#       send_sms.sh --test   (시험 발송, [시험 발송] 표시)
set -euo pipefail
ENV_FILE=${ENV_FILE:-/etc/stockbrief.env}
STATE_DIR=${STATE_DIR:-$HOME/.stockbrief}
set -a; . "$ENV_FILE"; set +a
for v in SOLAPI_API_KEY SOLAPI_API_SECRET SMS_FROM SMS_TO LATEST_URL; do
  [ -n "${!v:-}" ] || { echo "설정 없음: $v" >&2; exit 1; }
done
mkdir -p "$STATE_DIR"
today=$(TZ=Asia/Seoul date +%F)
test=0; [ "${1:-}" = "--test" ] && test=1
if [ $test = 0 ] && [ -f "$STATE_DIR/sent_$today" ]; then echo "오늘 이미 발송함"; exit 0; fi

json=$(curl -fsS --retry 3 --max-time 30 "$LATEST_URL?t=$(date +%s)")
text=$(jq -r '.message' <<<"$json")
day=$(jq -r '.date' <<<"$json")
if [ "$day" != "$today" ]; then
  # 오늘 리포트가 아직 없으면(수집 실패·지연) 마지막 리포트 링크와 함께 사실대로 알린다.
  text="[StockBrief] 오늘($today) 리포트 생성이 확인되지 않았습니다. 마지막 리포트($day): $(jq -r '.url' <<<"$json")"
fi
[ $test = 1 ] && text="[시험 발송] $text"

date_iso=$(date -u +%Y-%m-%dT%H:%M:%SZ)
salt=$(openssl rand -hex 16)
sig=$(printf '%s' "$date_iso$salt" | openssl dgst -sha256 -hmac "$SOLAPI_API_SECRET" -r | cut -d' ' -f1)
from=${SMS_FROM//[^0-9]/}; to=${SMS_TO//[^0-9]/}
body=$(jq -n --arg to "$to" --arg from "$from" --arg text "$text" '{messages:[{to:$to,from:$from,text:$text}]}')
resp=$(curl -sS --max-time 30 -w '\n%{http_code}' -X POST https://api.solapi.com/messages/v4/send-many/detail \
  -H "Authorization: HMAC-SHA256 apiKey=$SOLAPI_API_KEY, date=$date_iso, salt=$salt, signature=$sig" \
  -H 'Content-Type: application/json' -d "$body") || resp=$'connection failed\n000'
code=$(tail -n1 <<<"$resp"); out=$(sed '$d' <<<"$resp")
failed=$(jq -r '(.failedMessageList // []) | length' <<<"$out" 2>/dev/null || echo 1)
log="$STATE_DIR/sms_log.txt"
if [ "$code" -lt 300 ] && [ "$failed" = 0 ]; then
  [ $test = 0 ] && touch "$STATE_DIR/sent_$today"
  echo "$(date '+%F %T') sent ***${to: -4} $(jq -r '.groupInfo.groupId // .groupInfo._id // ""' <<<"$out")" | tee -a "$log"
else
  echo "$(date '+%F %T') failed HTTP $code $(jq -c '.failedMessageList[0] // {errorCode,errorMessage}' <<<"$out" 2>/dev/null || echo "$out" | head -c 200)" | tee -a "$log" >&2
  exit 1
fi
