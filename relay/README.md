# 고정 IP 서버에서 아침 문자 보내기

솔라피는 문자 발송 권한이 있는 API 키에 고정 IP를 등록해야 합니다. 그런데 GitHub Actions 서버는 실행할 때마다 IP가 바뀝니다.
그래서 리포트 생성은 GitHub Actions가 맡고(07:30 KST 시작), 문자 발송만 고정 IP가 있는 작은 서버가 08:00에 맡습니다.
이 서버는 `latest.json`에서 오늘 문구와 링크를 읽어 보냅니다.

```
GitHub Actions ── docs/latest.json ──> GitHub Pages
                                          │ 08:00 읽기
                    고정 IP 서버(send_sms.sh) ──> 솔라피 ──> 휴대폰 문자
```

이 방식에서는 GitHub Secrets에 솔라피 키를 넣지 않습니다. GitHub 쪽은 문구만 저장하고, 키는 서버에만 둡니다.

## 1. 서버 만들기 (Oracle Cloud Always Free 예시)
1. Oracle Cloud에 가입하고 Compute → Instances → Create instance로 들어갑니다. 이미지는 Ubuntu, 크기는 Always Free 표시가 있는 것을 고릅니다.
2. SSH 키를 내려받아 두고 생성합니다.
3. Networking → Reserved public IPs에서 고정 IP를 만들어 인스턴스에 붙입니다. 이 IP를 솔라피 API 키의 '허용 대상 → IP 직접 입력'에 등록합니다.

## 2. 서버 설정 (SSH 접속 후)
```bash
sudo timedatectl set-timezone Asia/Seoul
sudo apt-get update && sudo apt-get install -y curl jq openssl
curl -fsSLo ~/send_sms.sh https://raw.githubusercontent.com/hyongjune/stockbrief/main/relay/send_sms.sh
chmod +x ~/send_sms.sh
sudo nano /etc/stockbrief.env    # 아래 5줄 입력
sudo chown $USER /etc/stockbrief.env && chmod 600 /etc/stockbrief.env
```
`/etc/stockbrief.env` 내용 (값은 이 파일에만 적습니다):
```
SOLAPI_API_KEY=발급받은 키
SOLAPI_API_SECRET=발급받은 시크릿
SMS_FROM=등록한 발신번호
SMS_TO=받을 번호
LATEST_URL=https://hyongjune.github.io/stockbrief/latest.json
```

## 3. 시험 발송과 예약
```bash
~/send_sms.sh --test       # [시험 발송] 문자 1회
crontab -e                 # 아래 줄 추가: 평일 08:00 KST
0 8 * * 1-5 $HOME/send_sms.sh >> $HOME/.stockbrief/cron.log 2>&1
```
- 시각을 바꾸려면 crontab의 `0 8`을 바꾸고, `config/brief.dcf`의 `send_time`도 같이 바꾼 뒤 `Rscript tools/set_schedule.R`로 리포트 생성 시각을 맞춥니다.
- 오늘 리포트가 아직 없으면(수집 실패·지연) 그 사실과 마지막 리포트 링크를 보냅니다.
- 같은 날 두 번 보내지 않습니다. 발송 기록은 `~/.stockbrief/sms_log.txt`에 남고, 번호는 뒤 4자리만 적습니다.
