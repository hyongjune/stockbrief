# StockBrief · 관심 종목 아침 브리핑 (R)

관심 종목 하나를 고르면 R이 **수집 → 전처리 → 지표 계산 → 해설 → HTML 리포트**를 한 번에 만듭니다.
매일 아침에는 GitHub Actions가 같은 과정을 실행해 휴대폰에서 여는 리포트(GitHub Pages)와 알림 문구를 준비합니다.
매수·매도 판단은 제공하지 않습니다.

- 최신 리포트(휴대폰): https://hyongjune.github.io/stockbrief/
- 날짜별 리포트: `https://hyongjune.github.io/stockbrief/reports/<날짜>_<종목코드>.html`

## 교수님 재현 방법 (API 키·인터넷 불필요)
1. `output/StockBrief_005930.html`을 브라우저로 엽니다.
2. 다시 만들려면 RStudio에서 `StockBrief.Rproj`를 열고 `source("run.R", encoding = "UTF-8")` → 메뉴에서 종목 선택(0 = 설정값 삼성전자).
   터미널은 `Rscript run.R 005930 snapshot`. 필요한 패키지는 jsonlite, xml2 (setup.R이 확인).
3. 검증: `Rscript checks/verify.R` — 지표 재계산, 재무제표 항등식, 해설 인용 번호, 재현성(두 번 실행 결과 동일), 알림 문구를 확인합니다.

## 파일 구조
| 경로 | 역할 |
|---|---|
| `run.R` | 한 종목 실행 진입점 (`Rscript run.R <종목코드> <snapshot\|live>`) |
| `daily.R` | 아침 예약 실행: 온라인 수집 → `docs/` 리포트 → 알림 문구(`docs/sms.txt`, `logs/outbox/`) → 텔레그램 알림 |
| `config/brief.dcf` | 종목, 준비 시각(기본 08:00 KST), 주말 실행 여부, 리포트 주소 |
| `R/input.R` | 시세(Yahoo)·연간 재무(NAVER)·뉴스 RSS 읽기와 정제, 저장 원자료 기록 |
| `R/analysis.R` | 수익률·RSI·EMA·변동성·MDD·상대강도·백테스트 |
| `R/financials.R` | 연결 재무제표 로드·항등식 검증·파생 지표 |
| `R/evidence.R`, `R/body.R` | 기사·리포트·커뮤니티 목록과 원문(기사 본문, 리포트 PDF, 게시글) 수집 |
| `R/digest.R` | 키 없는 해설: 원문 핵심 문장 추출, 이슈 묶기, 게시글 논점·긍부정 집계 |
| `R/explorer_engine.R` | 화면 데이터 조립, HTML 생성 |
| `R/ai_analysis.R` | Gemini 심층 분석: 근거 묶음 구성, 요청, 응답 검사, 저장·재현 |
| `R/sms.R` | 아침 알림 문구 구성, 텔레그램 발송, 중복 방지, 로그 |
| `web/` | 리포트 화면(HTML/CSS/JS) |
| `data/snapshot/<코드>/` | 저장 모드용 원자료(시세·뉴스 RSS·재무 원응답, 자료 목록과 핵심 문장) |
| `data/financials/` | 삼성전자 연결 손익·재무상태·현금흐름 |
| `.github/workflows/daily-brief.yml` | 매일 07:30 KST 시작 예약 실행(UTC cron) |

## GitHub 없이 내 PC에서 매일 아침 받기 (Windows)
1. RStudio에서 `StockBrief.Rproj`를 열고 `source("tools/windows_setup.R", encoding = "UTF-8")`.
2. 묻는 대로 Gemini 키, 텔레그램 봇 토큰, chat id를 넣습니다(이 폴더의 `.Renviron`에만 저장, 제출 ZIP에 넣지 말 것).
3. 작업 스케줄러에 평일 07:30 'StockBrief' 작업이 등록됩니다. 실행 순서: 온라인 수집 → Gemini 분석 → HTML → 08:00에 텔레그램으로 요약 문구와 리포트 HTML 파일 발송. 로그는 `logs/pc_daily.log`.
4. PC가 그 시각에 켜져 있거나 절전 상태여야 합니다. GitHub 예약 실행도 켜져 있으면 알림이 두 번(링크용, 파일용) 옵니다.

## 아침 브리핑 예약
- 시각 변경: `config/brief.dcf`의 `send_time`을 바꾸고 `Rscript tools/set_schedule.R` 실행 → 변경된 workflow를 커밋.
- 수동 실행: GitHub 저장소 → Actions → daily-brief → Run workflow.
- 휴대폰 링크: 무료 GitHub 계정은 **공개 저장소**에서만 Pages가 열립니다. Settings → Pages → Source를 GitHub Actions로 둡니다.
- 아침 알림: 텔레그램 봇. 처음 요구사항은 문자(SMS)였지만, 국내 문자 서비스는 2026-12-14 이후 발급 키에 고정 국내 IP를 요구해 GitHub Actions에서 보낼 수 없어서 바꿨습니다(솔라피 시험 발송에서 `OverseasAccessBlocked` 확인). 문자는 Plan B로 남겨 두었습니다. 해외 IP 예외 승인 후 `relay/README.md` 순서로 다시 켭니다.
- 설정: 텔레그램 @BotFather에서 `/newbot`으로 봇을 만들고 토큰을 받습니다. 그 봇에게 아무 메시지나 보낸 뒤 `https://api.telegram.org/bot<토큰>/getUpdates`에서 `"chat":{"id":...}` 값을 확인합니다. 저장소 Settings → Secrets and variables → Actions에 `TELEGRAM_BOT_TOKEN`, `TELEGRAM_CHAT_ID`로 넣습니다.
- 둘 중 하나라도 없으면(교수님 재현 환경 포함) 보내지 않고 문구만 `docs/sms.txt`, `logs/outbox/`에 남깁니다.
- 예약 실행은 `send_time` 30분 전에 시작해 리포트를 만든 뒤 `send_time`(기본 08:00 KST)까지 기다렸다 보냅니다. 같은 날 두 번 보내지 않습니다. GitHub 예약 실행은 몇 분에서 수십 분 늦게 시작될 수 있습니다.
- 시험 발송: Actions → daily-brief → Run workflow에서 '시험 알림 1회 발송'을 체크하고 실행합니다. 문구 앞에 `[시험 발송]`이 붙습니다.
- 발송 실패는 마지막 단계 '알림 발송 결과 확인'이 실패로 표시되고 `logs/sms_log.csv`에 사유가 남습니다. chat id는 뒤 4자리만 기록합니다.
- Gemini 키를 Settings → Secrets and variables → Actions → Secrets에 `GEMINI_API_KEY`로 넣으면 아침 실행에서 Gemini 심층 분석을 만듭니다. 키는 코드에 넣지 않습니다. 모델을 바꾸려면 같은 화면 Variables에 `GEMINI_MODEL`(기본 gemini-3.8-flash → 3.6-flash → 3.1-flash-lite 순서로 시도).

## AI 종합 분석 (R + Gemini)
역할 분담: **R** = 수집·정제·통계 계산·검증·저장·자동화, **Gemini** = 원문 독해·비교·해석·종합 의견, **사용자** = 최종 투자 판단.

1. `R/ai_analysis.R`의 `ai_evidence()`가 근거 묶음을 만듭니다. 모든 근거에 번호를 붙입니다.
   `P1` 시세·기술 지표, `S1` 분기 재무제표(R 항등식 검증 통과분), `S2` 연간 PER·PBR, `B1` 백테스트, `M1…` 거시 지표, `N/F/O/R/C/D` 기사·해외 기사·회사 발표·증권사 리포트·네이버·디시 원문.
2. `gemini_analysis()`가 한 번의 요청으로 JSON(스키마 고정)을 받습니다.
   - 첫 화면 **모닝 브리핑**: 한 줄 결론, 핵심 지표, 긍정·부정 근거(사실/추론 표시), 판단을 바꿀 핵심 변수, 종합 해석, 어제와 달라진 점(전일 분석과 비교)
   - **항목별 AI 해설**: 주가, 재무제표, 국내·해외 뉴스, 회사 발표, 증권사, 커뮤니티, 거시경제
   - **교차 검증**: 재무제표·뉴스·증권사·커뮤니티를 서로 대조한 결과
   - **증권사 비교**: 리포트별 상대적 위치·가정·위험, 보수적 전망 vs 낙관적 전망 표(작성 시점 차이 반영)
   - **커뮤니티**: 표본·제외 기준, 논점별 주장·반론·사실 확인 여부
   - **AI 심층 분석**: 실적과 주가의 괴리, 증권사와 개인의 시각 차이, 최대 위험, 호재·악재 근거의 강약, 주가에 반영된 기대, 판단을 바꿀 사건
   - **AI 종합 판단**: 단기·중기·장기 전망, 매수·매도·관망 근거, 불확실성, 상승·중립·하락 시나리오(조건과 선행 신호)
3. `audit_analysis()`와 `check_analysis()`가 응답을 검사합니다. 존재하지 않는 근거 번호는 지우고, AI가 스스로 만든 확률·목표주가·적정주가 문장은 제거하며, 원자료에서 그대로 확인되지 않는 수치는 화면에 따로 표시합니다. 필수 항목이 빠지거나 근거 번호가 부족하면 다음 모델로 다시 시도하고, 모두 실패하면 규칙 기반 해설로 돌아갑니다.
4. 결과는 `data/snapshot/<코드>/ai.json`(최신)과 `ai_history/<날짜>.json`에 저장됩니다. **저장 모드(`Rscript run.R 005930 snapshot`)는 API 키 없이 같은 수집 시각의 저장 분석을 그대로 재현**합니다. 다음 날 실행은 전일 분석을 읽어 달라진 점을 씁니다.
5. 검사 규칙은 `checks/verify.R`이 가짜 응답(`checks/ai_mock.R`, API 호출 없음)으로 시험합니다.
