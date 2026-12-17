# 오프라인 시험용 가짜 Gemini 응답. 실제 API를 부르지 않고 검증 규칙(근거 번호, 금지 문장, 수치 표시)을 시험한다.
# 응답 내용은 시험용 문장이며 실제 분석이 아니다.
mock_generate <- function(prompt, schema, model, key, ...) {
  ev <- jsonlite::fromJSON(sub("^.*\\[근거 묶음 JSON\\]\n", "", prompt), simplifyVector = FALSE)
  ids <- vapply(ev$원문자료, function(d) d$id, "")
  pick <- function(prefix) { x <- ids[startsWith(ids, prefix)]; if (length(x)) x[1] else "P1" }
  r <- function(prefix) paste0("[", pick(prefix), "]")
  t <- function(label) paste0("시험 문장: ", label, " [P1]", r("N"), ".")
  analysts <- ids[startsWith(ids, "R")]
  posts <- ids[startsWith(ids, "C") | startsWith(ids, "D")]
  list(ok = TRUE, value = list(
    briefing = list(headline = "시험용 헤드라인", summary = paste(t("요약"), "이 종목의 적정 주가는 999,999원이다. 상승 확률은 70%다."),
      positives = list(list(text = t("긍정"), basis = "사실")), negatives = list(list(text = paste0(t("부정"), " [Z9]"), basis = "추론")),
      variables = list(list(variable = "메모리 가격", why = t("변수"))), changes = "전일 분석 기록 없음"),
    sections = setNames(lapply(c("price", "financials", "news", "foreign", "management", "analyst", "community", "macro"), t),
      c("price", "financials", "news", "foreign", "management", "analyst", "community", "macro")),
    cross_checks = list(list(topic = "실적과 주가", observed = "[S1][P1] 시험", interpretation = "시험 해석 12345.6조원 [S1]")),
    analyst_items = lapply(analysts, function(id) list(id = id, stance = "중간", summary = paste0("시험 [", id, "]"), assumption = "가정", risk = "위험")),
    analyst_compare = list(list(dimension = "메모리 가격", conservative = r("R"), optimistic = r("R"))),
    community_quality = "시험 표본",
    community_topics = if (length(posts)) list(list(title = "업황", prevailing = paste0("시험 [", posts[1], "]"), counter = "반론", verifiable = "확인")) else list(),
    deep_qa = lapply(c(ai_questions), function(q) list(question = q, answer = t("답"), basis = "혼합")),
    judgment = setNames(lapply(c("short_term", "mid_term", "long_term", "buy_case", "sell_case", "hold_case", "uncertainty"), t),
      c("short_term", "mid_term", "long_term", "buy_case", "sell_case", "hold_case", "uncertainty")),
    scenarios = lapply(c("하락", "상승", "중립"), function(n) list(name = n, conditions = t(n), signals = t("신호")))))
}
