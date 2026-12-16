# 모든 지표는 해당 시점까지 공개된 가격으로 계산한다.
ema <- function(x, n) {
  y <- rep(NA_real_, length(x))
  if (length(x) < n)
    return(y)
  y[n] <- mean(x[seq_len(n)])
  if (length(x) > n)
    for (i in (n + 1):length(x)) y[i] <- y[i - 1] + 2/(n + 1) * (x[i] - y[i - 1])
  y
}
roll <- function(x, n, fun) {
  out <- rep(NA_real_, length(x))
  if (length(x) >= n)
    for (i in n:length(x)) out[i] <- fun(x[(i - n + 1):i])
  out
}
lag_n <- function(x, n = 1L) head(c(rep(NA_real_, n), x), length(x))
rsi14 <- function(x) {
  change <- diff(x)
  up <- pmax(change, 0)
  down <- pmax(-change, 0)
  smooth <- function(x) {
    out <- rep(NA_real_, length(x))
    out[14] <- mean(x[1:14])
    if (length(x) > 14)
      for (i in 15:length(x)) out[i] <- (13 * out[i - 1] + x[i])/14
    out
  }
  u <- smooth(up)
  d <- smooth(down)
  c(NA_real_, ifelse(u + d == 0, 50, 100 * u/(u + d)))
}
metrics <- function(p, m, s) {
  # 종목 거래일 기준 왼쪽 결합: 지수 값이 빠진 날(공급자 결측)도 종목 시세는 남기고 시장 비교만 NA로 둔다.
  x <- merge(p, m[c("date", "adj", "aopen")], by = "date", suffixes = c("", "_m"), all.x = TRUE)
  x <- x[x$date >= min(m$date), ]
  sector_match <- match(x$date, s$date)
  x$sector_adj <- s$adj[sector_match]
  if (sum(is.finite(x$adj_m)) < 65)
    stop("종목과 시장 공통 거래일 부족")
  x$ret <- x$adj/lag_n(x$adj) - 1
  x$ma20 <- roll(x$adj, 20, mean)
  x$rsi <- rsi14(x$adj)
  x$macd <- ema(x$adj, 12) - ema(x$adj, 26)
  x$momentum <- 100 * (x$adj/lag_n(x$adj, 20) - 1)
  x$relative <- x$momentum - 100 * (x$adj_m/lag_n(x$adj_m, 20) - 1)
  x$industry <- x$momentum - 100 * (x$sector_adj/lag_n(x$sector_adj, 20) - 1)
  x$volatility <- 100 * sqrt(252) * roll(x$ret, 20, sd)
  x$mdd <- 100 * roll(x$adj, 60, function(v) min(v/cummax(v) - 1))
  x$volume_ratio <- x$volume/lag_n(roll(x$volume, 20, mean))
  x$volume_ratio[!is.finite(x$volume_ratio)] <- NA_real_
  x$z <- (x$ret - lag_n(roll(x$ret, 20, mean)))/lag_n(roll(x$ret, 20, sd))
  x$opposite <- x$ret * (x$adj_m/lag_n(x$adj_m) - 1) < 0 & abs(x$ret - (x$adj_m/lag_n(x$adj_m) -
    1)) >= 0.02
  # 세 방향 신호의 평균을 0~100으로 환산한다.
  x$A <- 50 + 50 * (sign(x$adj - x$ma20) + sign(x$macd) + sign(x$momentum))/3
  x
}
label <- function(score) ifelse(!is.finite(score), "보류", ifelse(score >= 65, "강세",
  ifelse(score <= 35, "약세", "관망")))
model_scores <- function(row, f, n) {
  news <- if (!is.null(n) && nrow(n))
    50 + 50 * mean(n$tone) else NA_real_
  fundamental <- if (!is.null(f))
    50 + 25 * (sign(f$growth) + sign(f$margin)) else NA_real_
  market <- 50 + 25 * (sign(row$relative) + sign(row$industry))
  c(A = row$A, B = (row$A + news)/2, C = (row$A + news + fundamental + market)/4)
}
# 한 거래일의 시가로 진입해 그날 포함 다섯 번째 거래일 종가에서 비교한다.
outcome <- function(x, i) {
  j <- i + 4L
  if (!length(i) || is.na(i) || j > nrow(x))
    return(NA_real_)
  100 * (x$adj[j]/x$aopen[i] - x$adj_m[j]/x$aopen_m[i])
}
backtest <- function(x) {
  # 5일씩 떨어진 진입일을 사용하여 동일 보유일의 중복 집계를 피한다.
  ix <- if (nrow(x) >= 65) seq(61, nrow(x) - 4, by = 5) else integer()
  d <- data.frame(entry = x$date[ix], exit = x$date[ix + 4], view = label(x$A[ix - 1]), excess = vapply(ix,
    function(i) outcome(x, i), numeric(1)))
  d[is.finite(d$excess), ]
}
summarise_scores <- function(d) {
  if (!nrow(d))
    return(data.frame())
  do.call(rbind, lapply(split(d, d$view), function(g) {
    data.frame(view = g$view[1], n = nrow(g), mean_excess = round(mean(g$excess), 2),
      hit_pct = if (g$view[1] == "관망")
        NA_real_ else round(100 * mean(if (g$view[1] == "강세") g$excess > 0 else g$excess <
        0), 1))
  }))
}
