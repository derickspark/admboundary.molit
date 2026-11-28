# 진행 막대: 진행률 막대 + 건수 + 경과 시간 + 남은 예상 시간.
# 80칸 콘솔에서 한 줄에 들어가도록 막대는 16칸으로 직접 그린다.
# quiet 이거나 total 이 0 이면 NULL 을 돌려주고, 나머지 함수는 NULL 을 무시한다.
.pb_start <- function(label, total, quiet = FALSE, unit = "건") {
  if (isTRUE(quiet) || total <= 0L) return(NULL)
  id <- cli::cli_progress_bar(
    total = total,
    format = paste0(
      label, " {cli::pb_extra$bar} {cli::pb_percent} ",
      "│ {cli::pb_current}/{cli::pb_total}", unit, " ",
      "│ 경과 {cli::pb_elapsed} ",
      "│ 남은 ~{cli::pb_eta}"),
    format_done = paste0(
      "{cli::col_green(cli::symbol$tick)} ", label,
      " 완료 · {cli::pb_total}", unit,
      " · 소요 {cli::pb_elapsed}"),
    extra = list(bar = .pb_bar(0)),
    clear = FALSE,
    .auto_close = FALSE,
    .envir = globalenv()
  )
  pb <- new.env(parent = emptyenv())
  pb$id <- id; pb$total <- total; pb$done <- 0L
  pb
}

.pb_tick <- function(pb, n = 1L) {
  if (is.null(pb)) return(invisible())
  pb$done <- min(pb$total, pb$done + n)
  cli::cli_progress_update(id = pb$id, set = pb$done,
                           extra = list(bar = .pb_bar(pb$done / pb$total)),
                           force = TRUE)
  invisible()
}

.pb_done <- function(pb) {
  if (!is.null(pb)) cli::cli_progress_done(id = pb$id)
  invisible()
}

# 비율(0~1)을 16칸 막대 문자열로
.pb_bar <- function(frac, width = 16L) {
  k <- as.integer(round(max(0, min(1, frac)) * width))
  paste0(strrep("■", k), strrep("·", width - k))
}

# 진행 막대가 2초 기다리지 않고 바로 보이게 한다 (함수가 끝나면 원래대로).
.pb_show_now <- function(envir = parent.frame()) {
  old <- options(cli.progress_show_after = 0)
  do.call(on.exit, list(substitute(options(old), list(old = old)), add = TRUE),
          envir = envir)
}

# 1..n 을 대략 `parts` 덩어리로 나눈 인덱스 목록
.chunks <- function(n, parts = 20L) {
  if (n <= 0L) return(list())
  size <- max(1L, as.integer(ceiling(n / parts)))
  split(seq_len(n), (seq_len(n) - 1L) %/% size)
}
