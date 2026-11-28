# 브이월드 WFS 레이어 정의: 코드 컬럼과 코드 자릿수
.vw_layers <- data.frame(
  level    = c("sido", "sigungu", "emd", "ri"),
  name     = c("시도", "시군구", "읍면동", "리"),
  typename = c("lt_c_adsido_info", "lt_c_adsigg_info",
               "lt_c_ademd_info", "lt_c_adri_info"),
  code_col = c("ctprvn_cd", "sig_cd", "emd_cd", "li_cd"),
  code_len = c(2L, 5L, 8L, 10L),
  stringsAsFactors = FALSE
)

#' VWorld boundary layers
#'
#' @return A data frame with one row per supported level: `level`, `name`
#'   (Korean name), `typename` (WFS layer), `code_col` (district-code
#'   column) and `code_len` (number of digits in the code).
#'
#' @examples
#' admb_layers()
#'
#' @export
admb_layers <- function() .vw_layers

.vw_layer <- function(level) {
  i <- match(level, .vw_layers$level)
  if (length(level) != 1L || is.na(i)) {
    stop("`level` 은 ", paste0('"', .vw_layers$level, '"', collapse = ", "),
         " 중 하나여야 합니다.", call. = FALSE)
  }
  as.list(.vw_layers[i, ])
}

# 코드 앞자리(prefix)로 시작하는 모든 코드를 고르는 WFS 필터.
# 상한에 숫자가 아닌 글자("z")를 붙여 문자열 비교가 되게 한다. 상·하한을
# 모두 숫자로만 주면 서버가 숫자로 비교해 10자리 리 코드에서 0건이 나온다.
.vw_filter <- function(col, prefix) {
  lower <- if (nzchar(prefix)) prefix else "0"
  sprintf(paste0(
    "<ogc:Filter><ogc:PropertyIsBetween>",
    "<ogc:PropertyName>%s</ogc:PropertyName>",
    "<ogc:LowerBoundary><ogc:Literal>%s</ogc:Literal></ogc:LowerBoundary>",
    "<ogc:UpperBoundary><ogc:Literal>%s</ogc:Literal></ogc:UpperBoundary>",
    "</ogc:PropertyIsBetween></ogc:Filter>"), col, lower, paste0(prefix, "z"))
}

# 응답 GeoJSON 끝부분의 numberMatched 값
.vw_matched <- function(txt) {
  tail <- substring(txt, max(1L, nchar(txt) - 3000L))
  m <- regmatches(tail, regexpr('"numberMatched":[0-9]+', tail))
  if (!length(m)) stop("응답에서 건수(numberMatched)를 찾지 못했습니다.",
                       call. = FALSE)
  as.integer(sub(".*:", "", m))
}

# WFS GetFeature 1회 호출 → GeoJSON 문자열.
# props 를 주면 그 속성만(도형 없이) 받는다.
.vw_call <- function(lay, prefix, count, start, key, domain, srs, pause,
                     props = NULL) {
  resp <- httr2::request("https://api.vworld.kr/req/wfs") |>
    httr2::req_url_query(
      service = "WFS", version = "2.0.0", request = "GetFeature",
      typename = lay$typename, output = "application/json", srsname = srs,
      count = count, startindex = start, sortby = lay$code_col,
      filter = .vw_filter(lay$code_col, prefix),
      propertyname = if (!is.null(props)) paste(props, collapse = ","),
      key = key, domain = if (nzchar(domain)) domain) |>
    httr2::req_user_agent(.ua) |>
    httr2::req_retry(max_tries = 3, retry_on_failure = TRUE) |>
    httr2::req_timeout(600) |>
    httr2::req_error(is_error = function(r) FALSE) |>
    httr2::req_perform()
  txt <- httr2::resp_body_string(resp, encoding = "UTF-8")
  if (!grepl('"features"', txt, fixed = TRUE)) {
    msg <- regmatches(txt, regexpr("<ServiceException [^>]*>[^<]*", txt))
    msg <- if (length(msg)) sub("^<[^>]*>", "", msg) else substr(txt, 1, 300)
    stop("브이월드 오류 응답: ", msg, call. = FALSE)
  }
  if (pause > 0) Sys.sleep(pause)
  txt
}

# 한 번에 받을 건수. 진행 막대가 20칸쯤 움직이도록 총 건수에 맞추되,
# 요청이 너무 잘게 쪼개지지 않게 단위별 최솟값을 둔다.
.vw_page_size <- function(level, n) {
  floor_by_level <- c(sido = 1, sigungu = 10, emd = 100, ri = 200)[[level]]
  sizes <- c(1L, 2L, 5L, 10L, 20L, 50L, 100L, 200L, 500L, 1000L)
  max(sizes[sizes <= max(n / 20, floor_by_level)])
}

# startindex 는 1000 이하만 되므로, 쪽 크기 p 로 한 조건에서 받을 수 있는 최대 건수
.vw_cap <- function(page) (1000L %/% page + 1L) * page

# 받을 범위 계획: 한 조건의 건수가 cap 을 넘으면 코드 다음 자리 0~9 로 쪼갠다.
# 반환값: data.frame(prefix, n) 또는 NULL (0건)
.vw_plan <- function(lay, prefix, cap, ..., n = NULL) {
  if (is.null(n)) n <- .vw_matched(.vw_call(lay, prefix, 1L, 0L, ...))
  if (n == 0L) return(NULL)
  if (n <= cap) {
    return(data.frame(prefix = prefix, n = n, stringsAsFactors = FALSE))
  }
  if (nchar(prefix) >= lay$code_len - 1L) {
    stop("코드 ", prefix, " 는 더 쪼갤 수 없습니다.", call. = FALSE)
  }
  do.call(rbind, lapply(0:9, function(d)
    .vw_plan(lay, paste0(prefix, d), cap, ...)))
}

# prefix 범위 전체를 쪽 단위로 받아 read() 결과의 목록으로 돌려준다.
.vw_fetch <- function(lay, prefix, quiet, ..., read = .vw_read_sf,
                      page = NULL, label = "받기") {
  n0 <- .vw_matched(.vw_call(lay, prefix, 1L, 0L, ...))
  if (n0 == 0L) return(list())
  if (is.null(page)) page <- .vw_page_size(lay$level, n0)
  cap <- .vw_cap(page)
  if (!quiet && n0 > cap) message("받을 범위 확인 중 (총 ", n0, "건)...")
  plan <- .vw_plan(lay, prefix, cap, ..., n = n0)
  pb <- .pb_start(label, sum(plan$n), quiet)
  on.exit(.pb_done(pb))
  out <- list()
  for (i in seq_len(nrow(plan))) {
    for (s in seq(0L, plan$n[i] - 1L, by = page)) {
      out[[length(out) + 1L]] <-
        read(.vw_call(lay, plan$prefix[i], page, s, ...))
      .pb_tick(pb, min(page, plan$n[i] - s))
    }
  }
  out
}

.vw_read_sf <- function(txt) sf::st_read(txt, quiet = TRUE)
.vw_read_props <- function(txt) jsonlite::fromJSON(txt)$features$properties

.vw_check_key <- function(key) {
  if (!is.character(key) || length(key) != 1L || !nzchar(key)) {
    stop("브이월드 인증키가 없습니다. admb_set_vworld_key() 로 등록하세요.",
         call. = FALSE)
  }
}

.vw_check_code <- function(code, lay) {
  prefix <- if (is.null(code)) "" else as.character(code)
  if (length(prefix) != 1L || grepl("[^0-9]", prefix) ||
      nchar(prefix) > lay$code_len) {
    stop("`code` 는 ", lay$code_len, "자리 이하의 숫자 문자열이어야 합니다.",
         call. = FALSE)
  }
  prefix
}

#' List district codes and names from VWorld
#'
#' 도형 없이 구역 코드와 이름만 받는다. 빠르기 때문에 [admb_vworld()] 에
#' 넘길 `code` 를 찾을 때 쓴다.
#'
#' @inheritParams admb_vworld
#'
#' @return 데이터 프레임. `code`(구역 코드), `name`(한글 이름),
#'   `full_name`(상위 구역을 포함한 이름; 시도는 `name` 과 같음).
#'   해당 구역이 없으면 0행.
#'
#' @examples
#' \dontrun{
#' admb_codes("sido")
#' admb_codes("sigungu", code = "41")   # 경기도 시군구
#' }
#'
#' @export
admb_codes <- function(level = c("sido", "sigungu", "emd", "ri"),
                       code = NULL,
                       key = admb_get_vworld_key(),
                       domain = "",
                       pause = 0.2) {
  lay <- .vw_layer(if (missing(level)) "sido" else level)
  .vw_check_key(key)
  prefix <- .vw_check_code(code, lay)
  nm <- sub("_cd$", "_kor_nm", sub("^ctprvn", "ctp", lay$code_col))
  props <- c(lay$code_col, nm, if (lay$level != "sido") "full_nm")
  parts <- .vw_fetch(lay, substr(prefix, 1L, lay$code_len - 1L), TRUE,
                     key = key, domain = domain, srs = "EPSG:4326",
                     pause = pause, props = props, read = .vw_read_props,
                     page = 1000L)
  empty <- data.frame(code = character(), name = character(),
                      full_name = character(), stringsAsFactors = FALSE)
  if (!length(parts)) return(empty)
  x <- do.call(rbind, parts)
  out <- data.frame(
    code = as.character(x[[lay$code_col]]),
    name = as.character(x[[nm]]),
    full_name = as.character(if (lay$level == "sido") x[[nm]] else x$full_nm),
    stringsAsFactors = FALSE)
  out <- out[!duplicated(out$code) & startsWith(out$code, prefix), ]
  out <- out[order(out$code), ]
  rownames(out) <- NULL
  out
}

#' Download legal-district boundaries from VWorld
#'
#' Fetches boundary polygons from the VWorld WFS service
#' (공공데이터포털 15059008 「국토교통부_행정구역도(WMS/WFS)」) and returns
#' them as an `sf` object. `admb_vworld_shp()` also writes a shapefile.
#'
#' `level` 없이 `admb_vworld()` 만 실행하면 선택창이 차례로 뜬다:
#' **경계 종류**(시도·시군구·읍면동·리) → **시·도**(전국 또는 하나) →
#' **시·군·구**(전체 또는 하나) → **저장 방식**(R 객체만 / SHP 파일로도 저장).
#' `level` 을 주면 선택창 없이 바로 받는다.
#'
#' 서버가 한 조건에 최대 2,000건만 돌려주므로, 법정동 코드 범위로 조회하고
#' 건수가 많은 범위는 코드 앞자리를 한 자리씩 늘려 자동으로 나눠 받는다.
#' 전국 `"ri"` 는 10분 이상 걸릴 수 있다.
#'
#' 받기, 도형 보정, SHP 저장 단계마다 진행 막대가 진행률, 처리 건수,
#' 경과 시간, 남은 예상 시간을 보여 준다. `quiet = TRUE` 로 끈다.
#'
#' 원본에는 중복 꼭짓점, 점이 모자란 고리, 자기교차 때문에
#' `sf::st_is_valid()` 가 `FALSE` 인 도형이 섞여 있다. 그대로 두면
#' `sf::st_simplify()`, `sf::st_area()`, `sf::st_intersection()` 등이
#' "Loop 0 is not valid: Edge ... has duplicate vertex" 오류로 멈춘다.
#' 그래서 기본으로 이런 도형을 자동 보정하고 모든 도형을 MULTIPOLYGON 으로
#' 맞춘다. 서버가 준 원본 그대로가 필요하면 `make_valid = FALSE` 를 준다.
#'
#' @param level 경계 단위. `"sido"`(시도), `"sigungu"`(시군구),
#'   `"emd"`(읍면동), `"ri"`(리) 중 하나. [admb_layers()] 참고.
#'   `NULL`(기본값)이면 선택창으로 고른다.
#' @param code 법정동 코드 앞자리(숫자 문자열). 주면 그 코드로 시작하는
#'   구역만 받는다. 예: `"11"` 서울, `"41135"` 성남시 분당구. `NULL` 이면 전국.
#'   [admb_codes()] 로 코드를 찾을 수 있다.
#' @param key 브이월드 인증키. 기본값은 [admb_get_vworld_key()].
#' @param domain 인증키 발급 때 등록한 URL. 보통 비워 둔다.
#' @param crs 좌표계 EPSG 번호. 기본 `4326`.
#' @param make_valid `TRUE`(기본값)면 invalid 도형을
#'   [sf::st_make_valid()] 로 보정한다. `FALSE` 면 원본 그대로 둔다.
#' @param quiet `TRUE` 면 진행 막대와 메시지를 숨긴다.
#' @param pause 호출 사이 대기 시간(초).
#'
#' @return `admb_vworld()` 는 `sf` 객체. 구역 코드 컬럼(`ctprvn_cd`,
#'   `sig_cd`, `emd_cd`, `li_cd` 중 하나)과 한글·영문 이름을 담는다.
#'   해당 구역이 없거나 선택창에서 취소하면 `NULL`. 선택창으로 받은
#'   결과와 `admb_vworld_shp()` 의 결과는 보이지 않게 반환한다.
#'
#' @examples
#' \dontrun{
#' admb_set_vworld_key("MY_VWORLD_KEY")
#' x <- admb_vworld()            # 선택창으로 고르기
#' sido <- admb_vworld("sido")
#' seoul_emd <- admb_vworld("emd", code = "11")
#' admb_vworld_shp("sigungu", "boundary/sigungu.shp")
#' }
#'
#' @export
admb_vworld <- function(level = NULL,
                        code = NULL,
                        key = admb_get_vworld_key(),
                        domain = "",
                        crs = 4326,
                        make_valid = TRUE,
                        quiet = FALSE,
                        pause = 0.2) {
  .vw_check_key(key)
  shp_path <- NULL
  by_menu <- is.null(level)
  if (by_menu) {
    sel <- .menu_select(code, key = key, domain = domain, pause = pause)
    if (is.null(sel)) return(invisible(NULL))
    level <- sel$level; code <- sel$code; shp_path <- sel$path
  }
  lay <- .vw_layer(level)
  prefix <- .vw_check_code(code, lay)
  # 코드 전체 자릿수를 하한으로 주면 서버 비교가 틀어지므로, 조회는 한 자리
  # 짧게 하고 결과에서 다시 거른다.
  query <- substr(prefix, 1L, lay$code_len - 1L)
  .pb_show_now()
  parts <- .vw_fetch(lay, query, quiet, key = key, domain = domain,
                     srs = paste0("EPSG:", crs), pause = pause,
                     label = paste0(lay$name, " 받기"))
  if (!length(parts)) return(NULL)
  res <- do.call(rbind, parts)
  res <- res[!duplicated(res[[lay$code_col]]) &
               startsWith(as.character(res[[lay$code_col]]), prefix), ]
  if (!nrow(res)) return(NULL)
  res <- sf::st_set_crs(res, crs)
  if (make_valid) res <- .fix_geometry(res, quiet)
  if (!is.null(shp_path)) .write_shp(res, shp_path, quiet)
  if (by_menu) invisible(res) else res
}

# invalid 도형(중복 꼭짓점·점 부족·자기교차)만 골라 보정하고, 전체를
# MULTIPOLYGON 으로 맞춘다. 유효한 도형의 좌표는 건드리지 않는다.
#
# 경위도 좌표는 구면(s2)과 평면(GEOS) 두 기준으로 검사한다. 중복 꼭짓점은
# s2 에서만, 일부 자기교차는 GEOS 에서만 걸리기 때문이다. 보정은 GEOS 로
# 하고(고리 방향이 SHP 규격에 맞게 나온다), 그래도 s2 에서 invalid 로 남는
# 도형만 s2 로 다시 고친다.
.fix_geometry <- function(x, quiet = FALSE) {
  g <- sf::st_geometry(x)
  planar <- function(expr) {
    old <- suppressMessages(sf::sf_use_s2(FALSE))
    on.exit(suppressMessages(sf::sf_use_s2(old)))
    suppressWarnings(expr)
  }
  invalid <- function(g) {
    v <- sf::st_is_valid(g)
    is.na(v) | !v
  }
  polygons_only <- function(f) {
    mixed <- !sf::st_geometry_type(f) %in% c("POLYGON", "MULTIPOLYGON")
    for (i in which(mixed)) {
      f[i] <- sf::st_union(sf::st_collection_extract(f[i], "POLYGON"))
    }
    f
  }
  pb <- .pb_start("도형 보정", length(g), quiet)
  on.exit(.pb_done(pb))
  n_bad <- 0L
  for (idx in .chunks(length(g))) {
    part <- g[idx]
    bad <- invalid(part) | planar(invalid(part))
    if (any(bad)) {
      part[bad] <- planar(polygons_only(sf::st_make_valid(part[bad])))
      left <- invalid(part)
      if (any(left)) part[left] <- polygons_only(sf::st_make_valid(part[left]))
      g[idx] <- part
      n_bad <- n_bad + sum(bad)
    }
    .pb_tick(pb, length(idx))
  }
  .pb_done(pb); pb <- NULL
  if (n_bad > 0L && !quiet) message("invalid 도형 ", n_bad, "건 보정")
  sf::st_geometry(x) <- sf::st_cast(g, "MULTIPOLYGON")
  x
}

# SHP 로 저장. 덩어리로 나눠 이어 쓰면서 진행 막대를 움직인다.
.write_shp <- function(x, path, quiet = FALSE) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  pb <- .pb_start("SHP 저장", nrow(x), quiet)
  on.exit(.pb_done(pb))
  first <- TRUE
  for (idx in .chunks(nrow(x))) {
    if (first) {
      sf::st_write(x[idx, ], path, layer_options = "ENCODING=UTF-8",
                   delete_layer = TRUE, quiet = TRUE)
      first <- FALSE
    } else {
      sf::st_write(x[idx, ], path, append = TRUE, quiet = TRUE)
    }
    .pb_tick(pb, length(idx))
  }
  .pb_done(pb); pb <- NULL
  if (!quiet) message("저장: ", path, " (", nrow(x), "건)")
}

#' @rdname admb_vworld
#' @param path 저장할 `.shp` 파일 경로. 폴더가 없으면 만든다. 같은 이름의
#'   파일은 덮어쓴다.
#' @param ... `admb_vworld()` 로 넘길 인자.
#' @export
admb_vworld_shp <- function(level, path, ..., make_valid = TRUE,
                            quiet = FALSE) {
  .pb_show_now()
  x <- admb_vworld(level, ..., make_valid = make_valid, quiet = quiet)
  if (is.null(x)) stop("받은 구역이 없어 저장하지 않았습니다.", call. = FALSE)
  .write_shp(x, path, quiet)
  invisible(x)
}
