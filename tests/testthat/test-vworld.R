geojson <- function(codes, matched, col = "emd_cd") {
  feats <- vapply(codes, function(cd) sprintf(
    '{"type":"Feature","id":"x.%s","geometry":{"type":"Polygon","coordinates":[[[127,37],[127.1,37],[127.1,37.1],[127,37]]]},"properties":{"%s":"%s"}}',
    cd, col, cd), "")
  sprintf('{"type":"FeatureCollection","features":[%s],"totalFeatures":%d,"numberMatched":%d,"numberReturned":%d}',
          paste(feats, collapse = ","), matched, matched, length(codes))
}

test_that("레이어 표와 level 검증", {
  expect_equal(admb_layers()$level, c("sido", "sigungu", "emd", "ri"))
  expect_equal(.vw_layer("ri")$code_len, 10L)
  expect_error(.vw_layer("dong"))
})

test_that("필터는 문자열 범위(prefix ~ prefix+z)를 만든다", {
  f <- .vw_filter("emd_cd", "41")
  expect_match(f, "<ogc:Literal>41</ogc:Literal>", fixed = TRUE)
  expect_match(f, "<ogc:Literal>41z</ogc:Literal>", fixed = TRUE)
  f0 <- .vw_filter("ctprvn_cd", "")
  expect_match(f0, "<ogc:Literal>0</ogc:Literal>", fixed = TRUE)
  expect_match(f0, "<ogc:Literal>z</ogc:Literal>", fixed = TRUE)
})

test_that("전체 자릿수 code 는 한 자리 짧게 조회한 뒤 거른다", {
  seen <- character()
  local_mocked_bindings(.vw_call = function(lay, prefix, count, start, ...) {
    seen <<- c(seen, prefix)
    geojson(c("11110101", "11110102"), 2L)
  })
  res <- admb_vworld("emd", code = "11110102", key = "k", quiet = TRUE, pause = 0)
  expect_equal(unique(seen), "1111010")
  expect_equal(res$emd_cd, "11110102")
})

test_that("numberMatched 를 읽는다", {
  expect_equal(.vw_matched(geojson("11110101", 5067L)), 5067L)
  expect_error(.vw_matched("{}"))
})

test_that("키와 code 입력 검증", {
  expect_error(admb_vworld("sido", key = ""), "인증키")
  expect_error(admb_vworld("sido", code = "1a", key = "k"), "code")
  expect_error(admb_vworld("sido", code = "123", key = "k"), "code")
})

test_that("쪽 크기와 한 조건의 최대 건수", {
  expect_equal(.vw_page_size("sido", 16L), 1L)
  expect_equal(.vw_page_size("sigungu", 256L), 10L)
  expect_equal(.vw_page_size("emd", 87L), 100L)
  expect_equal(.vw_page_size("emd", 5067L), 200L)
  expect_equal(.vw_page_size("ri", 15161L), 500L)
  expect_equal(.vw_page_size("ri", 1e6), 1000L)
  expect_equal(.vw_cap(1000L), 2000L)
  expect_equal(.vw_cap(200L), 1200L)
  expect_equal(.vw_cap(1L), 1001L)
})

test_that("건수가 많은 범위는 다음 자리로 쪼개 쪽 단위로 받는다", {
  calls <- character()
  # 총 5000건 → 쪽 200건, 한 조건 최대 1200건
  local_mocked_bindings(.vw_call = function(lay, prefix, count, start, ...) {
    calls <<- c(calls, sprintf("%s|%d|%d", prefix, count, start))
    n <- switch(prefix, "4" = 5000L, "41" = 300L, "42" = 1L, 0L)
    if (count == 1L) return(geojson(character(), n))
    codes <- if (prefix == "41") {
      sprintf("41%06d", if (start == 0L) 1:3 else 4:5)
    } else "42000001"
    geojson(codes, n)
  })
  res <- admb_vworld("emd", code = "4", key = "k", quiet = TRUE, pause = 0)
  expect_s3_class(res, "sf")
  expect_equal(nrow(res), 6L)
  expect_equal(sf::st_crs(res)$epsg, 4326L)
  # 41 은 300건이라 두 쪽(0, 200)으로 받는다
  expect_true(all(c("41|200|0", "41|200|200", "42|200|0") %in% calls))
  expect_false("4|200|0" %in% calls)
})

test_that("해당 구역이 없으면 NULL", {
  local_mocked_bindings(.vw_call = function(...) geojson(character(), 0L))
  expect_null(admb_vworld("ri", code = "99", key = "k", quiet = TRUE))
})

test_that("중복 코드는 한 번만 남긴다", {
  local_mocked_bindings(.vw_call = function(lay, prefix, count, start, ...)
    geojson(c("11110101", "11110101", "11110102"), 3L))
  res <- admb_vworld("emd", key = "k", quiet = TRUE, pause = 0)
  expect_equal(res$emd_cd, c("11110101", "11110102"))
})

test_that("admb_codes 는 코드·이름 표를 만든다", {
  local_mocked_bindings(.vw_call = function(lay, prefix, count, start, ..., props = NULL) {
    expect_equal(props, c("sig_cd", "sig_kor_nm", "full_nm"))
    '{"type":"FeatureCollection","features":[{"type":"Feature","id":"a.2","geometry":null,"properties":{"sig_cd":"41113","sig_kor_nm":"\uad8c\uc120\uad6c","full_nm":"g2"}},{"type":"Feature","id":"a.1","geometry":null,"properties":{"sig_cd":"41111","sig_kor_nm":"\uc7a5\uc548\uad6c","full_nm":"g1"}}],"numberMatched":2}'
  })
  x <- admb_codes("sigungu", code = "41", key = "k", pause = 0)
  expect_equal(names(x), c("code", "name", "full_name"))
  expect_equal(x$code, c("41111", "41113"))
  expect_equal(x$full_name, c("g1", "g2"))
})

test_that("admb_codes 결과가 없으면 0행", {
  local_mocked_bindings(.vw_call = function(...) '{"features":[],"numberMatched":0}')
  expect_equal(nrow(admb_codes("ri", code = "11", key = "k")), 0L)
})

# 중복 꼭짓점이 있는 고리 하나와 정상 고리 하나
bad_good <- function() {
  dup <- sf::st_polygon(list(rbind(c(127, 37), c(127.1, 37), c(127.1, 37),
                                   c(127.1, 37.1), c(127, 37))))
  ok <- sf::st_polygon(list(rbind(c(128, 37), c(128.1, 37), c(128.1, 37.1),
                                  c(128, 37))))
  sf::st_sf(emd_cd = c("1", "2"), geometry = sf::st_sfc(dup, ok, crs = 4326))
}

test_that("invalid 도형만 보정하고 MULTIPOLYGON 으로 맞춘다", {
  x <- bad_good()
  expect_equal(sf::st_is_valid(x), c(FALSE, TRUE))
  expect_message(y <- .fix_geometry(x), "1건 보정")
  expect_silent(.fix_geometry(x, quiet = TRUE))
  expect_true(all(sf::st_is_valid(y)))
  expect_true(all(sf::st_geometry_type(y) == "MULTIPOLYGON"))
  expect_equal(y$emd_cd, x$emd_cd)
  # 유효했던 도형의 좌표는 그대로
  expect_equal(sf::st_coordinates(y[2, ])[, 1:2], sf::st_coordinates(x[2, ])[, 1:2])
  expect_silent(.fix_geometry(y, quiet = TRUE))
})

dup_json <- '{"type":"FeatureCollection","features":[{"type":"Feature","id":"x.1","geometry":{"type":"Polygon","coordinates":[[[127,37],[127.1,37],[127.1,37],[127.1,37.1],[127,37]]]},"properties":{"emd_cd":"11110101"}}],"numberMatched":1}'

test_that("기본으로 보정하고, make_valid = FALSE 면 원본 그대로", {
  local_mocked_bindings(.vw_call = function(...) dup_json)
  fixed <- admb_vworld("emd", key = "k", quiet = TRUE, pause = 0)
  expect_true(sf::st_is_valid(fixed))
  expect_no_error(sf::st_simplify(fixed, dTolerance = 100))
  raw <- admb_vworld("emd", key = "k", quiet = TRUE, pause = 0,
                     make_valid = FALSE)
  expect_false(sf::st_is_valid(raw))
  path <- file.path(withr::local_tempdir(), "a.shp")
  suppressMessages(admb_vworld_shp("emd", path, key = "k", quiet = TRUE, pause = 0))
  expect_true(all(sf::st_is_valid(sf::st_read(path, quiet = TRUE))))
  suppressMessages(admb_vworld_shp("emd", path, key = "k", quiet = TRUE,
                                   pause = 0, make_valid = FALSE))
  expect_false(all(sf::st_is_valid(sf::st_read(path, quiet = TRUE))))
})

test_that("덩어리 나누기와 막대 그리기", {
  expect_equal(length(.chunks(0L)), 0L)
  expect_equal(unname(lengths(.chunks(5L))), rep(1L, 5))
  ch <- .chunks(1001L)
  expect_equal(sort(unlist(ch, use.names = FALSE)), 1:1001)
  expect_lte(length(ch), 20L)
  expect_equal(nchar(.pb_bar(0.5)), 16L)
  expect_equal(.pb_bar(0), strrep("\u00b7", 16))
  expect_equal(.pb_bar(1), strrep("\u25a0", 16))
  expect_equal(.pb_bar(2), .pb_bar(1))
})

test_that("진행 막대를 켜도 결과는 같고, 여러 덩어리로 쓴 SHP 가 온전하다", {
  n <- 45L
  polys <- lapply(seq_len(n), function(i) sf::st_polygon(list(rbind(
    c(127 + i / 100, 37), c(127.005 + i / 100, 37),
    c(127.005 + i / 100, 37.005), c(127 + i / 100, 37)))))
  x <- sf::st_sf(emd_cd = sprintf("%08d", seq_len(n)),
                 nm = rep("\uac00\ub098\ub2e4", n),
                 geometry = sf::st_sfc(polys, crs = 4326))
  path <- file.path(withr::local_tempdir(), "chunk.shp")
  suppressMessages(.write_shp(.fix_geometry(x, quiet = FALSE), path, quiet = FALSE))
  z <- sf::st_read(path, quiet = TRUE)
  expect_equal(z$emd_cd, x$emd_cd)
  expect_equal(z$nm, x$nm)
  expect_true(all(sf::st_is_valid(z)))
  # 같은 경로에 다시 쓰면 덮어쓴다 (이어 붙지 않는다)
  suppressMessages(.write_shp(x[1:3, ], path, quiet = TRUE))
  expect_equal(nrow(sf::st_read(path, quiet = TRUE)), 3L)
})
