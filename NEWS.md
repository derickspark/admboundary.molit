# admboundary.molit 0.3.0

* **진행 막대** — 받기, 도형 보정, SHP 저장 단계마다 진행률 막대, 처리 건수,
  경과 시간, 남은 예상 시간을 한 줄로 보여 준다. `quiet = TRUE` 로 끈다.
* 막대가 고르게 움직이도록 한 번에 받는 건수를 총 건수에 맞춰 조절
  (시도 1건, 시군구 10건, 읍면동 100~200건, 리 200~500건 단위).
* SHP 는 덩어리로 나눠 이어 쓴다. 결과 파일은 전과 같다.
* `cli` 패키지 의존성 추가.

# admboundary.molit 0.2.2

* **`admb_vworld()` 도 기본으로 invalid 도형을 보정** — 받은 `sf` 객체에
  `st_simplify()` 등을 쓰면 "Loop 0 is not valid: Edge ... has duplicate
  vertex" 오류가 나던 문제 해결. `make_valid` 기본값이 `TRUE` 로 바뀜.
  원본 그대로 받으려면 `make_valid = FALSE`.

# admboundary.molit 0.2.1

* **SHP 저장 시 invalid 도형 자동 보정** — `admb_vworld_shp()` 와 선택창의
  SHP 저장은 중복 꼭짓점·점 부족·자기교차로 invalid 인 도형을 자동으로
  고치고 모든 도형을 MULTIPOLYGON 으로 맞춘다. 끄려면
  `admb_vworld_shp(..., make_valid = FALSE)`.
* `make_valid = TRUE` 는 이제 invalid 도형만 골라 보정한다 (유효한 도형의
  좌표는 그대로).

# admboundary.molit 0.2.0

* **선택창** — `admb_vworld()` 를 `level` 없이 실행하면 경계 종류 → 시·도 →
  시·군·구 → 저장 방식을 차례로 고르는 선택창이 뜬다. `level` 을 주면
  전처럼 바로 받는다.
* `admb_codes()` — 도형 없이 구역 코드와 이름만 빠르게 조회.
* `admb_vworld()` 의 `level` 기본값이 `"sido"` 에서 `NULL`(선택창)로 바뀜.

# admboundary.molit 0.1.0

* 첫 릴리스. 스크립트 `행정구역_shp_다운로드.R` 를 패키지로 옮김.
* `admb_vworld()` / `admb_vworld_shp()` — 브이월드 WFS 에서 법정구역 경계
  (시도·시군구·읍면동·리)를 받아 `sf` 객체 또는 SHP 로 저장. 2,000건 제한은
  코드 범위 자동 분할로 처리. `code` 로 일부 지역만 받을 수 있음.
* `admb_sgis_download()` / `admb_sgis_url()` — 공공데이터포털 SGIS 행정구역
  경계 zip 을 키 없이 내려받음.
* `admb_set_vworld_key()` / `admb_get_vworld_key()` — 인증키 관리.
