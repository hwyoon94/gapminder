# clean.R
# Gapminder 데이터 품질 점검 스크립트
# 사용법: 프로젝트 루트에서  Rscript code/clean.R

# ---- 0. 설정 --------------------------------------------------------------
# 프로젝트 루트 또는 code/ 어디서 실행해도 동작하도록 경로 자동 탐색
root_rel    <- if (file.exists(file.path("data", "gapminder.csv"))) "." else ".."
input_path  <- file.path(root_rel, "data", "gapminder.csv")
output_path <- file.path(root_rel, "data", "gapminder_clean.csv")

stopifnot(file.exists(input_path))

# ---- 1. 데이터 불러오기 ---------------------------------------------------
df <- read.csv(input_path, stringsAsFactors = FALSE)

cat("================ 데이터 품질 점검 ================\n")
cat(sprintf("파일: %s\n", input_path))
cat(sprintf("행 수: %d, 열 수: %d\n\n", nrow(df), ncol(df)))

# ---- 2. 구조 / 타입 -------------------------------------------------------
cat("---- 컬럼 구조 ----\n")
str(df)
cat("\n")

# 기대하는 스키마
expected_cols <- c("country", "year", "pop", "continent", "lifeExp", "gdpPercap")
missing_cols  <- setdiff(expected_cols, names(df))
extra_cols    <- setdiff(names(df), expected_cols)
if (length(missing_cols) > 0)
  cat(sprintf("[경고] 누락된 컬럼: %s\n", paste(missing_cols, collapse = ", ")))
if (length(extra_cols) > 0)
  cat(sprintf("[정보] 예상 외 컬럼: %s\n", paste(extra_cols, collapse = ", ")))

# ---- 3. 결측치 (NA) -------------------------------------------------------
cat("\n---- 컬럼별 결측치(NA) 개수 ----\n")
na_counts <- sapply(df, function(x) sum(is.na(x)))
print(na_counts)
cat(sprintf("\n총 결측치: %d\n", sum(na_counts)))

# ---- 4. 중복 행 -----------------------------------------------------------
cat("\n---- 중복 점검 ----\n")
dup_rows <- sum(duplicated(df))
cat(sprintf("완전 중복 행: %d\n", dup_rows))

# country + year 조합은 유일해야 함 (자연 키)
if (all(c("country", "year") %in% names(df))) {
  dup_keys <- sum(duplicated(df[, c("country", "year")]))
  cat(sprintf("(country, year) 키 중복: %d\n", dup_keys))
}

# ---- 5. 범위 / 이상치 검사 ------------------------------------------------
cat("\n---- 수치형 컬럼 요약 ----\n")
num_cols <- intersect(c("year", "pop", "lifeExp", "gdpPercap"), names(df))
print(summary(df[, num_cols]))

check_range <- function(col, lo, hi) {
  if (!col %in% names(df)) return(invisible())
  bad <- which(df[[col]] < lo | df[[col]] > hi | is.na(df[[col]]))
  if (length(bad) > 0)
    cat(sprintf("[경고] %s: 허용범위[%s, %s] 벗어난 값 %d개\n",
                col, lo, hi, length(bad)))
  else
    cat(sprintf("[정상] %s: 모든 값이 [%s, %s] 범위 내\n", col, lo, hi))
}

cat("\n---- 범위 검증 ----\n")
check_range("year",      1800, 2100)
check_range("pop",          0, Inf)
check_range("lifeExp",      0, 120)
check_range("gdpPercap",    0, Inf)

# ---- 6. 범주형 컬럼 점검 --------------------------------------------------
cat("\n---- 범주형 컬럼 ----\n")
if ("continent" %in% names(df)) {
  cat("continent 분포:\n")
  print(table(df$continent, useNA = "ifany"))
}
if ("country" %in% names(df)) {
  cat(sprintf("\n고유 국가 수: %d\n", length(unique(df$country))))
}
if ("year" %in% names(df)) {
  cat(sprintf("연도 범위: %d ~ %d (고유 %d개)\n",
              min(df$year, na.rm = TRUE), max(df$year, na.rm = TRUE),
              length(unique(df$year))))
}

# 국가별 관측치 수가 일정한지 (불균형 패널 점검)
if (all(c("country", "year") %in% names(df))) {
  obs_per_country <- table(df$country)
  if (length(unique(obs_per_country)) == 1) {
    cat(sprintf("[정상] 모든 국가가 동일하게 %d개 관측치 보유 (균형 패널)\n",
                unique(obs_per_country)))
  } else {
    cat("[경고] 국가별 관측치 수 불균형:\n")
    print(table(obs_per_country))
  }
}

# ---- 7. 공백/문자열 점검 --------------------------------------------------
cat("\n---- 문자열 컬럼 공백 점검 ----\n")
char_cols <- names(df)[sapply(df, is.character)]
for (col in char_cols) {
  trimmed <- sum(df[[col]] != trimws(df[[col]]), na.rm = TRUE)
  empties <- sum(trimws(df[[col]]) == "", na.rm = TRUE)
  cat(sprintf("%-12s 앞뒤공백: %d, 빈문자열: %d\n", col, trimmed, empties))
}

# ---- 8. 정리된 데이터 저장 ------------------------------------------------
clean <- df

# 문자열 공백 제거
for (col in char_cols) clean[[col]] <- trimws(clean[[col]])

# 완전 중복 행 제거
before <- nrow(clean)
clean <- clean[!duplicated(clean), ]
removed <- before - nrow(clean)

# 일관된 정렬
if (all(c("country", "year") %in% names(clean)))
  clean <- clean[order(clean$country, clean$year), ]

write.csv(clean, output_path, row.names = FALSE)

cat("\n================ 정리 완료 ================\n")
cat(sprintf("중복 제거: %d행\n", removed))
cat(sprintf("정리된 데이터 저장: %s (%d행)\n", output_path, nrow(clean)))
