# eda.R
# Gapminder 탐색적 데이터 분석 (EDA)
# 사용법: Rscript eda.R
# 콘솔에 요약 통계를 출력하고, 그래프를 document/figures/ 에 PNG로 저장합니다.

# ---- 0. 설정 --------------------------------------------------------------
input_path <- file.path("data", "gapminder.csv")
fig_dir    <- file.path("document", "figures")
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)

stopifnot(file.exists(input_path))
df <- read.csv(input_path, stringsAsFactors = FALSE)

# 대륙별 색상 팔레트 (일관성 유지)
continents <- sort(unique(df$continent))
palette_cols <- c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00")
col_map <- setNames(palette_cols[seq_along(continents)], continents)

save_plot <- function(name, expr, width = 900, height = 600) {
  path <- file.path(fig_dir, name)
  png(path, width = width, height = height, res = 110)
  on.exit(dev.off())
  eval.parent(substitute(expr))
  cat(sprintf("  [저장] %s\n", path))
}

cat("================ Gapminder EDA ================\n")
cat(sprintf("관측치: %d행, 국가: %d개, 연도: %d~%d\n\n",
            nrow(df), length(unique(df$country)),
            min(df$year), max(df$year)))

# ---- 1. 변수별 기술통계 ---------------------------------------------------
cat("---- 1. 수치형 변수 기술통계 ----\n")
num_cols <- c("lifeExp", "pop", "gdpPercap")
desc <- data.frame(
  변수   = num_cols,
  평균   = sapply(df[num_cols], mean),
  표준편차 = sapply(df[num_cols], sd),
  최소   = sapply(df[num_cols], min),
  중앙값 = sapply(df[num_cols], median),
  최대   = sapply(df[num_cols], max),
  row.names = NULL
)
print(desc, digits = 4)

# ---- 2. 대륙별 요약 (최신 연도 2007) --------------------------------------
latest <- max(df$year)
d2007 <- df[df$year == latest, ]
cat(sprintf("\n---- 2. 대륙별 요약 (%d년) ----\n", latest))
agg <- aggregate(cbind(lifeExp, gdpPercap, pop) ~ continent, data = d2007,
                 FUN = function(x) round(mean(x), 1))
agg$국가수 <- as.integer(table(d2007$continent)[agg$continent])
print(agg)

# ---- 3. 연도별 전세계 추세 ------------------------------------------------
cat("\n---- 3. 연도별 평균 기대수명 추세 ----\n")
yearly <- aggregate(lifeExp ~ year, data = df, FUN = mean)
yearly$lifeExp <- round(yearly$lifeExp, 2)
print(yearly, row.names = FALSE)

# ---- 4. 상관관계 ----------------------------------------------------------
cat("\n---- 4. 변수 간 상관관계 ----\n")
cat("lifeExp ~ gdpPercap        :", round(cor(df$lifeExp, df$gdpPercap), 3), "\n")
cat("lifeExp ~ log(gdpPercap)   :", round(cor(df$lifeExp, log(df$gdpPercap)), 3), "\n")
cat("lifeExp ~ year             :", round(cor(df$lifeExp, df$year), 3), "\n")

# ---- 5. 극단값 (2007년 기준) ----------------------------------------------
cat(sprintf("\n---- 5. %d년 기대수명 상/하위 5개국 ----\n", latest))
ord <- d2007[order(-d2007$lifeExp), c("country", "continent", "lifeExp", "gdpPercap")]
cat("[상위 5]\n"); print(head(ord, 5), row.names = FALSE)
cat("[하위 5]\n"); print(tail(ord, 5), row.names = FALSE)

# ============================ 시각화 =======================================
cat("\n---- 6. 그래프 저장 ----\n")

# (1) 대륙별 평균 기대수명 추세선
save_plot("01_lifeexp_trend_by_continent.png", {
  trend <- aggregate(lifeExp ~ year + continent, data = df, FUN = mean)
  plot(NA, xlim = range(df$year), ylim = range(trend$lifeExp),
       xlab = "연도", ylab = "평균 기대수명 (세)",
       main = "대륙별 평균 기대수명 추세 (1952-2007)")
  for (cont in continents) {
    sub <- trend[trend$continent == cont, ]
    lines(sub$year, sub$lifeExp, col = col_map[cont], lwd = 2, type = "o", pch = 16)
  }
  legend("bottomright", legend = continents, col = col_map[continents],
         lwd = 2, pch = 16, bty = "n")
})

# (2) GDP vs 기대수명 산점도 (2007, 로그 스케일, 점 크기=인구)
save_plot("02_gdp_vs_lifeexp_2007.png", {
  plot(d2007$gdpPercap, d2007$lifeExp, log = "x",
       col = col_map[d2007$continent], pch = 19,
       cex = sqrt(d2007$pop) / 25000,
       xlab = "1인당 GDP (로그 스케일)", ylab = "기대수명 (세)",
       main = sprintf("GDP vs 기대수명 (%d, 점 크기=인구)", latest))
  legend("bottomright", legend = continents, col = col_map[continents],
         pch = 19, bty = "n")
})

# (3) 대륙별 기대수명 분포 (박스플롯, 2007)
save_plot("03_lifeexp_boxplot_2007.png", {
  boxplot(lifeExp ~ continent, data = d2007, col = col_map[continents],
          xlab = "대륙", ylab = "기대수명 (세)",
          main = sprintf("대륙별 기대수명 분포 (%d)", latest))
})

# (4) 1인당 GDP 분포 (히스토그램, 로그)
save_plot("04_gdp_histogram.png", {
  hist(log10(df$gdpPercap), breaks = 30, col = "#377EB8",
       xlab = "log10(1인당 GDP)", ylab = "빈도",
       main = "1인당 GDP 분포 (전체 연도, 로그)")
})

cat("\n================ EDA 완료 ================\n")
cat(sprintf("그래프 4종 저장 위치: %s\n", fig_dir))
