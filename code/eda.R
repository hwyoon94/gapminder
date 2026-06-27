# eda.R
# Gapminder 탐색적 데이터 분석 (EDA) — 보강판
# 사용법: 프로젝트 루트에서  Rscript code/eda.R
#
# 설계 원칙(이전 판의 한계 보완):
#   1. 인구 가중(weighted) 통계를 단순평균과 함께 제시 — "사람" 기준 해석
#   2. 기대수명 '급락' 사건을 명시적으로 탐지 (단조 증가라는 착시 교정)
#   3. 55년간 성장의 승자/패자(특히 더 가난해진 나라) 식별
#   4. 수렴/발산: 국가 간 격차의 시간 변화 측정
#   5. GDP-수명 상관의 시간적 변화 추적
#   6. 회귀 잔차로 소득 대비 과대/과소 성취 국가(이상치) 식별

# ---- 0. 설정 및 헬퍼 ------------------------------------------------------
# 프로젝트 루트 또는 code/ 어디서 실행해도 동작하도록 경로 자동 탐색
root_rel    <- if (file.exists(file.path("data", "gapminder.csv"))) "." else ".."
input_path  <- file.path(root_rel, "data", "gapminder.csv")
# 그림은 소스측 figures/ 에 생성 → _quarto.yml의 resources로 docs/figures에 복사됨
fig_dir     <- file.path(root_rel, "figures")
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)
stopifnot(file.exists(input_path))

df <- read.csv(input_path, stringsAsFactors = FALSE)
df <- df[order(df$country, df$year), ]

continents <- sort(unique(df$continent))
palette_cols <- c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00")
col_map <- setNames(palette_cols[seq_along(continents)], continents)

years    <- sort(unique(df$year))
y_first  <- min(years); y_last <- max(years); span <- y_last - y_first

# 표본 왜도(skewness)
skewness <- function(x) {
  x <- x[!is.na(x)]; n <- length(x); m <- mean(x)
  (sum((x - m)^3) / n) / (sum((x - m)^2) / n)^1.5
}

save_plot <- function(name, expr, width = 1000, height = 650) {
  path <- file.path(fig_dir, name)
  png(path, width = width, height = height, res = 110)
  on.exit(dev.off())
  eval.parent(substitute(expr))
  cat(sprintf("  [저장] %s\n", path))
}

fmt <- function(x, d = 1) formatC(x, format = "f", digits = d, big.mark = ",")

cat("================ Gapminder EDA (보강판) ================\n")
cat(sprintf("관측치 %d행 | 국가 %d개 | %d~%d (%d개 연도)\n\n",
            nrow(df), length(unique(df$country)), y_first, y_last, length(years)))

# ---- 1. 분포 진단: 왜 로그 변환이 필요한가 --------------------------------
cat("---- 1. 분포 진단 (왜도) ----\n")
diag <- data.frame(
  변수 = c("lifeExp", "pop", "gdpPercap", "log(pop)", "log(gdpPercap)"),
  왜도 = c(skewness(df$lifeExp), skewness(df$pop), skewness(df$gdpPercap),
           skewness(log(df$pop)), skewness(log(df$gdpPercap)))
)
print(diag, row.names = FALSE, digits = 3)
cat("해석: pop/gdpPercap은 강한 우측 치우침 → 로그 변환 시 대칭에 근접.\n")
cat("      따라서 이하 분석에서 소득은 log(gdpPercap) 기준으로 다룸.\n")

# ---- 2. 인구 가중 vs 단순평균: 전 세계 기대수명 ----------------------------
cat("\n---- 2. 전 세계 평균 기대수명: 단순평균 vs 인구가중 ----\n")
gw <- data.frame(
  year     = years,
  단순평균 = sapply(years, function(y) mean(df$lifeExp[df$year == y])),
  인구가중 = sapply(years, function(y) {
    s <- df[df$year == y, ]; weighted.mean(s$lifeExp, s$pop)
  })
)
gw$차이 <- gw$인구가중 - gw$단순평균
print(transform(gw,
                단순평균 = round(단순평균, 2),
                인구가중 = round(인구가중, 2),
                차이 = round(차이, 2)), row.names = FALSE)
cat(sprintf("핵심: %d년 인구가중 평균(%.1f세)이 단순평균(%.1f세)보다 %.1f세 낮음.\n",
            y_first, gw$인구가중[1], gw$단순평균[1], gw$단순평균[1]-gw$인구가중[1]))
cat("     → 인구 많은 저소득국(중국·인도)이 초기 세계 평균을 끌어내림.\n")
cat(sprintf("     이후 격차가 줄어 %d년엔 거의 수렴 → 인구대국의 빠른 개선을 시사.\n", y_last))

# ---- 3. 1952 vs 2007 대륙별 변화 -----------------------------------------
cat(sprintf("\n---- 3. 대륙별 변화 (%d → %d) ----\n", y_first, y_last))
d1 <- df[df$year == y_first, ]; d2 <- df[df$year == y_last, ]
chg <- data.frame(continent = continents)
chg$수명_시작 <- sapply(continents, function(c) round(mean(d1$lifeExp[d1$continent==c]),1))
chg$수명_종료 <- sapply(continents, function(c) round(mean(d2$lifeExp[d2$continent==c]),1))
chg$수명_증가 <- chg$수명_종료 - chg$수명_시작
chg$GDP_시작  <- sapply(continents, function(c) round(mean(d1$gdpPercap[d1$continent==c])))
chg$GDP_종료  <- sapply(continents, function(c) round(mean(d2$gdpPercap[d2$continent==c])))
chg$GDP배수   <- round(chg$GDP_종료 / chg$GDP_시작, 1)
print(chg, row.names = FALSE)

# ---- 4. 기대수명 '급락' 사건 탐지 (착시 교정의 핵심) -----------------------
cat("\n---- 4. 기대수명 하락 사건 (연속 5년 구간 기준) ----\n")
df$수명변화 <- ave(df$lifeExp, df$country, FUN = function(x) c(NA, diff(x)))
declines <- df[!is.na(df$수명변화) & df$수명변화 < 0,
               c("country", "continent", "year", "lifeExp", "수명변화")]
declines <- declines[order(declines$수명변화), ]
cat(sprintf("하락 사건 총 %d건 (전체 %d개 구간 중). 가장 심한 10건:\n",
            nrow(declines), sum(!is.na(df$수명변화))))
top_dec <- head(declines, 10)
top_dec$수명변화 <- round(top_dec$수명변화, 2)
top_dec$lifeExp  <- round(top_dec$lifeExp, 1)
print(top_dec, row.names = FALSE)
cat("배경: 르완다(1992-97 학살), 짐바브웨·남아공·여러 아프리카국(HIV/AIDS),\n")
cat("      캄보디아(크메르루주) 등 — '단조 증가' 서사로는 가려지는 사건들.\n")

# ---- 5. 55년 성장의 승자와 패자 ------------------------------------------
cat(sprintf("\n---- 5. %d년간 1인당 GDP 성장 (CAGR) ----\n", span))
g <- merge(d1[, c("country","continent","gdpPercap")],
           d2[, c("country","gdpPercap")], by = "country",
           suffixes = c("_시작","_종료"))
g$CAGR <- (g$gdpPercap_종료 / g$gdpPercap_시작)^(1/span) - 1
g <- g[order(-g$CAGR), ]
fmtg <- function(d) data.frame(
  country = d$country, continent = d$continent,
  GDP_시작 = round(d$gdpPercap_시작), GDP_종료 = round(d$gdpPercap_종료),
  연평균성장 = paste0(round(d$CAGR*100, 1), "%"))
cat("[성장 상위 5]\n"); print(fmtg(head(g,5)), row.names = FALSE)
cat("[성장 하위 5 — 더 가난해진 나라]\n"); print(fmtg(tail(g,5)), row.names = FALSE)
n_poorer <- sum(g$gdpPercap_종료 < g$gdpPercap_시작)
cat(sprintf("주목: %d개국이 1952년보다 2007년에 더 가난함 (대부분 아프리카).\n", n_poorer))

# ---- 6. 수렴 vs 발산: 국가 간 격차의 시간 변화 ----------------------------
cat("\n---- 6. 수렴/발산 (국가 간 분산의 시간 변화) ----\n")
conv <- data.frame(
  year = years,
  수명_표준편차 = sapply(years, function(y) sd(df$lifeExp[df$year==y])),
  수명_최대최소차 = sapply(years, function(y) {
    s <- df$lifeExp[df$year==y]; max(s)-min(s) }),
  로그GDP_표준편차 = sapply(years, function(y) sd(log(df$gdpPercap[df$year==y]))),
  GDP_최고최저배수 = sapply(years, function(y) {
    s <- df$gdpPercap[df$year==y]; max(s)/min(s) })
)
print(transform(conv,
  수명_표준편차 = round(수명_표준편차,2),
  수명_최대최소차 = round(수명_최대최소차,1),
  로그GDP_표준편차 = round(로그GDP_표준편차,3),
  GDP_최고최저배수 = round(GDP_최고최저배수)), row.names = FALSE)
cat("해석: 기대수명 표준편차는 감소 추세 → 건강은 '수렴'(따라잡기).\n")
cat("      반면 소득 격차(GDP 최고/최저 배수)는 확대 → 소득은 '발산'.\n")

# ---- 7. GDP-수명 상관의 시간적 변화 --------------------------------------
cat("\n---- 7. log(GDP)~수명 상관계수의 연도별 변화 ----\n")
cor_by_year <- data.frame(
  year = years,
  상관 = sapply(years, function(y) {
    s <- df[df$year==y, ]; cor(s$lifeExp, log(s$gdpPercap)) })
)
print(transform(cor_by_year, 상관 = round(상관, 3)), row.names = FALSE)
cat(sprintf("전체 풀링 상관: lifeExp~gdpPercap=%.3f, lifeExp~log(gdpPercap)=%.3f\n",
            cor(df$lifeExp, df$gdpPercap), cor(df$lifeExp, log(df$gdpPercap))))

# ---- 8. 소득 대비 과대/과소 성취 국가 (회귀 잔차) -------------------------
cat(sprintf("\n---- 8. %d년 소득 대비 기대수명 이상치 (회귀 잔차) ----\n", y_last))
fit <- lm(lifeExp ~ log(gdpPercap), data = d2)
d2$잔차 <- residuals(fit)
ov <- d2[order(-d2$잔차), c("country","continent","lifeExp","gdpPercap","잔차")]
fmtr <- function(d) data.frame(country=d$country, continent=d$continent,
  lifeExp=round(d$lifeExp,1), gdpPercap=round(d$gdpPercap), 잔차=round(d$잔차,1))
cat(sprintf("회귀식: lifeExp = %.1f + %.2f * log(gdpPercap), R^2=%.3f\n",
            coef(fit)[1], coef(fit)[2], summary(fit)$r.squared))
cat("[소득 대비 기대수명 높음 (과대성취)]\n"); print(fmtr(head(ov,5)), row.names=FALSE)
cat("[소득 대비 기대수명 낮음 (과소성취)]\n"); print(fmtr(tail(ov,5)), row.names=FALSE)
cat("해석: 베트남·쿠바 등은 저소득에도 건강 양호; 적도기니·남아공·보츠와나 등은\n")
cat("      고소득에도 수명 낮음(불평등·자원편중·HIV).\n")

# ============================ 시각화 =======================================
cat("\n---- 9. 그래프 저장 ----\n")

# (1) 인구가중 vs 단순평균 세계 기대수명
save_plot("01_weighted_vs_simple_lifeexp.png", {
  plot(gw$year, gw$단순평균, type="o", pch=16, lwd=2, col="#377EB8",
       ylim=range(gw$단순평균, gw$인구가중),
       xlab="연도", ylab="세계 평균 기대수명 (세)",
       main="세계 기대수명: 단순평균 vs 인구가중평균")
  lines(gw$year, gw$인구가중, type="o", pch=17, lwd=2, col="#E41A1C")
  legend("bottomright", c("단순평균(국가당 1표)","인구가중(사람당 1표)"),
         col=c("#377EB8","#E41A1C"), pch=c(16,17), lwd=2, bty="n")
})

# (2) GDP vs 수명 회귀 + 이상치 라벨 (2007)
save_plot("02_gdp_lifeexp_regression_2007.png", {
  plot(d2$gdpPercap, d2$lifeExp, log="x", col=col_map[d2$continent], pch=19,
       cex=sqrt(d2$pop)/25000,
       xlab="1인당 GDP (로그)", ylab="기대수명 (세)",
       main=sprintf("%d: GDP-수명 회귀선과 이상치", y_last))
  xseq <- seq(min(d2$gdpPercap), max(d2$gdpPercap), length.out=200)
  lines(xseq, predict(fit, newdata=data.frame(gdpPercap=xseq)), lwd=2, lty=2)
  lab <- rbind(head(ov,3), tail(ov,3))
  text(lab$gdpPercap, lab$lifeExp, lab$country, cex=0.7, pos=3)
  legend("bottomright", legend=continents, col=col_map[continents], pch=19, bty="n")
})

# (3) 기대수명 급락 사건: 대표 국가 강조
save_plot("03_lifeexp_reversals.png", {
  highlight <- c("Rwanda","Zimbabwe","South Africa","Cambodia","Botswana")
  highlight <- intersect(highlight, df$country)
  plot(NA, xlim=range(years), ylim=range(df$lifeExp),
       xlab="연도", ylab="기대수명 (세)",
       main="기대수명 급락 사건 (회색=전체 국가)")
  for (c in unique(df$country)) {
    s <- df[df$country==c, ]; lines(s$year, s$lifeExp, col="grey85")
  }
  hcols <- palette_cols[seq_along(highlight)]
  for (i in seq_along(highlight)) {
    s <- df[df$country==highlight[i], ]
    lines(s$year, s$lifeExp, col=hcols[i], lwd=2.5, type="o", pch=16)
  }
  legend("bottomright", legend=highlight, col=hcols, lwd=2.5, pch=16, bty="n")
})

# (4) 수렴/발산: 수명 표준편차 vs 소득 격차
save_plot("04_convergence_divergence.png", {
  par(mar=c(5,4,4,5))
  plot(conv$year, conv$수명_표준편차, type="o", pch=16, lwd=2, col="#4DAF4A",
       xlab="연도", ylab="기대수명 국가간 표준편차 (세)",
       main="건강은 수렴, 소득은 발산")
  par(new=TRUE)
  plot(conv$year, conv$GDP_최고최저배수, type="o", pch=17, lwd=2, col="#984EA3",
       axes=FALSE, xlab="", ylab="")
  axis(4); mtext("GDP 최고/최저 배수", side=4, line=3)
  legend("topright", c("수명 표준편차(좌)","GDP 최고/최저 배수(우)"),
         col=c("#4DAF4A","#984EA3"), pch=c(16,17), lwd=2, bty="n")
})

# (5) 55년 1인당 GDP 성장률 분포 (승자/패자)
save_plot("05_gdp_growth_distribution.png", {
  g2 <- g[order(g$CAGR), ]
  cols <- ifelse(g2$CAGR < 0, "#E41A1C", col_map[g2$continent])
  barplot(g2$CAGR*100, col=cols, border=NA,
          xlab="국가 (성장률 오름차순)", ylab="연평균 GDP 성장률 (%)",
          main=sprintf("%d-%d 1인당 GDP 성장률: 빨강=마이너스 성장", y_first, y_last))
  abline(h=0, lwd=1)
})

# (6) GDP-수명 상관의 시간 변화
save_plot("06_correlation_over_time.png", {
  plot(cor_by_year$year, cor_by_year$상관, type="o", pch=16, lwd=2, col="#377EB8",
       ylim=c(0,1), xlab="연도", ylab="상관계수 r",
       main="log(GDP)와 기대수명의 상관 변화")
  grid()
})

cat("\n================ EDA 완료 ================\n")
cat(sprintf("그래프 6종 저장: %s\n", fig_dir))
