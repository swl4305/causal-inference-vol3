# =====================================================================
# 『계량 인과추론』 제11장 [R Lab 11.1] 보조 웹 추가 실습
# 같은 자료, 다른 척도: 급여 수급 기간을 로그로 볼 때와 주(週) 단위로 볼 때
#
# 본문 [R Lab 11.1]의 ‘생각해 볼 것’과 [주의 12.1]을 실제 자료로 확인한다.
#   ① 켄터키 자료로 급여 수급 기간(durat, 주)의 2×2 평균표를 만든다.
#   ② 수준(주)과 로그의 이중차분을 나란히 계산한다.
#   ③ 수준의 이중차분을 회귀로 추정한다(이분산 강건 표준오차).
# 자료: wooldridge 패키지의 injury 자료(Meyer, Viscusi, & Durbin, 1995).
# =====================================================================

# ---- 0. 패키지 준비 ----
pkgs <- c("wooldridge", "sandwich", "lmtest")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
}
library(wooldridge)   # injury 자료
library(sandwich)     # 강건 표준오차
library(lmtest)       # coeftest()

data("injury")
ky <- subset(injury, ky == 1)                 # 켄터키 근로자만
f2 <- function(x) formatC(x, format = "f", digits = 2)
f3 <- function(x) formatC(x, format = "f", digits = 3)

# ---- ① 수준(주)의 2×2 평균표 ----
cell <- function(h, a, v) mean(ky[ky$highearn == h & ky$afchnge == a, v])
cat("[2×2 표] 급여 수급 기간(durat, 주)의 평균\n")
for (h in 1:0) {
  b <- cell(h, 0, "durat"); a <- cell(h, 1, "durat")
  cat(sprintf("  %s: 인상 전 %s | 인상 후 %s | 변화 %s (%s%%)\n",
              ifelse(h == 1, "고소득", "저소득"), f2(b), f2(a), f2(a - b),
              f2(100 * (a / b - 1))))
}

# ---- ② 수준과 로그의 이중차분 비교 ----
did_lev <- (cell(1, 1, "durat") - cell(1, 0, "durat")) -
           (cell(0, 1, "durat") - cell(0, 0, "durat"))
did_log <- (cell(1, 1, "ldurat") - cell(1, 0, "ldurat")) -
           (cell(0, 1, "ldurat") - cell(0, 0, "ldurat"))
cat("\n[이중차분] 수준(주):", f2(did_lev), "| 로그:", f3(did_log), "\n")
cat("  수준의 이중차분 ÷ 고소득자 인상 전 평균:",
    f3(did_lev / cell(1, 0, "durat")), "\n")
cat("  (참고) 평균은 소수의 매우 긴 수급 기간에 끌려간다. 중앙값(주):",
    "고소득 인상 전", median(ky$durat[ky$highearn == 1 & ky$afchnge == 0]),
    "| 인상 후", median(ky$durat[ky$highearn == 1 & ky$afchnge == 1]),
    "| 저소득 인상 전", median(ky$durat[ky$highearn == 0 & ky$afchnge == 0]),
    "| 인상 후", median(ky$durat[ky$highearn == 0 & ky$afchnge == 1]), "\n")

# ---- ③ 수준의 이중차분을 회귀로 ----
r <- lm(durat ~ afchnge + highearn + afhigh, data = ky)
ct <- coeftest(r, vcov = vcovHC(r, type = "HC1"))
b <- ct["afhigh", ]
cat(sprintf("\n[회귀] 종속변수 durat(주): DiD 계수 %s | 강건 SE %s | p = %s | 95%% CI [%s, %s]\n",
            f2(b[1]), f2(b[2]), f3(b[4]), f2(b[1] - 1.96 * b[2]), f2(b[1] + 1.96 * b[2])))

cat("\n실행 환경:", R.version.string, "| wooldridge", as.character(packageVersion("wooldridge")),
    "| sandwich", as.character(packageVersion("sandwich")),
    "| lmtest", as.character(packageVersion("lmtest")), "\n")
