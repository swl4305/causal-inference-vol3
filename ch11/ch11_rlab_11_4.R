# =====================================================================
# 『계량 인과추론』 제11장 [R Lab 11.4]
# 사건연구 그림과 민감도 분석: 최저임금 인상과 10대 고용
#
# 실습 단계
#   ① did 패키지의 mpdta 자료(미국 카운티 500곳, 2003–2007년)의 시차 도입
#      구조를 확인하고, TWFE 계수와 Goodman-Bacon 분해를 본다.
#   ② Callaway–Sant'Anna 집단-시점 ATT를 구해 전체 ATT와 사건연구(상대시점별
#      효과)로 모은다. 비교집단은 끝내 최저임금을 올리지 않은 카운티다.
#   ③ HonestDiD로 평행추세 위반에 대한 민감도 분석을 한다. 처치 후 위반의 크기가
#      처치 전 최대 위반의 Mbar배를 넘지 않는다고 할 때, 사건시간 0~3의 집계 효과를
#      같은 비중으로 평균한 값의 신뢰구간을 구한다.
#
# 자료: did 패키지의 mpdta(Callaway & Sant'Anna, 2021의 자료에서 뽑은 카운티 500곳,
#       2003–2007년 부분 표본). 로그 10대 고용(lemp)과 카운티가 속한 주가 최저임금을
#       처음 올린 연도(first.treat, 끝내 올리지 않았으면 0).
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch11_rlab_11_4_output.txt와 대조).
# =====================================================================

# ---- 0. 패키지 준비 ----
pkgs <- c("did", "fixest", "bacondecomp", "HonestDiD")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
}
suppressPackageStartupMessages({
  library(did)          # Callaway–Sant'Anna, mpdta 자료
  library(fixest)       # TWFE 회귀
  library(bacondecomp)  # Goodman-Bacon 분해
  library(HonestDiD)    # Rambachan–Roth 민감도 분석
})
f3 <- function(x) formatC(x, format = "f", digits = 3)
data(mpdta)

# ---- ① 자료 구조, TWFE, 분해 ----
first <- mpdta[mpdta$year == 2003, ]
cat("[자료] 카운티", nrow(first), "곳 × 연도 2003–2007 =", nrow(mpdta), "관측치\n")
tab <- table(first$first.treat)
cat("  코호트(처음 인상한 연도): 2004년", tab["2004"], "곳 | 2006년", tab["2006"],
    "곳 | 2007년", tab["2007"], "곳 | 끝내 인상 안 함", tab["0"], "곳\n\n")

mpdta$D <- as.integer(mpdta$first.treat > 0 & mpdta$year >= mpdta$first.treat)
twfe <- feols(lemp ~ D | countyreal + year, data = mpdta, cluster = ~ countyreal)
cat("[TWFE] lemp ~ D | 카운티 + 연도 고정효과, 카운티 군집 표준오차\n")
cat("  계수", f3(coef(twfe)["D"]), "| SE", f3(se(twfe)["D"]), "\n")

bd <- bacon(lemp ~ D, data = mpdta, id_var = "countyreal", time_var = "year", quietly = TRUE)
lab <- c("Treated vs Untreated"     = "처치 vs 끝내 미처치     ",
         "Earlier vs Later Treated" = "먼저 처치 vs 아직 미처치",
         "Later vs Earlier Treated" = "나중 처치 vs 이미 처치  ")
for (ty in names(lab)) {
  s <- bd[bd$type == ty, ]
  cat(sprintf("  분해: %s 가중치 합 %s | 가중 평균 추정치 %s\n", lab[ty],
              f3(sum(s$weight)), f3(sum(s$weight * s$estimate) / sum(s$weight))))
}
cat("\n")

# ---- ② Callaway–Sant'Anna ----
set.seed(1)   # 승수 부트스트랩 표준오차를 고정
cs <- att_gt(yname = "lemp", tname = "year", idname = "countyreal", gname = "first.treat",
             data = mpdta, control_group = "nevertreated", base_period = "universal",
             print_details = FALSE)
simple <- aggte(cs, type = "simple")
cat("[CS 전체 ATT] 추정치", f3(simple$overall.att), "| SE", f3(simple$overall.se),
    "| 95% CI [", f3(simple$overall.att - 1.96 * simple$overall.se), ",",
    f3(simple$overall.att + 1.96 * simple$overall.se), "]\n")

es <- aggte(cs, type = "dynamic")
cat("[CS 사건연구] 상대시점 e(인상 연도 = 0)별 효과, 95% 점별 신뢰구간\n")
for (k in seq_along(es$egt)) {
  e <- es$egt[k]
  if (e == -1) { cat("  e = -1: 0(기준 시점)\n"); next }
  cat(sprintf("  e = %2d: %s [%s, %s]\n", e, f3(es$att.egt[k]),
              f3(es$att.egt[k] - 1.96 * es$se.egt[k]), f3(es$att.egt[k] + 1.96 * es$se.egt[k])))
}
cat("\n")

# ---- ③ HonestDiD 민감도 분석 ----
# 사건연구 계수와 공분산 행렬(영향함수로 계산)에서 기준 시점(e = -1)을 뺀다
keep  <- es$egt != -1
beta  <- es$att.egt[keep]
inf   <- es$inf.function$dynamic.inf.func.e[, keep]
n     <- nrow(inf)
sigma <- t(inf) %*% inf / n^2
npre  <- sum(es$egt[keep] < 0)       # 처치 전 계수 3개(e = -4, -3, -2)
npost <- sum(es$egt[keep] >= 0)      # 처치 후 계수 4개(e = 0, 1, 2, 3)

l_vec <- rep(1 / npost, npost)        # 관심 대상: 사건시간 0~3 집계 효과의 단순 평균(같은 지역들을 4년간 따라간 평균이 아님)
orig  <- constructOriginalCS(betahat = beta, sigma = sigma, numPrePeriods = npre,
                             numPostPeriods = npost, l_vec = l_vec)
rm    <- createSensitivityResults_relativeMagnitudes(
           betahat = beta, sigma = sigma, numPrePeriods = npre, numPostPeriods = npost,
           Mbarvec = c(0.25, 0.5, 0.75, 1, 1.5, 2), l_vec = l_vec)

cat("[민감도 분석] 사건시간 0~3 효과의 단순 평균에 대한 95% 신뢰구간, 상대 크기 제약\n")
cat("  평행추세 가정(원래 신뢰구간): [", f3(orig$lb), ",", f3(orig$ub), "]\n")
for (k in seq_len(nrow(rm))) {
  cat(sprintf("  Mbar = %.2f: [%s, %s]%s\n", rm$Mbar[k], f3(rm$lb[k]), f3(rm$ub[k]),
              ifelse(rm$lb[k] <= 0 & rm$ub[k] >= 0, "  ← 0을 포함", "")))
}
cat("  (Mbar = 1: 처치 후 위반이 처치 전에 관찰된 최대 위반만큼 클 수 있다고 허용)\n\n")

cat("실행 환경:", R.version.string, "| did", as.character(packageVersion("did")),
    "| fixest", as.character(packageVersion("fixest")),
    "| bacondecomp", as.character(packageVersion("bacondecomp")),
    "| HonestDiD", as.character(packageVersion("HonestDiD")), "\n")
