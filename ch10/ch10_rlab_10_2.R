# ==============================================================================
# 『계량 인과추론』 제10장 [R Lab 10.2](보조 웹) 국소 무작위화 추론과 검정력:
#                                       Head Start 자료로 다시 보기
# ------------------------------------------------------------------------------
# 실습 단계
#   ① [R Lab 10.1]과 같은 자료를 불러온다
#   ② 배정 전 공변량이 균형을 이루는 문턱 주변의 창(window)을 고른다(rdwinselect)
#   ③ 고른 창 안을 무작위 실험으로 보고 무작위화 추론을 한다(rdrandinf)
#   ④ 같은 자료 구조에서 일정한 크기의 효과를 찾아낼 검정력을 계산한다(rdpower)
# 자료: [R Lab 10.1]과 같다(공개 자료). 무작위화 추론의 p값은 순열 반복에 따라
#       조금 달라질 수 있어 set.seed()로 고정했다.
# 본문에는 코드를 싣지 않았다. 실행 출력은 ch10_rlab_10_2_output.txt와 대조한다.
# ==============================================================================

# ---- 0. 패키지 설치와 불러오기 ----------------------------------------------
pkgs <- c("rdrobust", "rdlocrand", "rdpower")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")  # 없으면 설치
}
suppressPackageStartupMessages(library(rdrobust))   # rdpower가 내부에서 사용
suppressPackageStartupMessages(library(rdlocrand))  # 창 선택과 무작위화 추론
suppressPackageStartupMessages(library(rdpower))    # RD 검정력 계산
set.seed(2026)

# ---- 1. 자료 -----------------------------------------------------------------
url <- "https://raw.githubusercontent.com/rdpackages-replication/CTV_2017_JPAM/master/headstart.csv"
if (!file.exists("headstart.csv")) download.file(url, "headstart.csv", mode = "wb")
d <- read.csv("headstart.csv")
cutoff <- 59.1984
Y <- d$mort_age59_related_postHS
R <- d$povrate60 - cutoff

# ---- 2. 창 선택: 공변량이 균형을 이루는 가장 넓은 창 ------------------------
# 사업 전 사망률과 1960년 인구조사 공변량이 문턱 양쪽에서 같은 분포인지
# 창을 넓혀 가며 검정하고, 최소 p값이 0.2 아래로 떨어지기 직전의 창을 고른다.
X <- cbind(d$mort_age59_related_preHS, d$census1960_pop, d$census1960_pctsch1417,
           d$census1960_pctsch534, d$census1960_pctsch25plus, d$census1960_pop1417,
           d$census1960_pop534, d$census1960_pop25plus, d$census1960_pcturban,
           d$census1960_pctblack)
ws <- rdwinselect(R, X, reps = 1000, statistic = "ksmirnov",
                  wmin = 0.3, wstep = 0.2, level = 0.2, nwin = 10, quietly = TRUE)
cat("[창 선택] 창 너비별 공변량 균형 검정의 최소 p값(KS 통계량)\n")
res <- ws$results
for (j in seq_len(nrow(res))) {
  cat(sprintf("  창 ±%.1f  최소 p값 %.3f  군 수(왼쪽 | 오른쪽) %d | %d\n",
              res[j, "w_right"], res[j, "p-value"], res[j, "Obs<c"], res[j, "Obs>=c"]))
}
cat("  rdwinselect의 자동 권고 창: ±", ws$w_right, "\n")
cat("  p값이 단조롭지 않으므로 Cattaneo 외(2017)는 p값이 0.2 아래에 머물기 시작하기 직전인 ±1.1을 골랐다.\n\n")

# ---- 3. 창 안의 무작위화 추론 -------------------------------------------------
cat("[무작위화 추론] 창 ±1.1 안을 무작위 실험으로 보고 평균 차이를 검정\n")
ri <- rdrandinf(Y, R, wl = -1.1, wr = 1.1, reps = 1000, quietly = TRUE)
cat(sprintf("  창 안의 군: %d | %d, 평균 차이(처치 − 비교): %.3f, 무작위화 p값: %.3f\n\n",
            ri$sumstats[2, 1], ri$sumstats[2, 2], ri$obs.stat, ri$p.value))

# ---- 4. 검정력 ---------------------------------------------------------------
cat("[검정력] 효과가 10만 명당 −1명, −2명, −3명일 때 5% 유의수준의 검정력(rdpower, 강건 추론)\n")
for (tau in c(-1, -2, -3)) {
  pw <- rdpower(data = cbind(Y, R), cutoff = 0, tau = tau)
  cat(sprintf("  tau = %d  →  검정력 %.3f\n", tau, pw$power.rbc))
}

cat("\n[실행 환경]", R.version.string, "| rdlocrand", as.character(packageVersion("rdlocrand")),
    "| rdpower", as.character(packageVersion("rdpower")), "\n")
