# =====================================================================
# 『계량 인과추론』 제11장 [R Lab 11.1]
# 산재보험 주당 급여의 상한 인상은 급여 수급 기간을 늘렸는가: 2×2 이중차분과 회귀
#
# 실습 단계
#   ① 켄터키 자료로 집단(고소득·저소득) × 시기(인상 전·후) 평균표를 만들고
#      2×2 이중차분을 손으로 계산한다.
#   ② 같은 값을 상호작용 회귀로 추정하고, 이분산에 강건한 표준오차와
#      개인·상해 특성을 넣은 회귀를 함께 본다.
#   ③ 회귀의 기본 가정(다중공선성, 이분산)을 점검하고,
#      미시간 자료로 같은 추정을 되풀이한다.
#
# 자료: wooldridge 패키지에 들어 있는 injury 자료(Meyer, Viscusi, &
#       Durbin, 1995의 자료를 패키지 저자가 정리). 실제 관측 자료다.
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch11_rlab_11_1_output.txt와 대조).
# =====================================================================

# ---- 0. 패키지 준비: 없으면 설치하고 불러온다 ----
pkgs <- c("wooldridge", "sandwich", "lmtest", "car")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
}
library(wooldridge)   # injury 자료
library(sandwich)     # 강건 표준오차(분산 추정)
library(lmtest)       # coeftest(), bptest()
library(car)          # vif()

data("injury")        # 7,150명의 산재 근로자 자료

# 소수점 셋째 자리로 보기 좋게 출력하는 작은 함수
f3 <- function(x) formatC(x, format = "f", digits = 3)

# ---- ① 켄터키 자료의 2×2 평균표 ----
ky <- subset(injury, ky == 1)          # 켄터키 근로자만 남긴다
cat("[자료] 켄터키 관측치:", nrow(ky),
    "| 미시간 관측치:", sum(injury$mi == 1), "\n\n")

# 집단(highearn: 1=고소득) × 시기(afchnge: 1=인상 후)별 평균
cell <- function(d, h, a, v) mean(d[d$highearn == h & d$afchnge == a, v])
n    <- function(d, h, a) sum(d$highearn == h & d$afchnge == a)

cat("[주당 산재보험 급여액(실질)] 집단·시기별 평균(1982년 달러)\n")
for (h in 1:0) {
  cat(sprintf("  %s: 인상 전 %.1f | 인상 후 %.1f\n",
              ifelse(h == 1, "고소득", "저소득"),
              cell(ky, h, 0, "benefit"), cell(ky, h, 1, "benefit")))
}

cat("\n[2×2 표] 로그 급여 수급 기간(ldurat)의 평균과 관측치 수\n")
m <- matrix(NA, 2, 2)
for (h in 1:0) for (a in 0:1) m[2 - h, a + 1] <- cell(ky, h, a, "ldurat")
for (h in 1:0) {
  cat(sprintf("  %s: 인상 전 %s (n=%d) | 인상 후 %s (n=%d) | 변화 %s\n",
              ifelse(h == 1, "고소득", "저소득"),
              f3(m[2 - h, 1]), n(ky, h, 0), f3(m[2 - h, 2]), n(ky, h, 1),
              f3(m[2 - h, 2] - m[2 - h, 1])))
}
did_hand <- (m[1, 2] - m[1, 1]) - (m[2, 2] - m[2, 1])
cat("  이중차분(고소득 변화 - 저소득 변화):", f3(did_hand), "\n")
cat("  참고: 고소득 집단의 전후 비교만 하면", f3(m[1, 2] - m[1, 1]),
    "| 인상 후 두 집단의 단순 비교만 하면", f3(m[1, 2] - m[2, 2]), "\n\n")

# ---- ② 같은 값을 회귀로 추정 ----
# afhigh = afchnge × highearn 이 이중차분 계수다
r1 <- lm(ldurat ~ afchnge + highearn + afhigh, data = ky)
ct1 <- coeftest(r1, vcov = vcovHC(r1, type = "HC1"))   # 이분산에 강건한 SE

# 관찰된 개인·상해 특성(성별, 혼인, 연령, 입원 여부, 산업, 부상 유형)을 넣은 회귀
# (입원 여부·부상 유형은 사고 뒤에 기록되므로 엄밀한 처치 전 변수는 아닐 수 있다)
r2 <- lm(ldurat ~ afchnge + highearn + afhigh + male + married + lage +
           hosp + factor(indust) + factor(injtype), data = ky)
ct2 <- coeftest(r2, vcov = vcovHC(r2, type = "HC1"))

show <- function(lab, ct, r) {
  b <- ct["afhigh", ]
  cat(sprintf("  %s: DiD 계수 %s | 강건 SE %s | p = %s | 95%% CI [%s, %s] | R2 = %s\n",
              lab, f3(b[1]), f3(b[2]), f3(b[4]),
              f3(b[1] - 1.96 * b[2]), f3(b[1] + 1.96 * b[2]),
              f3(summary(r)$r.squared)))
}
cat("[회귀] 종속변수 ldurat, 켄터키, 이분산 강건 표준오차(HC1)\n")
show("(1) 기본 2×2 회귀(주효과·상호작용)", ct1, r1)
show("(2) 개인·상해 특성 추가", ct2, r2)
cat("  (1)의 계수: afchnge", f3(coef(r1)["afchnge"]),
    "| highearn", f3(coef(r1)["highearn"]), "| 절편", f3(coef(r1)[1]), "\n\n")

# ---- ③ 기본 가정 점검과 미시간 자료 ----
cat("[가정 점검] 모형 (2)\n")
v <- vif(r2)                                       # 일반화 VIF(GVIF)
gv <- if (is.matrix(v)) v[, "GVIF^(1/(2*Df))"]^2 else v
cat("  최대 VIF(일반화, 자유도 보정):", f3(max(gv)),
    "| afhigh의 VIF:", f3(gv["afhigh"]), "\n")
bp <- bptest(r2)                                   # Breusch-Pagan 이분산 검정
cat("  Breusch-Pagan 검정: BP =", f3(bp$statistic), ", p =",
    formatC(bp$p.value, format = "g", digits = 3), "\n")
cat("  보통 SE와 강건 SE(모형 1의 DiD 계수):",
    f3(summary(r1)$coef["afhigh", 2]), "vs", f3(ct1["afhigh", 2]), "\n\n")

mi <- subset(injury, mi == 1)
r3 <- lm(ldurat ~ afchnge + highearn + afhigh, data = mi)
ct3 <- coeftest(r3, vcov = vcovHC(r3, type = "HC1"))
cat("[미시간] 같은 기본 2×2 회귀\n")
show("(3) 미시간", ct3, r3)

cat("\n실행 환경:", R.version.string, "| wooldridge", as.character(packageVersion("wooldridge")),
    "| sandwich", as.character(packageVersion("sandwich")),
    "| lmtest", as.character(packageVersion("lmtest")),
    "| car", as.character(packageVersion("car")), "\n")
