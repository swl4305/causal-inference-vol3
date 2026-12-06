# ==============================================================
# 『계량 인과추론』 제3장 R Lab 3.1
# 뒷문 기준을 가상 자료로 확인하기: 무엇을 통제하면 참값에 가까워지는가
# --------------------------------------------------------------
# 실습 단계
#  ① 그림 3-1의 인과 그래프(가구 여건 → 장학금, 가구 여건 → 시험점수,
#     장학금 → 재학 → 시험점수, 능력 → 재학, 능력 → 시험점수)에
#     시험점수에만 영향을 주는 교사 수준(P)과 장학금에만 영향을 주는
#     학교 규모(Z)를 더해 가상 자료를 만들고, 장학금 효과의 참값을 계산한다.
#  ② 통제 변수 조합을 다섯 가지로 바꾸어 회귀한 뒤 참값과 비교한다.
#  ③ 그래프가 자료에 남기는 검정 가능한 함의(가구 여건과 재학은
#     장학금을 조건으로 독립)를 확인하고, VIF·Breusch–Pagan 검정·
#     강건 표준오차로 회귀의 기본 가정을 점검한다.
# 자료의 성격: 가상 자료(set.seed로 결과 고정). 실제 캄보디아 자료가 아니다.
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch03_rlab_3_1_output.txt와 대조).
# ==============================================================

# --- 0. 패키지 준비: 없으면 설치하고 불러온다 -------------------
for (p in c("car", "lmtest", "sandwich")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")  # 없을 때만 설치
}
suppressPackageStartupMessages({
  library(car)       # VIF(분산팽창계수) 계산
  library(lmtest)    # Breusch–Pagan 검정, 계수 검정
  library(sandwich)  # 이분산에 강건한 표준오차(HC1)
})

set.seed(2026)     # 난수를 고정해 누가 실행해도 같은 결과가 나오게 한다
n <- 20000         # 가상 학생 수

# --- ① 인과 그래프대로 가상 자료 만들기 -------------------------
X <- rnorm(n)                    # 가구 여건(클수록 여유 있음)
U <- rnorm(n)                    # 능력(실제 연구에서는 관찰되지 않는 변수)
P <- rnorm(n)                    # 교사 수준: 시험점수에만 영향을 준다고 가정
Z <- rbinom(n, 1, 0.5)           # 학교 규모(대규모=1): 장학금 받을 확률에만 영향

# 장학금(D): 가구 여건이 어려울수록, 대규모 학교일수록 받을 확률이 높다
pD <- plogis(-1.5 - 1.0 * X + 3.0 * Z)
D  <- rbinom(n, 1, pD)

# 재학(S): 장학금을 받거나 능력이 높으면 학교에 남을 확률이 높다
# 같은 학생이 장학금을 받았을 때(S1)와 받지 않았을 때(S0)를 함께 만든다
eS <- rlogis(n)
S1 <- as.integer(-0.3 + 1.5 * 1 + 1.0 * U + eS > 0)
S0 <- as.integer(-0.3 + 1.5 * 0 + 1.0 * U + eS > 0)
S  <- ifelse(D == 1, S1, S0)     # 실제로 관찰되는 재학

# 시험점수(Y): 재학, 가구 여건, 능력, 교사 수준이 영향을 준다(장학금의 직접 효과는 없음)
eY <- rnorm(n)
Y1 <- 2.0 * S1 + 0.5 * X + 1.0 * U + 2.0 * P + eY   # 장학금을 받았을 때의 점수
Y0 <- 2.0 * S0 + 0.5 * X + 1.0 * U + 2.0 * P + eY   # 받지 않았을 때의 점수
Y  <- ifelse(D == 1, Y1, Y0)                        # 실제로 관찰되는 점수

dat <- data.frame(Y, D, X, S, P, Z)
true_ATE <- mean(Y1 - Y0)        # 잠재적 결과로 계산한 참값(평균처치효과)
cat("[① 가상 자료] 학생 수 =", n, " 장학금 수혜 비율 =", round(mean(D), 3), "\n")
cat("장학금 효과의 참값(ATE) =", round(true_ATE, 3), "\n\n")

# --- ② 통제 변수 조합에 따른 추정치 비교 -------------------------
models <- list(
  "(1) none"  = Y ~ D,           # 통제 없음
  "(2) X"     = Y ~ D + X,       # 뒷문 기준을 만족하는 조정집합
  "(3) X+S"   = Y ~ D + X + S,   # 재학(매개변수이자 충돌자)까지 통제
  "(4) X+P"   = Y ~ D + X + P,   # 결과의 원인(교사 수준)을 더함
  "(5) X+Z"   = Y ~ D + X + Z    # 처치의 원인(학교 규모)을 더함
)
res <- t(sapply(models, function(f) {
  m  <- lm(f, data = dat)                               # 최소제곱 회귀
  se <- sqrt(diag(vcovHC(m, type = "HC1")))["D"]        # 강건 표준오차
  c(estimate = unname(coef(m)["D"]), robust_se = unname(se),
    diff_from_true = unname(coef(m)["D"] - true_ATE))      # 참값과의 차이
}))
cat("[② 통제 조합별 장학금 계수]\n")
print(round(res, 3))
cat("\n")

# --- ③ 검정 가능한 함의와 기본 가정 점검 ------------------------
# 그림 3-1이 맞다면 장학금(D)을 조건으로 가구 여건(X)과 재학(S)은 독립이다
imp <- lm(S ~ D + X, data = dat)
cat("[③-1 검정 가능한 함의: S ~ D + X 에서 X의 계수]\n")
print(round(coeftest(imp, vcov = vcovHC(imp, type = "HC1"))["X", ], 4))
cat("\n")

m4 <- lm(Y ~ D + X + P, data = dat)                  # 모형 (4)로 가정 점검
cat("[③-2 모형 (4)의 VIF]\n"); print(round(vif(m4), 3))
cat("\n[③-3 Breusch–Pagan 검정]\n"); print(bptest(m4))
cat("[③-4 장학금 계수: 보통 표준오차 대 HC1 강건 표준오차]\n")
cat("보통 SE =", round(summary(m4)$coefficients["D", "Std. Error"], 4),
    " HC1 SE =", round(sqrt(vcovHC(m4, type = "HC1")["D", "D"]), 4), "\n")

cat("\n[실행 환경]", R.version.string,
    "| car", as.character(packageVersion("car")),
    "| lmtest", as.character(packageVersion("lmtest")),
    "| sandwich", as.character(packageVersion("sandwich")), "\n")
