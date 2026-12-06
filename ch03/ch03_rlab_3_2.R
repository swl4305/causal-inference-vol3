# ==============================================================
# 『계량 인과추론』 제3장 R Lab 3.2
# 교실 시험은 왜 장학금의 효과를 가리는가: 충돌자 재학을 통제할 때의 편의
# --------------------------------------------------------------
# 실습 단계
#  ① 여는 사례의 구조(가구 여건 → 장학금, 가구 여건 → 시험점수,
#     장학금 → 재학 ← 능력 → 시험점수, 재학 → 시험점수)로 가상 자료를 만든다.
#     장학금은 원래라면 그만두었을 학생을 학교에 남게 하고, 학교에서
#     배우는 몫은 능력이 일정 수준 이상인 학생에게 크다고 가정한다.
#     각 학생의 두 잠재적 결과로 장학금 효과의 참값을 계산한다.
#  ② 세 가지 분석을 비교한다. (가) 가정 시험: 재학 여부와 상관없이 전원의
#     점수를 비교, (나) 교실 시험: 재학생만 비교, (다) 전원의 점수를 쓰되
#     회귀식에 재학을 넣어 통제.
#  ③ 편의가 생기는 이유(재학생 안에서 장학금과 능력의 연관)를 확인하고,
#     VIF·Breusch–Pagan 검정·강건 표준오차로 회귀의 기본 가정을 점검한다.
# 자료의 성격: 가상 자료(set.seed로 결과 고정). 실제 캄보디아 자료가 아니다.
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch03_rlab_3_2_output.txt와 대조).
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
n <- 20000         # 가상 신청자 수

# --- ① 여는 사례의 구조대로 가상 자료 만들기 ---------------------
X <- rnorm(n)                    # 가구 여건(클수록 여유 있음)
U <- rnorm(n)                    # 능력(실제 연구에서는 관찰되지 않는 변수)

# 장학금(D): 가구 여건이 어려울수록 받을 확률이 높다
D <- rbinom(n, 1, plogis(-0.5 - 1.0 * X))

# 재학(S): 능력이 높으면 장학금이 없어도 남고, 장학금은 그 문턱을 낮춘다
# 같은 학생이 장학금을 받았을 때(S1)와 받지 않았을 때(S0)를 함께 만든다
eS <- rlogis(n)
S1 <- as.integer(-0.3 + 1.5 + 1.0 * U + eS > 0)   # 장학금을 받았을 때
S0 <- as.integer(-0.3 + 0.0 + 1.0 * U + eS > 0)   # 받지 않았을 때
S  <- ifelse(D == 1, S1, S0)                      # 실제로 관찰되는 재학

# 시험점수(Y): 학교에서 배우는 몫은 능력이 평균 이상인 학생에게 크다(0.6),
# 그렇지 않은 학생에게는 작다(0.1). 장학금의 직접 효과는 없다
gain <- ifelse(U > 0, 0.6, 0.1)
eY <- rnorm(n)
Y1 <- 0.5 * X + 1.0 * U + gain * S1 + eY   # 장학금을 받았을 때의 점수
Y0 <- 0.5 * X + 1.0 * U + gain * S0 + eY   # 받지 않았을 때의 점수
Y  <- ifelse(D == 1, Y1, Y0)               # 실제로 관찰되는 점수(가정 시험)

dat <- data.frame(Y, D, X, S, U)
true_ATE <- mean(Y1 - Y0)                  # 잠재적 결과로 계산한 참값
cat("[① 가상 자료] 신청자 수 =", n, " 장학금 비율 =", round(mean(D), 3), "\n")
cat("재학률: 장학금 받음 =", round(mean(S[D == 1]), 3),
    " 받지 않음 =", round(mean(S[D == 0]), 3), "\n")
cat("장학금 때문에 학교에 남은 학생의 능력 평균 =", round(mean(U[S1 == 1 & S0 == 0]), 3),
    " (원래부터 남는 학생 =", round(mean(U[S0 == 1]), 3), ")\n")
cat("장학금 효과의 참값(ATE) =", round(true_ATE, 3), "\n\n")

# --- ② 세 가지 분석 비교 ----------------------------------------
fit_one <- function(f, d) {
  m  <- lm(f, data = d)                                   # 최소제곱 회귀
  se <- sqrt(diag(vcovHC(m, type = "HC1")))["D"]          # 강건 표준오차
  c(estimate = unname(coef(m)["D"]), robust_se = unname(se),
    diff_from_true = unname(coef(m)["D"] - true_ATE), n = nobs(m))
}
res <- rbind(
  "(a) home test, all"      = fit_one(Y ~ D + X,     dat),               # 가정 시험
  "(b) class test, S==1"    = fit_one(Y ~ D + X,     subset(dat, S == 1)),# 교실 시험
  "(c) all, control S"      = fit_one(Y ~ D + X + S, dat)                # 재학 통제
)
cat("[② 분석별 장학금 계수]\n")
print(round(res, 3))
cat("\n")

# --- ③ 편의의 원인과 기본 가정 점검 ------------------------------
# 전체 표본에서는 장학금과 능력이 무관하지만(가구 여건을 고정하면),
# 재학생 안에서는 장학금을 받은 학생의 능력이 더 낮다
u_all <- coef(lm(U ~ D + X, data = dat))["D"]
u_in  <- coef(lm(U ~ D + X, data = subset(dat, S == 1)))["D"]
cat("[③-1 능력(U)을 장학금과 가구 여건으로 회귀했을 때 장학금 계수]\n")
cat("전체 표본 =", round(u_all, 3), "  재학생만 =", round(u_in, 3), "\n\n")

m_a <- lm(Y ~ D + X, data = dat)                       # 분석 (가)로 가정 점검
cat("[③-2 분석 (가)의 VIF]\n"); print(round(vif(m_a), 3))
cat("\n[③-3 Breusch–Pagan 검정]\n"); print(bptest(m_a))
cat("[③-4 장학금 계수: 보통 표준오차 대 HC1 강건 표준오차]\n")
cat("보통 SE =", round(summary(m_a)$coefficients["D", "Std. Error"], 4),
    " HC1 SE =", round(sqrt(vcovHC(m_a, type = "HC1")["D", "D"]), 4), "\n")

cat("\n[실행 환경]", R.version.string,
    "| car", as.character(packageVersion("car")),
    "| lmtest", as.character(packageVersion("lmtest")),
    "| sandwich", as.character(packageVersion("sandwich")), "\n")
