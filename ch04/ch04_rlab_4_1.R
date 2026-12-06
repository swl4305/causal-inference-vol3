# ==============================================================
# 제3권 「계량 인과추론」 제4장 R Lab 4.1
# 동시성 편의와 도구변수: 수요곡선은 어떻게 식별되는가
# --------------------------------------------------------------
# 실습 단계
#  ① 수요와 공급이 동시에 가격과 수량을 정하는 가상 시장 2,000개를 만든다
#  ② 수요식을 단순 회귀(OLS)로 추정하고, 공급만 움직이는 생산비용을 도구로 쓴
#     간접최소제곱(축약형 계수의 비)과 2단계 최소제곱(2SLS)으로 다시 추정한다
#  ③ 비(강수량)가 수요에도 영향을 주는 '잘못된 도구'를 넣어,
#     정확식별 모형은 그 잘못을 알아낼 수 없고 과대식별 모형에서만
#     과대식별 검정(Sargan)이 이를 드러냄을 확인한다
# 자료: 가상 자료(set.seed로 결과 고정). 실제 시장 자료가 아니다.
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch04_rlab_4_1_output.txt와 대조).
# ==============================================================

# ---- 0. 패키지 설치와 불러오기 --------------------------------------
# 처음 한 번만 설치된다(이미 있으면 건너뜀)
for (p in c("AER", "sandwich", "lmtest")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
}
suppressPackageStartupMessages(library(AER))       # ivreg(): 2단계 최소제곱과 진단 검정
suppressPackageStartupMessages(library(sandwich))  # vcovHC(): 이분산에 강건한 표준오차
suppressPackageStartupMessages(library(lmtest))    # coeftest(): 강건 표준오차로 계수 검정

set.seed(1953)     # 난수 고정(Marschak, 1953의 연도)

# ---- 1. 구조모형: 수요와 공급 -----------------------------------------
# 수요: Q = 100 - 2.0 P + 1.5 INC + u_d    (INC: 소득, 수요만 움직인다)
# 공급: Q =  10 + 1.0 P - 2.0 COST - 1.5 RAIN + u_s
#        (COST: 생산비용, RAIN: 강수량. 둘 다 공급만 움직인다)
n    <- 2000                       # 시장 수
INC  <- rnorm(n, 20, 3)            # 소득
COST <- rnorm(n, 10, 2)            # 생산비용
RAIN <- rnorm(n, 5, 2)             # 강수량
u_d  <- rnorm(n, 0, 5)             # 관찰되지 않는 수요 충격
u_s  <- rnorm(n, 0, 5)             # 관찰되지 않는 공급 충격

# ---- 2. 시장 균형: 두 식을 같게 놓고 가격과 수량을 푼다 -----------------
# 100 - 2P + 1.5INC + u_d = 10 + P - 2COST - 1.5RAIN + u_s 를 P에 대해 푼 식
P <- (90 + 1.5 * INC + 2.0 * COST + 1.5 * RAIN + u_d - u_s) / 3
Q <- 100 - 2.0 * P + 1.5 * INC + u_d            # 수요식에 넣어 수량 계산
mkt <- data.frame(Q, P, INC, COST, RAIN)

cat("== ② 수요의 가격 기울기 추정 (참값 -2.0) ==\n")
# (1) 단순 회귀: 가격이 수요 충격과 함께 정해지므로 편의가 생긴다
ols <- lm(Q ~ P + INC, data = mkt)
# (2) 축약형: 가격과 수량을 외생변수만으로 회귀한 뒤 COST 계수의 비를 구한다
rf_P <- lm(P ~ INC + COST, data = mkt)
rf_Q <- lm(Q ~ INC + COST, data = mkt)
ils  <- coef(rf_Q)["COST"] / coef(rf_P)["COST"]
# (3) 2단계 최소제곱: COST를 도구로(정확식별)
iv1 <- ivreg(Q ~ P + INC | INC + COST, data = mkt)
cat(sprintf("단순 회귀(OLS)      : %7.3f\n", coef(ols)["P"]))
cat(sprintf("축약형 계수의 비     : %7.3f  (= %.3f / %.3f)\n", ils,
            coef(rf_Q)["COST"], coef(rf_P)["COST"]))
cat(sprintf("2SLS (도구: COST)   : %7.3f  (강건 SE %.3f)\n", coef(iv1)["P"],
            coeftest(iv1, vcov = vcovHC(iv1, type = "HC1"))["P", "Std. Error"]))
d1 <- summary(iv1, diagnostics = TRUE)$diagnostics
cat(sprintf("약한 도구 F = %.1f, Wu-Hausman p = %.3g\n",
            d1["Weak instruments", "statistic"], d1["Wu-Hausman", "p-value"]))

# ---- 3. 잘못된 도구: 비가 오면 외출이 줄어 수요도 줄어든다면 --------------
# 수요: Q = 100 - 2P + 1.5INC - 1.0RAIN + u_d 로 바꾸고 균형을 다시 푼다
P_b <- (90 + 1.5 * INC + 2.0 * COST + 1.5 * RAIN - 1.0 * RAIN + u_d - u_s) / 3
Q_b <- 100 - 2.0 * P_b + 1.5 * INC - 1.0 * RAIN + u_d
mb  <- data.frame(Q = Q_b, P = P_b, INC, COST, RAIN)

iv_cost <- ivreg(Q ~ P + INC | INC + COST, data = mb)          # 정확식별(타당한 도구)
iv_rain <- ivreg(Q ~ P + INC | INC + RAIN, data = mb)          # 정확식별(잘못된 도구)
iv_both <- ivreg(Q ~ P + INC | INC + COST + RAIN, data = mb)   # 과대식별
sargan  <- summary(iv_both, diagnostics = TRUE)$diagnostics["Sargan", "p-value"]

cat("\n== ③ 잘못된 도구가 섞였을 때 (참값 -2.0) ==\n")
cat(sprintf("도구 COST만 (정확식별)       : %7.3f  Sargan 검정: 불가\n", coef(iv_cost)["P"]))
cat(sprintf("도구 RAIN만 (정확식별, 잘못) : %7.3f  Sargan 검정: 불가\n", coef(iv_rain)["P"]))
cat(sprintf("도구 COST+RAIN (과대식별)    : %7.3f  Sargan p = %.3g\n", coef(iv_both)["P"], sargan))
