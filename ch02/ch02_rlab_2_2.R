# ==============================================================
# 제3권 제2장 R Lab 2.2  회귀계수는 누구의 평균 효과인가
#   ① 가상 자료: 처치 비율이 바뀌면 OLS 계수의 가중치가 어떻게 변하는가(그림 2-5)
#   ② NSW 실험 자료(445명): 무작위 실험에서 OLS 계수
#   ③ NSW 처치집단 + CPS 비교집단(16,177명): OLS 계수는 누구의 평균 효과인가
#      (Słoczyński, 2022의 가중치 진단과 lmw 패키지의 암묵적 가중치)
#   ④ 회귀모형의 기본 가정 점검: 다중공선성(VIF), 이분산성(Breusch–Pagan), 강건 표준오차
# ①의 자료는 가상으로 만든 것이다. ②·③은 causaldata 패키지에 들어 있는 공개 자료다.
# 본문에는 코드를 싣지 않았다. 이 파일을 RStudio에서 열어 처음부터 끝까지 실행하면
# 본문 상자에 실린 출력이 그대로 나온다(같은 폴더의 *_output.txt와 대조).
# ==============================================================

# ---- 0. 패키지 설치와 불러오기 ----------------------------------
# 처음 한 번만 설치하면 된다. 이미 설치했다면 이 부분은 건너뛰어도 된다.
pkgs <- c("causaldata", "lmw", "car", "lmtest", "sandwich")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
library(causaldata)  # NSW 실험 자료(nsw_mixtape)와 CPS 비교 자료(cps_mixtape)
library(lmw)         # 회귀가 암묵적으로 매기는 가중치(Chattopadhyay & Zubizarreta)
library(car)         # 분산팽창계수(VIF)
library(lmtest)      # Breusch–Pagan 검정, coeftest()
library(sandwich)    # 이분산에 강건한 표준오차(HC1)

set.seed(2026)       # 누가 실행해도 같은 결과가 나오도록 난수의 시작점을 고정

# ---- Słoczyński(2022)의 가중치를 계산하는 함수 ------------------
# y: 결과, d: 처치(0/1), X: 공변량 행렬
# 정리 1(p. 503): OLS 계수 = w1 × (처치집단의 효과) + w0 × (비교집단의 효과)
sloczynski <- function(y, d, X) {
  X   <- as.matrix(X)
  rho <- mean(d)                                   # 처치를 받은 비율 ρ
  ps  <- fitted(lm(d ~ X))                         # 선형확률모형의 성향점수 p(X)
  v1  <- var(ps[d == 1]); v0 <- var(ps[d == 0])    # 집단별 p(X)의 분산
  w1  <- (1 - rho) * v0 / (rho * v1 + (1 - rho) * v0)   # 처치집단 효과(ATT)에 붙는 가중치
  w0  <- 1 - w1                                         # 비교집단 효과(ATU)에 붙는 가중치
  delta <- rho - w1                                # ATE와의 차이를 재는 진단값 δ
  # 집단별로 결과를 p(X)에 회귀해 처치집단·비교집단의 효과를 구한다(식 7–8)
  f1 <- lm(y[d == 1] ~ ps[d == 1]); f0 <- lm(y[d == 0] ~ ps[d == 0])
  a  <- coef(f1)[1] - coef(f0)[1]; g <- coef(f1)[2] - coef(f0)[2]
  att <- a + g * mean(ps[d == 1]); atu <- a + g * mean(ps[d == 0])
  ate <- rho * att + (1 - rho) * atu
  ols <- coef(lm(y ~ d + X))["d"]                  # 공변량을 넣은 OLS의 처치 계수
  c(rho = rho, OLS = unname(ols), ATT = unname(att), ATU = unname(atu), ATE = unname(ate),
    w1 = w1, w0 = w0, delta = delta, check = unname(w1 * att + w0 * atu))
}

# ---- ① 가상 자료: 처치 비율에 따라 OLS가 겨냥하는 효과가 바뀐다 ----
# 공변량 x가 클수록 처치를 받을 확률도, 처치의 효과도 크다(효과가 이질적).
sim_one <- function(rho, N = 200000) {
  x   <- runif(N)                                   # 공변량: 0과 1 사이
  s   <- 1.6 * min(rho, 1 - rho)                    # 확률이 0~1을 벗어나지 않게 기울기를 정한다
  pr  <- rho + s * (x - 0.5)                        # 처치를 받을 참 확률(x에 대해 선형)
  d   <- rbinom(N, 1, pr)                           # 처치 배정
  tau <- 1 + 4 * (x - 0.5)                          # 개인 효과: 평균 1, x가 클수록 크다
  y0  <- 2 * x + rnorm(N)                           # Y(0)
  y   <- y0 + tau * d                               # 관찰되는 결과
  out <- sloczynski(y, d, cbind(x))
  out["ATT_true"] <- mean(tau[d == 1]); out["ATU_true"] <- mean(tau[d == 0]); out["ATE_true"] <- mean(tau)
  out
}
grid <- t(sapply(seq(0.1, 0.9, by = 0.1), sim_one))
print(round(grid[, c("rho", "OLS", "ATE_true", "ATT_true", "ATU_true", "w1", "check")], 3))
write.csv(as.data.frame(grid), "ch02_rlab_2_2_sim.csv", row.names = FALSE)   # 그림 2-5의 자료

# ---- ② NSW 실험 자료: 무작위 실험에서는 OLS가 ATE에 가깝다 ------
data(nsw_mixtape)                                   # NSW 실험 표본(처치 185명, 통제 260명)
nsw <- nsw_mixtape
covs <- c("age", "educ", "black", "hisp", "marr", "nodegree", "re74", "re75")
nsw$age2 <- nsw$age^2
Xn <- as.matrix(nsw[, c(covs, "age2")])
cat("\n[② NSW 실험] 표본 =", nrow(nsw), " 처치 =", sum(nsw$treat), "\n")
cat("단순 비교(평균 차이) =", round(mean(nsw$re78[nsw$treat == 1]) - mean(nsw$re78[nsw$treat == 0]), 1), "\n")
print(round(sloczynski(nsw$re78, nsw$treat, Xn), 3))

# ---- ③ NSW 처치집단 + CPS 비교집단: 비실험 비교 -------------------
data(cps_mixtape)                                   # CPS에서 뽑은 비교집단(모두 미처치)
cps <- cps_mixtape
nsw_t <- nsw[nsw$treat == 1, names(cps)]            # NSW 처치집단만 남긴다
obs <- rbind(nsw_t, cps)                            # 처치 185명 + CPS 비교집단
obs$age2 <- obs$age^2
Xo <- as.matrix(obs[, c(covs, "age2")])
cat("\n[③ NSW 처치 + CPS 비교] 표본 =", nrow(obs), " 처치 =", sum(obs$treat), "\n")
cat("단순 비교(평균 차이) =", round(mean(obs$re78[obs$treat == 1]) - mean(obs$re78[obs$treat == 0]), 1), "\n")
res3 <- sloczynski(obs$re78, obs$treat, Xo)
print(round(res3, 3))

# lmw: 회귀가 각 관측치에 매기는 암묵적 가중치와 유효 표본 크기
f_lmw <- ~ treat + age + age2 + educ + black + hisp + marr + nodegree + re74 + re75   # 처치와 공변량(결과는 넣지 않는다)
w_uri <- lmw(f_lmw, data = obs, treat = "treat", estimand = "ATE", method = "URI")   # 상호작용 없는 보통의 OLS
print(summary(w_uri))

# ---- ④ 회귀모형 ③의 기본 가정 점검 ------------------------------
m3 <- lm(re78 ~ treat + age + age2 + educ + black + hisp + marr + nodegree + re74 + re75, data = obs)
cat("\n[④] 분산팽창계수(VIF)\n"); print(round(vif(m3), 2))
cat("\n[④] Breusch–Pagan 이분산 검정\n"); print(bptest(m3))
cat("\n[④] 처치 계수: 보통 표준오차와 HC1 강건 표준오차\n")
print(coeftest(m3)["treat", ])
print(coeftest(m3, vcov = vcovHC(m3, type = "HC1"))["treat", ])
