# ==============================================================
# 『계량 인과추론』 제15장  R Lab 15.1
# 하나의 MTE 곡선에서 여러 효과를: LIV 추정과 정책효과(PRTE)
# --------------------------------------------------------------
# 실습 단계
#  ① 일반화 Roy 모형으로 가상의 직업훈련 자료를 만든다
#     (참여 성향이 강한 사람일수록 이득이 큰 '이득에 따른 선택').
#  ② 참여 확률(성향점수) P(Z)를 추정하고, 결과를 P(Z)의 2차식으로
#     회귀한 뒤 그 기울기(국소 도구변수, LIV)로 MTE 곡선을 추정한다.
#     2차항이 0인지 검정해 본질적 이질성을 점검한다.
#  ③ MTE 곡선에 가중치를 곱해 ATE·ATT·ATU·IV와 두 정책(A: 참여율이 낮은 지역,
#     B: 참여율이 높은 지역의 장려금 인상)의 PRTE를 계산하고
#     자료를 만든 참값과 비교한다. 표준오차는 부트스트랩(200회)으로 구한다.
# 자료: 이 스크립트가 만드는 가상 자료(실제 사업 자료가 아님).
# 본문에는 코드를 싣지 않았다. 실행하면 보조 웹 R Lab 15.1 페이지의 출력이 그대로
# 나온다(ch15_rlab_15_1_output.txt와 대조).
# ==============================================================

# ---- 0. 패키지 준비 ---------------------------------------------
pkgs <- c("AER", "sandwich", "lmtest", "car")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
library(AER)       # ivreg(): 2단계 최소제곱(도구변수) 추정
library(sandwich)  # vcovHC(): 이분산에 강건한 표준오차
library(lmtest)    # bptest(): Breusch-Pagan 이분산 검정
library(car)       # linearHypothesis(), vif()

set.seed(2011)     # 난수 고정(Carneiro, Heckman & Vytlacil 2011의 연도)
n <- 10000         # 표본 크기

# ---- 1. 가상 자료 만들기: 일반화 Roy 모형 ------------------------
Z  <- rnorm(n)                         # 지역별 훈련 참여 장려금(표준화한 값): 도구
UD <- runif(n)                         # 참여에 대한 '저항'(작을수록 참여하고 싶어 함), 연구자는 관찰 못 함
g0 <- -0.3; g1 <- 1.2                  # 참여 결정식의 계수(참값)
P_true <- plogis(g0 + g1 * Z)          # 참 성향점수 P(Z)
D  <- as.integer(P_true > UD)          # 참여 규칙: P(Z)가 저항 UD보다 크면 참여
Y0 <- 130 + 40 * UD + rnorm(n, 0, 20)  # 참여하지 않았을 때의 월 소득(만 원): 참여 의욕이 큰 사람은 원래 소득이 낮다
gain <- 40 - 50 * UD + rnorm(n, 0, 10) # 개인별 이득: 참여 의욕이 큰 사람(UD 작음)일수록 이득이 크다
Y1 <- Y0 + gain                        # 참여했을 때의 월 소득
Y  <- ifelse(D == 1, Y1, Y0)           # 연구자가 관찰하는 소득
mte_true <- function(u) 40 - 50 * u    # 참 MTE 곡선(이 자료를 만든 규칙)

cat("== 1. 자료 요약 ==\n")
cat(sprintf("표본 %d명, 참여율 %.3f, 참여자 평균소득 %.1f, 비참여자 평균소득 %.1f\n",
            n, mean(D), mean(Y[D == 1]), mean(Y[D == 0])))

# ---- 2. 추정에 쓸 함수들 ------------------------------------------
ugrid <- seq(0.0005, 0.9995, length.out = 1000)   # MTE를 계산할 u의 격자

# 정책 두 가지: Z를 바꾸면 성향점수가 어떻게 바뀌는지 정의
policy_A <- function(Z) ifelse(Z < -1, Z + 1, Z)  # 정책 A: 참여율이 낮은 지역(Z < -1)에만 장려금 1 인상
policy_B <- function(Z) ifelse(Z >  1, Z + 1, Z)  # 정책 B: 참여율이 이미 높은 지역(Z > 1)에만 장려금 1 인상

# 한 번의 추정: 성향점수 → LIV → 가중치 → 처치모수
estimate_all <- function(Y, D, Z) {
  fs   <- glm(D ~ Z, family = binomial)                   # 1단계: 로짓으로 성향점수 추정
  ph   <- fitted(fs)                                      # 추정된 P(Z)
  liv  <- lm(Y ~ ph + I(ph^2))                            # E[Y | P] 를 P의 2차식으로
  b    <- coef(liv)
  mte  <- b[2] + 2 * b[3] * ugrid                         # MTE(u) = d E[Y|P]/dP 를 u에서 계산
  cP   <- function(z) predict(fs, newdata = data.frame(Z = z), type = "response")
  pA   <- cP(policy_A(Z)); pB <- cP(policy_B(Z))          # 정책 아래의 성향점수
  EP   <- mean(ph)
  # 각 모수의 가중치 w(u) (Heckman & Vytlacil 2005의 식을 표본에서 계산)
  Sgt  <- sapply(ugrid, function(u) mean(ph > u))         # Pr(P > u)
  w_ATT <- Sgt / EP
  w_ATU <- (1 - Sgt) / (1 - EP)
  w_IV  <- sapply(ugrid, function(u) mean((ph - EP) * (ph > u))) / var(ph)  # P(Z)를 도구로 쓴 IV
  w_PA  <- (sapply(ugrid, function(u) mean(pA > u)) - Sgt) / (mean(pA) - EP)
  w_PB  <- (sapply(ugrid, function(u) mean(pB > u)) - Sgt) / (mean(pB) - EP)
  integ <- function(w) mean(mte * w)                      # 격자 위의 적분(0~1 구간)
  list(fs = fs, ph = ph, liv = liv, mte = mte,
       w = data.frame(u = ugrid, ATT = w_ATT, ATU = w_ATU, IV = w_IV, PRTE_A = w_PA, PRTE_B = w_PB),
       est = c(ATE = mean(mte), ATT = integ(w_ATT), ATU = integ(w_ATU),
               IV_MTE = integ(w_IV), PRTE_A = integ(w_PA), PRTE_B = integ(w_PB)),
       dP = c(A = mean(pA) - EP, B = mean(pB) - EP))
}

fit <- estimate_all(Y, D, Z)

# ---- 3. 1단계와 공통 분포범위 ---------------------------------------
cat("\n== 2. 1단계: 성향점수 ==\n")
lpm <- lm(D ~ Z)                                          # 선형 1단계(도구의 강도 확인용)
Ftest <- waldtest(lpm, vcov = vcovHC(lpm, type = "HC1"))
cat(sprintf("로짓 계수 Z = %.3f (참값 1.2); 선형 1단계 강건 F = %.0f\n",
            coef(fit$fs)["Z"], Ftest$F[2]))
cat(sprintf("추정 P(Z)의 범위: 참여자 [%.3f, %.3f], 비참여자 [%.3f, %.3f]\n",
            min(fit$ph[D == 1]), max(fit$ph[D == 1]), min(fit$ph[D == 0]), max(fit$ph[D == 0])))

# ---- 4. LIV 회귀와 본질적 이질성 검정 --------------------------------
cat("\n== 3. LIV: E[Y|P] = a + b1 P + b2 P^2 ==\n")
ct <- coeftest(fit$liv, vcov = vcovHC(fit$liv, type = "HC1"))
print(ct, digits = 3)
lh <- linearHypothesis(fit$liv, "I(ph^2) = 0", vcov. = vcovHC(fit$liv, type = "HC1"), test = "Chisq")  # 카이제곱 형태의 Wald 검정
cat(sprintf("본질적 이질성 검정(H0: b2 = 0, 곧 E[Y|P]가 P의 직선): 강건 Wald p = %.4f\n",
            lh$`Pr(>Chisq)`[2]))
cat(sprintf("추정 MTE(u) = %.1f %+.1f u   (참값: 40 - 50 u)\n",
            coef(fit$liv)[2], 2 * coef(fit$liv)[3]))

# ---- 5. 기존 추정량: OLS와 2SLS -------------------------------------
ols  <- lm(Y ~ D)
iv_p <- ivreg(Y ~ D | fit$ph)                             # 추정 P(Z)를 도구로
iv_z <- ivreg(Y ~ D | Z)                                  # Z를 그대로 도구로
se_hc <- function(m) sqrt(diag(vcovHC(m, type = "HC1")))["D"]

# ---- 6. 부트스트랩 표준오차(200회) ------------------------------------
B <- 200
boot <- t(replicate(B, {
  i <- sample.int(n, n, replace = TRUE)
  estimate_all(Y[i], D[i], Z[i])$est
}))
se_boot <- apply(boot, 2, sd)

# ---- 7. 참값 계산(자료를 만든 규칙을 아는 경우에만 가능) --------------
pA_true <- plogis(g0 + g1 * policy_A(Z)); pB_true <- plogis(g0 + g1 * policy_B(Z))
DA <- as.integer(pA_true > UD); DB <- as.integer(pB_true > UD)
truth <- c(ATE = mean(gain), ATT = mean(gain[D == 1]), ATU = mean(gain[D == 0]),
           IV_MTE = NA,
           PRTE_A = mean(gain[DA == 1 & D == 0]),            # 정책 A가 새로 끌어들인 사람의 평균 이득
           PRTE_B = mean(gain[DB == 1 & D == 0]))            # 정책 B가 새로 끌어들인 사람의 평균 이득

cat("\n== 4. 한 곡선, 여러 모수 (월 소득, 만 원) ==\n")
tab <- data.frame(추정치 = round(fit$est, 2), 부트스트랩SE = round(se_boot, 2), 참값 = round(truth, 2))
print(tab)
cat(sprintf("OLS(참여자-비참여자) = %.2f (SE %.2f)\n", coef(ols)["D"], se_hc(ols)))
cat(sprintf("2SLS(도구 = 추정 P) = %.2f (SE %.2f);  2SLS(도구 = Z) = %.2f (SE %.2f)\n",
            coef(iv_p)["D"], se_hc(iv_p), coef(iv_z)["D"], se_hc(iv_z)))
cat(sprintf("정책으로 늘어난 참여율: 정책 A %.3f, 정책 B %.3f\n", fit$dP["A"], fit$dP["B"]))

# ---- 8. 기본 가정 점검 ----------------------------------------------
cat("\n== 5. 기본 가정 점검 ==\n")
bp <- bptest(fit$liv)
cat(sprintf("LIV 회귀 Breusch-Pagan: BP = %.1f, p = %.4f -> 강건 표준오차(HC1)를 사용\n",
            bp$statistic, bp$p.value))
cat(sprintf("LIV 회귀 VIF(P, P^2) = %.1f, %.1f (같은 변수의 1·2차항이라 큰 것이 당연; 예측·기울기 계산에는 문제 없음)\n",
            vif(fit$liv)[1], vif(fit$liv)[2]))
cat("주의: 선형 회귀의 표준오차는 1단계 추정의 불확실성을 반영하지 않는다. 처치모수의 SE는 부트스트랩 값을 쓴다.\n")

# ---- 9. 그림용 자료 저장 ---------------------------------------------
out <- data.frame(fit$w, mte_hat = fit$mte, mte_true = mte_true(ugrid))
write.csv(out, "ch15_rlab_15_1_curve.csv", row.names = FALSE)
cat("\n그림용 자료 저장: ch15_rlab_15_1_curve.csv\n")
cat(sprintf("\n실행 환경: %s, AER %s, sandwich %s, lmtest %s, car %s\n", R.version.string,
            packageVersion("AER"), packageVersion("sandwich"), packageVersion("lmtest"), packageVersion("car")))
