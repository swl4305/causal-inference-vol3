# =====================================================================
# 『계량 인과추론』 제13장  R Lab 13.1
# 찾은 이질성은 진짜인가: DR-러너로 CATE를 추정하고 BLP·GATES로 검증하기
#
# 실습 단계
#   ① 가상의 청년 취업지원 무작위 실험 자료를 만든다(참 효과를 알고 있는 자료).
#   ② 교차적합 DR-러너로 개인별 조건부 평균처치효과(CATE)를 추정한다.
#   ③ 추정한 CATE가 실제 이질성을 잡아냈는지 BLP·GATES·CLAN으로 검증한다.
#
# 자료의 성격: 이 스크립트가 직접 만드는 가상 자료(set.seed로 고정).
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch13_rlab_13_1_output.txt와 대조).
# 실행 환경(책): R 4.3.3, ranger 0.16.0, sandwich 3.1.0, lmtest 0.9.40
# =====================================================================

# ---- 0. 패키지 설치와 불러오기 ------------------------------------------
# 처음 한 번만 설치된다. 이미 설치되어 있으면 건너뛴다.
for (p in c("ranger", "sandwich", "lmtest")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
}
library(ranger)    # 랜덤 포레스트(보조 모형과 2단계 회귀에 쓴다)
library(sandwich)  # 이분산에 강건한 표준오차
suppressPackageStartupMessages(library(lmtest))  # coeftest(): 강건 표준오차로 회귀계수 검정

options(digits = 4)
set.seed(20261104)   # 결과를 고정하는 난수 씨앗

# ---- ① 가상 자료 만들기 ---------------------------------------------------
n <- 4000                                   # 실험 참여자 수
dat <- data.frame(
  age       = sample(19:34, n, replace = TRUE),          # 나이
  female    = rbinom(n, 1, 0.5),                         # 여성이면 1
  educ      = sample(1:3, n, replace = TRUE,
                     prob = c(0.35, 0.30, 0.35)),        # 1 고졸, 2 전문대, 3 4년제
  prior_emp = sample(0:24, n, replace = TRUE),           # 지난 2년 취업 개월 수
  urban     = rbinom(n, 1, 0.6),                         # 대도시 거주면 1
  care      = rbinom(n, 1, 0.2),                         # 가족 돌봄 부담이 있으면 1
  noise1    = rnorm(n), noise2 = rnorm(n), noise3 = rnorm(n)  # 효과와 무관한 변수
)
# 과거 소득(만원): 취업 경력과 학력이 높을수록 높고, 돌봄 부담이 있으면 낮다
dat$prior_earn <- pmax(0, 60 + 6 * dat$prior_emp + 20 * (dat$educ == 3) -
                          40 * dat$care + rnorm(n, 0, 20))

# 참 효과 tau(x): 취업 경력이 짧고(6개월 미만) 젊을수록 크고,
# 4년제 졸업자와 돌봄 부담이 있는 사람(프로그램에 꾸준히 참여하기 어렵다)은 작다
dat$tau <- 10 + 25 * (dat$prior_emp < 6) + 10 * (dat$age < 25) -
           15 * (dat$educ == 3) - 20 * dat$care
# 처치를 받지 않았을 때의 결과 평균 mu0(x): 1년 뒤 월 소득(만원)
mu0 <- 120 + 3 * dat$prior_emp + 0.3 * dat$prior_earn +
       15 * (dat$educ == 3) + 10 * dat$urban - 20 * dat$care
dat$D <- rbinom(n, 1, 0.5)                               # 무작위 배정(확률 0.5)
dat$Y <- mu0 + dat$D * dat$tau + rnorm(n, 0, 35)         # 관찰되는 결과

X_names <- c("age", "female", "educ", "prior_emp", "prior_earn",
             "urban", "care", "noise1", "noise2", "noise3")
X <- dat[, X_names]
e <- 0.5                                                 # 알려진 배정 확률

cat("== ① 자료 요약 ==\n")
cat("표본 크기:", n, " 처치집단:", sum(dat$D), "\n")
cat("참 평균처치효과(ATE):", round(mean(dat$tau), 2), "\n")
cat("단순 평균 차이:", round(mean(dat$Y[dat$D == 1]) - mean(dat$Y[dat$D == 0]), 2), "\n\n")

# ---- ② 교차적합 DR-러너 ----------------------------------------------------
# 자료를 5개 묶음(fold)으로 나눈다. 각 묶음의 값은 '나머지 4개 묶음'으로 학습한
# 모형으로만 계산한다(자기 자료로 자기 값을 맞추지 않는다 = 교차적합).
K <- 5
fold <- sample(rep(1:K, length.out = n))
Gamma   <- numeric(n)   # DR 점수(의사결과): 개인별 효과의 잡음 섞인 대리값
tau_hat <- numeric(n)   # 추정한 CATE

for (k in 1:K) {
  tr <- fold != k; te <- fold == k
  # (가) 보조 모형: 처치집단·통제집단의 결과 모형을 따로 학습
  m1 <- ranger(x = X[tr & dat$D == 1, ], y = dat$Y[tr & dat$D == 1],
               num.trees = 500, num.threads = 2, seed = k)
  m0 <- ranger(x = X[tr & dat$D == 0, ], y = dat$Y[tr & dat$D == 0],
               num.trees = 500, num.threads = 2, seed = 100 + k)
  # 학습 묶음 안에서도 DR 점수를 만들어 2단계 학습에 쓴다
  # (학습 묶음의 결과 모형 예측은 out-of-bag 예측으로 과적합을 피한다)
  mu1_tr <- ifelse(dat$D[tr] == 1, NA, predict(m1, X[tr, ])$predictions)
  mu0_tr <- ifelse(dat$D[tr] == 0, NA, predict(m0, X[tr, ])$predictions)
  idx1 <- which(dat$D[tr] == 1); idx0 <- which(dat$D[tr] == 0)
  mu1_tr[idx1] <- m1$predictions      # 처치집단은 out-of-bag 예측
  mu0_tr[idx0] <- m0$predictions      # 통제집단은 out-of-bag 예측
  Dt <- dat$D[tr]; Yt <- dat$Y[tr]
  G_tr <- mu1_tr - mu0_tr + Dt * (Yt - mu1_tr) / e - (1 - Dt) * (Yt - mu0_tr) / (1 - e)
  # (나) 2단계: DR 점수를 공변량으로 회귀(포레스트) → CATE 함수
  m_tau <- ranger(x = X[tr, ], y = G_tr, num.trees = 1000,
                  min.node.size = 50, num.threads = 2, seed = 200 + k)
  # (다) 시험 묶음: 처음 보는 사람들의 CATE와 DR 점수
  mu1_te <- predict(m1, X[te, ])$predictions
  mu0_te <- predict(m0, X[te, ])$predictions
  De <- dat$D[te]; Ye <- dat$Y[te]
  Gamma[te]   <- mu1_te - mu0_te + De * (Ye - mu1_te) / e - (1 - De) * (Ye - mu0_te) / (1 - e)
  tau_hat[te] <- predict(m_tau, X[te, ])$predictions
}

cat("== ② CATE 추정 ==\n")
cat("DR 점수 평균(ATE 추정치):", round(mean(Gamma), 2),
    " 표준오차:", round(sd(Gamma) / sqrt(n), 2), "\n")
cat("추정 CATE의 분포(분위수):\n"); print(round(quantile(tau_hat, c(.1, .25, .5, .75, .9)), 1))
cat("추정 CATE와 참 효과의 상관(가상 자료에서만 가능):",
    round(cor(tau_hat, dat$tau), 2), "\n\n")

# ---- ③ 검증: BLP, GATES, CLAN ----------------------------------------------
# BLP: DR 점수를 (추정 CATE - 평균)에 회귀한다.
#   상수항 beta1 = 평균 효과, 기울기 beta2 = 추정 CATE가 실제 이질성을 따라가는 정도
#   beta2 = 1이면 잘 보정됨, beta2 = 0이면 이질성을 잡지 못함
dat$Gamma <- Gamma; dat$tau_hat <- tau_hat
blp <- lm(Gamma ~ I(tau_hat - mean(tau_hat)), data = dat)
cat("== ③ BLP(강건 표준오차) ==\n")
print(coeftest(blp, vcov = vcovHC(blp, type = "HC2")))
# 기울기 = 0 귀무가설 대신 '이질성이 없다'를 검정: beta2 > 0 단측
b2 <- coef(blp)[2]; se2 <- sqrt(vcovHC(blp, type = "HC2")[2, 2])
cat("beta2 = 0 단측 검정 p값:", signif(pnorm(b2 / se2, lower.tail = FALSE), 3), "\n\n")

# GATES: 추정 CATE 크기로 5개 집단을 나눈 뒤, 집단별 DR 점수 평균 = 집단 평균 효과
dat$grp <- cut(tau_hat, quantile(tau_hat, 0:5 / 5), include.lowest = TRUE, labels = 1:5)
gates <- t(sapply(1:5, function(g) {
  G <- dat$Gamma[dat$grp == g]
  c(group = g, n = length(G), est = mean(G), se = sd(G) / sqrt(length(G)),
    true = mean(dat$tau[dat$grp == g]))
}))
cat("== GATES(추정 CATE 5분위 집단별 평균 효과) ==\n")
print(round(gates, 2))
d15 <- gates[5, "est"] - gates[1, "est"]
se15 <- sqrt(gates[5, "se"]^2 + gates[1, "se"]^2)
cat("최상위 - 최하위 집단 차이:", round(d15, 2), " 표준오차:", round(se15, 2), "\n\n")

# CLAN: 효과가 가장 큰 집단과 가장 작은 집단의 특성 비교
cat("== CLAN(최상위 5분위 vs 최하위 5분위 평균 특성) ==\n")
clan <- sapply(c("age", "prior_emp", "prior_earn", "educ", "care", "noise1"), function(v)
  c(top = mean(dat[dat$grp == 5, v]), bottom = mean(dat[dat$grp == 1, v])))
print(round(clan, 2))
cat("(educ: 1 고졸, 2 전문대, 3 4년제의 평균)\n\n")

# 우선순위 규칙의 가치(TOC): 추정 CATE 상위 q% 를 처치할 때 그들의 평균 효과 - 전체 평균 효과
cat("== 상위 q% 우선 처치의 추가 효과(TOC, 표준오차는 근사) ==\n")
toc <- sapply(c(0.1, 0.2, 0.5), function(q) {
  top <- tau_hat >= quantile(tau_hat, 1 - q)
  c(q = q, toc = mean(Gamma[top]) - mean(Gamma), se = sd(Gamma[top]) / sqrt(sum(top)))
})
print(round(t(toc), 2))

# 그림용 자료 저장(책의 그림 13-1을 그릴 때 쓴다)
write.csv(as.data.frame(gates), "ch13_rlab_13_1_gates.csv", row.names = FALSE)
