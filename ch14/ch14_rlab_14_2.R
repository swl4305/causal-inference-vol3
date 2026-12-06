# =====================================================================
# 『계량 인과추론』 제14장  R Lab 14.2
# 자격증 경로는 얼마나 되는가: 이중 머신러닝(DML)으로 자연 직접·간접효과 추정하기
#
# 실습 단계
#   ① 참 효과를 알고 있는 가상의 직업훈련 무작위 실험 자료를 만든다.
#      훈련(D)은 무작위로 배정되지만, 매개변수인 자격증 취득(M)과 결과인
#      월 소득(Y)은 처치 전 특성(특히 구직 의욕)에 비선형으로 함께 의존한다.
#   ② 세 가지 방법으로 자연 간접효과(NIE)와 자연 직접효과(NDE)를 추정한다.
#      (가) 공변량 없는 계수곱  (나) 공변량을 선형으로 넣은 회귀(계수곱)
#      (다) 5묶음 교차적합 이중 머신러닝(Farbmacher 외, 2022의 점수식 (6))
#   ③ 추정치를 참값과 비교하고, 기본 가정 점검(VIF, 이분산)을 한다.
#   ④ 같은 실험을 20번 반복해 각 방법의 평균 추정치, 오차, 신뢰구간 포함률을 본다
#      (한 번의 표본에서는 우연이 결과를 좌우할 수 있기 때문이다. 3–4분 걸린다).
#
# 자료의 성격: 이 스크립트가 직접 만드는 가상 자료(set.seed로 고정).
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch14_rlab_14_2_output.txt와 대조).
# 실행 환경(책): R 4.5.3, ranger 0.18.0, sandwich 3.1.3, lmtest 0.9.40, car 3.1.5
# =====================================================================

# ---- 0. 패키지 설치와 불러오기 ------------------------------------------
for (p in c("ranger", "sandwich", "lmtest", "car")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
}
suppressPackageStartupMessages({
  library(ranger)     # 랜덤 포레스트: 보조 모형(결과·처치 확률) 예측
  library(sandwich)   # 이분산에 강건한 표준오차
  library(lmtest)     # bptest(): 이분산 검정
  suppressMessages(library(car))  # vif(): 다중공선성 점검
})
options(digits = 4)

# 자료를 만들고 세 방법으로 추정하는 과정을 함수로 묶는다(④에서 반복에 쓴다)
run_once <- function(seed, verbose = FALSE) {
set.seed(seed)
# ---- ① 가상 자료 만들기 ---------------------------------------------------
n <- 3000
dat <- data.frame(
  age    = sample(20:39, n, replace = TRUE),            # 나이
  female = rbinom(n, 1, 0.5),                           # 여성이면 1
  educ   = sample(1:3, n, replace = TRUE),              # 1 고졸, 2 전문대, 3 4년제
  motiv  = rnorm(n),                                    # 처치 전 구직 의욕(표준화 점수)
  prior  = pmax(0, rnorm(n, 150, 40)),                  # 과거 월 소득(만원)
  noise1 = rnorm(n), noise2 = rnorm(n), noise3 = rnorm(n)  # 효과와 무관한 변수
)
dat$D <- rbinom(n, 1, 0.5)                              # 훈련 무작위 배정(확률 0.5)

# 자격증 취득 확률: 훈련을 받으면 높아지고, 의욕이 높을수록(문턱을 넘으면 급격히) 높다
pM <- function(d, x) plogis(-1.2 + 1.3 * d + 1.2 * x$motiv + 2.0 * (x$motiv > 1) +
                              0.3 * (x$educ == 3))
dat$M <- rbinom(n, 1, pM(dat$D, dat))

# 월 소득(만원): 직접효과 10, 자격증 효과 25. 의욕은 소득에 비선형으로 작용한다
g <- function(x) 160 + 0.3 * (x$prior - 150) + 20 * pmax(x$motiv, 0)^2 + 40 * (x$motiv > 1) +
  5 * (x$educ == 3) - 0.2 * (x$age - 30)
dat$Y <- g(dat) + 10 * dat$D + 25 * dat$M + rnorm(n, 0, 25)

# 참값(자료를 만든 구조에서 계산): NDE = 10, NIE = 25 x (P(M=1|D=1) - P(M=1|D=0))의 평균
true_NIE <- 25 * mean(pM(1, dat) - pM(0, dat))
true_NDE <- 10
if (verbose) {
cat("== ① 자료 요약 ==\n")
cat("표본:", n, " 처치집단:", sum(dat$D),
    " 자격증 취득률(통제/처치):", round(tapply(dat$M, dat$D, mean), 3), "\n")
cat("참값  NDE:", true_NDE, " NIE:", round(true_NIE, 2),
    " 총효과:", round(true_NDE + true_NIE, 2), "\n")
}

X_names <- c("age", "female", "educ", "motiv", "prior", "noise1", "noise2", "noise3")

# ---- ② (가)·(나) 전통적 계수곱 ---------------------------------------------
prod_coef <- function(fm_m, fm_y) {
  a <- coef(lm(fm_m, data = dat))["D"]          # 처치 -> 매개
  fy <- lm(fm_y, data = dat)
  b <- coef(fy)["M"]                              # 매개 -> 결과
  c(NIE = unname(a * b), NDE = unname(coef(fy)["D"]))
}
est_a <- prod_coef(M ~ D, Y ~ D + M)
fx <- paste(X_names, collapse = " + ")
est_b <- prod_coef(as.formula(paste("M ~ D +", fx)), as.formula(paste("Y ~ D + M +", fx)))

# ---- ② (다) 교차적합 이중 머신러닝 -----------------------------------------
# 점수식(Farbmacher 외, 2022, 식 6)으로 E[Y(d, M(1-d))]를, 이중강건 점수로
# E[Y(d, M(d))]를 추정한 뒤 차이로 NDE·NIE를 계산한다.
K <- 5
fold <- sample(rep(1:K, length.out = n))
psi <- matrix(NA, n, 4, dimnames = list(NULL, c("a1", "a0", "p1", "p0")))
# a_d = E[Y(d, M(d))]의 점수, p_d = E[Y(d, M(1-d))]의 점수
rf <- function(y, x, prob = FALSE) {
  d <- data.frame(y = if (prob) factor(y) else y, x)
  ranger(y ~ ., data = d, num.trees = 300, min.node.size = 10,
         probability = prob, seed = 1)
}
pr <- function(fit, x, prob = FALSE) {
  p <- predict(fit, data = x)$predictions
  if (prob) p[, "1"] else p
}
clip <- function(p) pmin(pmax(p, 0.01), 0.99)   # 극단적 확률을 잘라 가중치 폭주를 막는다
for (k in 1:K) {
  tr <- dat[fold != k, ]; te <- dat[fold == k, ]
  Xtr <- tr[, X_names]; Xte <- te[, X_names]
  e_te   <- 0.5                                   # 무작위 배정이므로 P(D=1|X)는 0.5로 안다
  # P(D=1 | M, X): 매개변수를 알 때 처치를 받았을 확률(교란이 아니라 베이즈 정리를 위한 보조 모형)
  pDMX   <- clip(pr(rf(tr$D, cbind(Xtr, M = tr$M), TRUE), cbind(Xte, M = te$M), TRUE))
  # mu(d, M, X) = E[Y | D = d, M, X]
  muDMX  <- rf(tr$Y, cbind(Xtr, D = tr$D, M = tr$M))
  # mu(d, X) = E[Y | D = d, X]
  muDX   <- rf(tr$Y, cbind(Xtr, D = tr$D))
  for (d in 0:1) {
    pd_x  <- if (d == 1) e_te else 1 - e_te
    pd_mx <- if (d == 1) pDMX else 1 - pDMX
    mu_te <- pr(muDMX, cbind(Xte, D = d, M = te$M))
    # omega(d, 1-d, X) = E[mu(d, M, X) | D = 1-d, X]: 학습 묶음의 D = 1-d 관측치로 다시 학습
    s <- tr$D == 1 - d
    mu_tr <- pr(muDMX, cbind(Xtr[s, ], D = d, M = tr$M[s]))
    om_te <- pr(rf(mu_tr, Xtr[s, ]), Xte)
    psi[fold == k, paste0("p", d)] <-
      (te$D == d) * (1 - pd_mx) / (pd_mx * (1 - pd_x)) * (te$Y - mu_te) +
      (te$D == 1 - d) / (1 - pd_x) * (mu_te - om_te) + om_te
    m_te <- pr(muDX, cbind(Xte, D = d))
    psi[fold == k, paste0("a", d)] <- (te$D == d) / pd_x * (te$Y - m_te) + m_te
  }
}
# 효과별 점수: NDE(통제 기준) = E[Y(1,M(0))] - E[Y(0,M(0))], NIE(처치 기준) = E[Y(1,M(1))] - E[Y(1,M(0))]
sc <- cbind(NDE = psi[, "p1"] - psi[, "a0"], NIE = psi[, "a1"] - psi[, "p1"],
            Total = psi[, "a1"] - psi[, "a0"])
est_c <- colMeans(sc); se_c <- apply(sc, 2, sd) / sqrt(n)


list(est_a = est_a, est_b = est_b, est_c = est_c, se_c = se_c,
     true_NIE = true_NIE, true_NDE = true_NDE, dat = dat)
}

res <- run_once(20261105, verbose = TRUE)
invisible(list2env(res, environment()))  # 결과를 작업 공간으로 꺼낸다
X_names <- c("age", "female", "educ", "motiv", "prior", "noise1", "noise2", "noise3")
fx <- paste(X_names, collapse = " + ")

# ---- ③ 결과 비교 -----------------------------------------------------------
cat("\n== ②·③ 추정치와 참값 비교 ==\n")
tab <- rbind(
  "(가) 계수곱, 공변량 없음" = c(est_a["NIE"], est_a["NDE"]),
  "(나) 계수곱, 공변량 선형" = c(est_b["NIE"], est_b["NDE"]),
  "(다) 교차적합 DML"        = c(est_c["NIE"], est_c["NDE"]),
  "참값"                     = c(true_NIE, true_NDE))
colnames(tab) <- c("NIE", "NDE")
print(round(tab, 2))
cat("DML 표준오차  NIE:", round(se_c["NIE"], 2), " NDE:", round(se_c["NDE"], 2),
    " 총효과:", round(est_c["Total"], 2), "(", round(se_c["Total"], 2), ")\n")
cat("DML NIE 95% 신뢰구간:", round(est_c["NIE"] + c(-1.96, 1.96) * se_c["NIE"], 2), "\n")

# ---- 기본 가정 점검: (나)의 결과 회귀 ---------------------------------------
fit_b <- lm(as.formula(paste("Y ~ D + M +", fx)), data = dat)
cat("\n== 기본 가정 점검((나)의 결과 회귀) ==\n")
cat("VIF 최댓값:", round(max(vif(fit_b)), 2), "\n")
print(bptest(fit_b))
cat("M 계수: OLS 표준오차", round(sqrt(vcov(fit_b)["M", "M"]), 2),
    " HC2 강건 표준오차", round(sqrt(vcovHC(fit_b, type = "HC2")["M", "M"]), 2), "\n")

# ---- ④ 반복 실험: 20번 새 자료를 만들어 같은 분석을 되풀이한다 --------------
cat("\n== ④ 반복 실험(20회) ==\n")
rep <- t(sapply(1:20, function(r) {
  o <- run_once(1000 + r)
  ci <- o$est_c["NIE"] + c(-1.96, 1.96) * o$se_c["NIE"]
  c(a = unname(o$est_a["NIE"]), b = unname(o$est_b["NIE"]), c = unname(o$est_c["NIE"]),
    true = o$true_NIE, cover = (ci[1] < o$true_NIE) & (ci[2] > o$true_NIE))
}))
summ <- rbind(
  "평균 추정치" = colMeans(rep[, c("a", "b", "c")]),
  "평균 편의"   = colMeans(rep[, c("a", "b", "c")] - rep[, "true"]),
  "RMSE"        = sqrt(colMeans((rep[, c("a", "b", "c")] - rep[, "true"])^2)))
colnames(summ) <- c("(가) 공변량 없음", "(나) 공변량 선형", "(다) DML")
print(round(summ, 2))
cat("참 NIE 평균:", round(mean(rep[, "true"]), 2),
    " DML 95% 신뢰구간의 참값 포함률:", mean(rep[, "cover"]), "\n")
# 반복 실험 결과를 파일로 저장한다(본문 그림 14-3의 원자료)
write.csv(round(rep, 4), "ch14_rlab_14_2_rep.csv", row.names = FALSE)
