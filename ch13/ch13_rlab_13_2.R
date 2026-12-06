# =====================================================================
# 『계량 인과추론』 제13장  R Lab 13.2
# 누구에게 줄 것인가: DR 점수로 깊이 2의 정책 트리를 학습하고 평가하기
#
# 실습 단계
#   ① R Lab 13.1과 같은 가상의 청년 취업지원 실험 자료를 만든다.
#   ② 표본을 학습용·평가용 절반으로 먼저 나누고, 절반마다 그 안에서만
#      교차적합 DR 점수(개인별 대리 결과값)를 계산한다.
#   ③ 학습용 절반에서 '순편익(효과 - 비용)'을 최대로 하는 깊이 2의 정책 트리를
#      전수 탐색으로 찾고, 평가용 절반에서 '필요 기준 배정'과 비교한다.
#
# 자료의 성격: 이 스크립트가 직접 만드는 가상 자료(set.seed로 고정).
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch13_rlab_13_2_output.txt와 대조).
# 정책 트리의 전수 탐색은 policytree 패키지(Sverdrup 외, 2020)가 빠르게 해 준다.
# 이 스크립트는 그 탐색이 무엇을 하는지 보이려고 같은 일을 짧은 R 코드로 직접 한다.
# 실행 환경(책): R 4.3.3(UTF-8 로캘), ranger 0.16.0
# =====================================================================

# ---- 0. 패키지 ------------------------------------------------------------
if (!requireNamespace("ranger", quietly = TRUE)) install.packages("ranger", repos = "https://cloud.r-project.org")
library(ranger)
options(digits = 4)
set.seed(20261104)          # R Lab 13.1과 같은 씨앗 → 같은 자료

# ---- ① 가상 자료(R Lab 13.1과 같음) -----------------------------------------
n <- 4000
dat <- data.frame(
  age       = sample(19:34, n, replace = TRUE),
  female    = rbinom(n, 1, 0.5),
  educ      = sample(1:3, n, replace = TRUE, prob = c(0.35, 0.30, 0.35)),
  prior_emp = sample(0:24, n, replace = TRUE),
  urban     = rbinom(n, 1, 0.6),
  care      = rbinom(n, 1, 0.2),
  noise1    = rnorm(n), noise2 = rnorm(n), noise3 = rnorm(n)
)
dat$prior_earn <- pmax(0, 60 + 6 * dat$prior_emp + 20 * (dat$educ == 3) - 40 * dat$care + rnorm(n, 0, 20))
dat$tau <- 10 + 25 * (dat$prior_emp < 6) + 10 * (dat$age < 25) - 15 * (dat$educ == 3) - 20 * dat$care
mu0 <- 120 + 3 * dat$prior_emp + 0.3 * dat$prior_earn + 15 * (dat$educ == 3) + 10 * dat$urban - 20 * dat$care
dat$D <- rbinom(n, 1, 0.5)
dat$Y <- mu0 + dat$D * dat$tau + rnorm(n, 0, 35)
X_names <- c("age", "female", "educ", "prior_emp", "prior_earn",
             "urban", "care", "noise1", "noise2", "noise3")
X <- dat[, X_names]; e <- 0.5

# ---- ② 절반 나누기와 절반별 교차적합 DR 점수 -------------------------------
# 학습용 절반(A)과 평가용 절반(B)을 먼저 나눈다. DR 점수를 만드는 보조 모형도
# 각 절반 안에서만 학습하므로, 정책을 고르는 단계(A)에 평가 자료(B)의 결과가
# 간접적으로라도 들어가지 않는다.
half <- sample(rep(c("A", "B"), length.out = n))
A <- half == "A"; B <- half == "B"

dr_scores <- function(idx, K = 5, seed0 = 0) {
  # idx: 이 절반에 속한 관측치 번호. 그 안에서 K개 묶음 교차적합으로 DR 점수 계산
  G <- numeric(length(idx)); fold <- sample(rep(1:K, length.out = length(idx)))
  Xs <- X[idx, ]; Ds <- dat$D[idx]; Ys <- dat$Y[idx]
  for (k in 1:K) {
    tr <- fold != k; te <- fold == k
    m1 <- ranger(x = Xs[tr & Ds == 1, ], y = Ys[tr & Ds == 1],
                 num.trees = 500, num.threads = 2, seed = seed0 + k)
    m0 <- ranger(x = Xs[tr & Ds == 0, ], y = Ys[tr & Ds == 0],
                 num.trees = 500, num.threads = 2, seed = seed0 + 100 + k)
    mu1 <- predict(m1, Xs[te, ])$predictions; mu0h <- predict(m0, Xs[te, ])$predictions
    G[te] <- mu1 - mu0h + Ds[te] * (Ys[te] - mu1) / e - (1 - Ds[te]) * (Ys[te] - mu0h) / (1 - e)
  }
  G
}
Gamma <- numeric(n)
Gamma[A] <- dr_scores(which(A), seed0 = 0)      # 학습용 절반의 DR 점수
Gamma[B] <- dr_scores(which(B), seed0 = 1000)   # 평가용 절반의 DR 점수(B 자료만 사용)
cost <- 15                       # 1인당 사업비(월 소득 15만원 상당으로 환산했다고 가정)
net  <- Gamma - cost             # 처치했을 때의 순편익 대리값(모두 미처치 대비)

# ---- ③ 깊이 2 정책 트리의 전수 탐색 -----------------------------------------
# 후보 분기점: 값의 종류가 적으면 모든 값, 많으면 10·20·…·90번째 백분위수
cuts <- lapply(X_names, function(v) {
  u <- sort(unique(X[A, v]))
  if (length(u) <= 25) u[-length(u)] else unique(quantile(X[A, v], 1:9 / 10, type = 1))
})
names(cuts) <- X_names

# 잎(leaf) 하나: 처치하면 순편익 합, 안 하면 0 → 더 큰 쪽을 고른다
leaf <- function(idx) { s <- sum(net[idx]); if (s > 0) list(v = s, a = 1) else list(v = 0, a = 0) }
# 깊이 1 트리: 변수 하나·분기점 하나로 둘로 나누고 각 쪽에 최선의 행동
best1 <- function(idx) {
  best <- c(leaf(idx), var = NA, cut = NA, aL = NA, aR = NA)
  for (v in X_names) for (cc in cuts[[v]]) {
    L <- idx[X[idx, v] <= cc]; R <- idx[X[idx, v] > cc]
    if (length(L) < 50 || length(R) < 50) next           # 잎마다 최소 50명
    l <- leaf(L); r <- leaf(R)
    if (l$v + r$v > best$v) best <- list(v = l$v + r$v, a = NA, var = v, cut = cc, aL = l$a, aR = r$a)
  }
  best
}
# 깊이 2 트리: 뿌리 분기마다 왼쪽·오른쪽에 최선의 깊이 1 트리
iA <- which(A); best <- list(v = -Inf)
for (v in X_names) for (cc in cuts[[v]]) {
  L <- iA[X[iA, v] <= cc]; R <- iA[X[iA, v] > cc]
  if (length(L) < 100 || length(R) < 100) next
  bl <- best1(L); br <- best1(R)
  if (bl$v + br$v > best$v) best <- list(v = bl$v + br$v, var = v, cut = cc, left = bl, right = br)
}

show_node <- function(nd, pre) {
  if (is.na(nd$var)) cat(pre, "→", ifelse(nd$a == 1, "처치", "처치 안 함"), "\n")
  else {
    cat(pre, nd$var, "<=", nd$cut, "이면", ifelse(nd$aL == 1, "처치", "처치 안 함"),
        "/ 아니면", ifelse(nd$aR == 1, "처치", "처치 안 함"), "\n")
  }
}
cat("== ③ 학습한 정책 트리(학습용 절반, n =", sum(A), ") ==\n")
cat("뿌리:", best$var, "<=", best$cut, "\n")
show_node(best$left,  "  왼쪽 :")
show_node(best$right, "  오른쪽:")

# 트리를 규칙 함수로 바꾼다
act1 <- function(nd, Xs) {
  if (is.na(nd$var)) return(rep(nd$a, nrow(Xs)))
  ifelse(Xs[[nd$var]] <= nd$cut, nd$aL, nd$aR)
}
policy <- function(Xs) ifelse(Xs[[best$var]] <= best$cut, act1(best$left, Xs), act1(best$right, Xs))

# ---- 평가용 절반(B)에서 규칙 비교 ------------------------------------------
XB <- X[B, ]; netB <- net[B]; tauB <- dat$tau[B]
pi_tree <- policy(XB)
share   <- mean(pi_tree)
# 필요 기준: 과거 소득이 가장 낮은 사람부터 같은 비율만큼 처치
pi_need <- as.numeric(rank(XB$prior_earn, ties.method = "first") <= round(share * nrow(XB)))
# 무작위 배정: 같은 비율을 무작위로 처치(기대값으로 계산)
evalr <- function(pi) {
  g <- pi * netB
  c("처치비율" = mean(pi), "순편익추정" = mean(g), "표준오차" = sd(g) / sqrt(length(g)),
    "참순편익" = mean(pi * (tauB - cost)))
}
res <- rbind(
  "모두 처치" = evalr(rep(1, nrow(XB))),
  "정책 트리" = evalr(pi_tree),
  "필요 기준" = evalr(pi_need),
  "무작위(같은 비율)" = c(share, share * mean(netB), NA, share * mean(tauB - cost))
)
cat("\n== 평가용 절반(n =", sum(B), "): 1인당 순편익(만원) ==\n")
print(round(res, 2))
cat("(아무도 처치하지 않으면 순편익 0. 참순편익은 가상 자료에서만 계산할 수 있다)\n")
cat("\n트리 대 필요 기준의 처치 대상 겹침:",
    round(mean(pi_tree[pi_need == 1]), 2), "(필요 기준 처치자 중 트리도 처치하는 비율)\n")
