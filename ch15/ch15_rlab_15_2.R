# ==============================================================
# 『정책평가·인과추론』 제3권 제15장  R Lab 15.2
# AI가 측정한 결과변수: 그대로 쓸 때와 검증 표본으로 바로잡을 때
# --------------------------------------------------------------
# 실습 단계
#  ① 민원 응대 교육(D, 무작위 배정)이 민원인의 후속 글에 나타난 '불만'(Y)을
#     줄였는지 묻는 가상 실험 자료(5,000건)를 만든다. 참 효과는 -0.08
#     (불만 비율 40% → 32%)이다. 연구자는 모든 글에 대해 AI(LLM)의 판정(f)을
#     얻고, 무작위로 고른 400건만 사람이 직접 판정(Y)한다.
#  ② AI의 오판을 두 가지로 만든다.
#     시나리오 A(비차등 오분류): 두 집단에서 AI가 불만을 놓치는 비율이 같다.
#     시나리오 B(차등 오분류): 교육받은 공무원의 공손한 답변을 인용한 처치집단의
#     긴 글에서 AI가 불만을 더 자주 놓친다.
#  ③ 다섯 가지 추정을 500번 되풀이해 평균 추정치, 흩어짐, 평균 표준오차,
#     95% 신뢰구간의 포함률을 비교한다.
#     (가) 사람 판정 400건만 (나) AI 판정 그대로(A) (다) AI 판정 그대로(B)
#     (라) PPI++(B, 무작위 검증 표본) (마) PPI++(B, 짧은 글에서만 고른 검증 표본)
# 자료: 이 스크립트가 만드는 가상 자료. 실제 민원 자료가 아니다.
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로
# 나온다(ch15_rlab_15_2_output.txt와 대조).
# ==============================================================

# ---- 0. 패키지 준비 ------------------------------------------------
for (p in c("ipd", "sandwich", "lmtest")) {                  # 필요한 패키지 목록
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")  # 없으면 설치
}
suppressPackageStartupMessages(library(ipd))        # 예측 기반 추론(PPI, PPI++ 등)
suppressPackageStartupMessages(library(sandwich))   # 강건 표준오차(HC2)
suppressPackageStartupMessages(library(lmtest))     # coeftest

set.seed(2023)      # Angelopoulos 외(2023)의 연도로 난수 고정

# ---- ① 한 번의 자료 생성 함수 --------------------------------------
gen <- function(N = 5000, scenario = "B") {
  D    <- rbinom(N, 1, 0.5)                           # 무작위 배정(교육 부서 = 1)
  long <- rbinom(N, 1, ifelse(D == 1, 0.6, 0.4))      # 긴 글 여부: 처치집단 글이 더 길다(답변 인용)
  Y    <- rbinom(N, 1, ifelse(D == 1, 0.32, 0.40))    # 참 불만 여부(사람이 읽으면 알 수 있는 값)
  # AI가 불만을 놓칠 확률(거짓 음성)과 없는 불만을 찾을 확률(거짓 양성)
  if (scenario == "A") {
    fn <- ifelse(long == 1, 0.15, 0.15)               # 두 집단·글 길이와 무관하게 같음
  } else {
    fn <- ifelse(long == 1 & D == 1, 0.40,            # 처치집단의 긴 글: 공손한 인용문에 속아 자주 놓침
          ifelse(long == 1, 0.15, 0.05))              # 통제집단의 긴 글 0.15, 짧은 글 0.05
  }
  fp <- 0.05                                          # 거짓 양성 비율은 모두 같음
  f  <- ifelse(Y == 1, rbinom(N, 1, 1 - fn), rbinom(N, 1, fp))   # AI의 판정
  data.frame(Y, f, D, long)
}

# 사람 판정 표본(검증 표본) 고르기: 무작위 또는 짧은 글에서만
pick <- function(dat, n = 400, how = "random") {
  pool <- if (how == "random") seq_len(nrow(dat)) else which(dat$long == 0)
  sample(pool, n)
}

# ---- ② 다섯 가지 추정 ----------------------------------------------
est_ols <- function(y, d) {                           # 평균 차이 = 회귀계수, HC2 강건 표준오차
  fit <- lm(y ~ d)
  ct  <- coeftest(fit, vcov = vcovHC(fit, type = "HC2"))
  c(est = ct["d", 1], se = ct["d", 2])
}
est_ppi <- function(dat, lab) {                       # PPI++: 검증 표본의 사람 판정으로 AI 판정을 보정
  dat$set_label <- "unlabeled"
  dat$set_label[lab] <- "labeled"
  dat$Y[-lab] <- NA                                   # 검증 표본 밖의 사람 판정은 모른다고 둔다
  fit <- ipd(Y - f ~ D, method = "ppi_plusplus", model = "ols",
             data = dat, label = "set_label")
  tb <- tidy(fit)
  c(est = tb$estimate[tb$term == "D"], se = tb$std.error[tb$term == "D"])
}

one_rep <- function() {
  a <- gen(scenario = "A"); b <- gen(scenario = "B")
  lab_r <- pick(b, how = "random"); lab_s <- pick(b, how = "short")
  rbind(
    "(가) 사람 판정 400건만"      = est_ols(b$Y[lab_r], b$D[lab_r]),
    "(나) AI 판정 그대로(A)"      = est_ols(a$f, a$D),
    "(다) AI 판정 그대로(B)"      = est_ols(b$f, b$D),
    "(라) PPI++(B, 무작위 검증)"  = est_ppi(b, lab_r),
    "(마) PPI++(B, 짧은 글 검증)" = est_ppi(b, lab_s)
  )
}

# 한 번의 자료에서 AI 판정의 정확도 보기(시나리오 B)
b1 <- gen(scenario = "B")
acc <- tapply(b1$f == b1$Y, b1$D, mean)
cat(sprintf("AI 판정 정확도(시나리오 B): 통제 %.3f, 처치 %.3f\n", acc["0"], acc["1"]))
cat(sprintf("불만 비율: 사람 판정 통제 %.3f 처치 %.3f | AI 판정 통제 %.3f 처치 %.3f\n",
            mean(b1$Y[b1$D == 0]), mean(b1$Y[b1$D == 1]),
            mean(b1$f[b1$D == 0]), mean(b1$f[b1$D == 1])))

# ---- ③ 500번 되풀이 -------------------------------------------------
R <- 500; tau <- -0.08
sims <- replicate(R, one_rep(), simplify = "array")   # 방법 × (est, se) × 반복
est <- sims[, "est", ]; se <- sims[, "se", ]
tab <- data.frame(
  평균추정치 = rowMeans(est),
  추정치SD   = apply(est, 1, sd),
  평균SE     = rowMeans(se),
  포함률     = rowMeans(abs(est - tau) <= 1.96 * se)
)
cat(sprintf("\n참 효과 = %.2f, 반복 = %d회\n", tau, R))
print(round(tab, 3))

# 그림용 자료 저장: 방법별 평균 추정치와 반복 추정치의 2.5–97.5 백분위
fig <- data.frame(method = rownames(tab), mean = tab$평균추정치,
                  lo = apply(est, 1, quantile, 0.025), hi = apply(est, 1, quantile, 0.975),
                  cover = tab$포함률)
write.csv(fig, "ch15_rlab_15_2_summary.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("\n그림용 자료 저장: ch15_rlab_15_2_summary.csv\n")
cat(sprintf("실행 환경: %s, ipd %s, sandwich %s, lmtest %s\n", R.version.string,
            packageVersion("ipd"), packageVersion("sandwich"), packageVersion("lmtest")))
