# ==============================================================
# 『정책평가·인과추론』 제3권 제15장  R Lab 15.1
# 같은 자료, 32가지 분석: 명세 곡선으로 분석가의 자유도 보기
# --------------------------------------------------------------
# 실습 단계
#  ① 직업훈련 참여(D)가 1년 뒤 로그 월소득(Y)에 미친 효과를 묻는 가상의
#     관찰자료(2,000명)를 만든다. 참 효과는 0.05(약 5%)로 정해 둔다.
#     참여는 나이·교육·사전소득에 따라 달라지고(교란), 훈련은 6개월 뒤
#     취업 여부를 거쳐 소득에 영향을 준다(처치 이후 변수).
#  ② 연구자가 그럴듯하게 고를 수 있는 네 가지 선택을 모두 조합한
#     32개 명세를 추정한다.
#     통제변수(4) × 극단값 처리(2) × 표본 연령(2) × 표준오차(2)
#  ③ 추정치의 분포(최소·중앙값·최대), 5% 수준에서 유의한 명세의 비율,
#     선택별 평균 추정치를 요약하고 그림용 자료(csv)를 저장한다.
# 자료: 이 스크립트가 만드는 가상 자료. 참값을 알기 때문에 어떤 선택이
#       편의를 만드는지 확인할 수 있다.
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로
# 나온다(ch15_rlab_15_1_output.txt와 대조).
# ==============================================================

# ---- 0. 패키지 준비 ------------------------------------------------
for (p in c("sandwich", "lmtest")) {                          # 필요한 패키지 목록
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")  # 없으면 설치
}
suppressPackageStartupMessages(library(sandwich))   # 강건 표준오차(HC1)
suppressPackageStartupMessages(library(lmtest))     # coeftest, Breusch-Pagan 검정

set.seed(2021)      # Huntington-Klein 외(2021)의 연도로 난수 고정

# ---- ① 가상 자료 만들기 --------------------------------------------
n    <- 2000
age  <- round(runif(n, 20, 64))                      # 나이(20–64세)
male <- rbinom(n, 1, 0.5)                            # 성별(남성 = 1)
educ <- sample(1:4, n, replace = TRUE,
               prob = c(0.2, 0.4, 0.3, 0.1))         # 교육(1 = 고졸 이하 … 4 = 대학원)
lpre <- 5.0 + 0.10 * educ + 0.01 * (age - 40) +      # 사전 로그 월소득(만 원 단위의 로그)
        0.10 * male + rnorm(n, 0, 0.35)
# 참여 확률: 사전소득이 낮고 젊을수록 참여(교란 요인)
p_d  <- plogis(-0.2 - 1.2 * (lpre - 5.2) - 0.03 * (age - 40))
D    <- rbinom(n, 1, p_d)                            # 훈련 참여 여부
# 처치 이후 변수: 6개월 뒤 취업(훈련이 취업 확률을 높이고, 취업이 소득을 높임)
emp  <- rbinom(n, 1, plogis(0.3 + 0.6 * D + 1.0 * (lpre - 5.2)))
# 1년 뒤 로그 월소득: 참 효과 0.05는 '취업을 거치는 경로'와 '직접 경로'를 합한 총효과
#   직접 효과 0.02 + 취업을 거친 효과(취업 확률 증가분 × 0.20) ≈ 0.05가 되도록 정한다
y    <- 0.95 * lpre + 0.02 * D + 0.20 * emp + 0.005 * (age - 40) +
        rnorm(n, 0, 0.30) + 0.25
# 오른쪽 꼬리가 긴 소득: 일부 관측치에 큰 값(극단값)을 더한다
big  <- rbinom(n, 1, 0.01) * D                       # 참여자 가운데 소수에 극단값
y    <- y + big * rexp(n, rate = 1/1.2)
dat  <- data.frame(y, D, age, male, educ, lpre, emp)

# 참 총효과를 시뮬레이션으로 확인: 모든 사람의 D를 1과 0으로 바꿔 평균 차이를 계산
set.seed(1)
emp1 <- rbinom(n, 1, plogis(0.3 + 0.6 * 1 + 1.0 * (lpre - 5.2)))
emp0 <- rbinom(n, 1, plogis(0.3 + 0.6 * 0 + 1.0 * (lpre - 5.2)))
true_te <- mean(0.02 + 0.20 * (emp1 - emp0))
cat(sprintf("참 총효과(로그 월소득) = %.3f\n", true_te))

# ---- ② 32개 명세 추정 -----------------------------------------------
ctrl_sets <- list(
  "없음"              = "",
  "인구학"            = "+ age + male + factor(educ)",
  "인구학+사전소득"   = "+ age + male + factor(educ) + lpre",
  "위+취업(처치 후)"  = "+ age + male + factor(educ) + lpre + emp"
)
grid <- expand.grid(ctrl = names(ctrl_sets), trim = c("그대로", "상위1%제외"),
                    samp = c("전체", "25-54세"), se = c("보통", "강건"),
                    stringsAsFactors = FALSE)
res <- grid
res$est <- res$se_val <- res$p <- NA
for (k in seq_len(nrow(grid))) {
  d <- dat
  if (grid$trim[k] == "상위1%제외") d <- d[d$y <= quantile(d$y, 0.99), ]   # 결과 상위 1% 제외
  if (grid$samp[k] == "25-54세")    d <- d[d$age >= 25 & d$age <= 54, ]    # 핵심 근로연령으로 한정
  f   <- as.formula(paste("y ~ D", ctrl_sets[[grid$ctrl[k]]]))
  fit <- lm(f, data = d)
  V   <- if (grid$se[k] == "강건") vcovHC(fit, type = "HC1") else vcov(fit)
  ct  <- coeftest(fit, vcov = V)
  res$est[k]    <- ct["D", 1]
  res$se_val[k] <- ct["D", 2]
  res$p[k]      <- ct["D", 4]
}

# ---- ③ 요약 ---------------------------------------------------------
cat(sprintf("명세 수 = %d\n", nrow(res)))
cat(sprintf("추정치: 최소 %.3f, 중앙값 %.3f, 최대 %.3f\n",
            min(res$est), median(res$est), max(res$est)))
cat(sprintf("5%% 수준에서 유의: 양의 방향 %d개, 음의 방향 %d개, 유의하지 않음 %d개\n",
            sum(res$p < 0.05 & res$est > 0), sum(res$p < 0.05 & res$est < 0),
            sum(res$p >= 0.05)))
cat(sprintf("참값(%.3f)이 95%% 신뢰구간 안에 있는 명세 = %d개\n", true_te,
            sum(abs(res$est - true_te) <= 1.96 * res$se_val)))
cat("\n선택별 평균 추정치\n")
for (v in c("ctrl", "trim", "samp", "se")) {
  m <- tapply(res$est, res[[v]], mean)
  cat(sprintf("  %-5s: %s\n", v, paste(sprintf("%s %.3f", names(m), m), collapse = " | ")))
}

# 기본 가정 점검: 연구자가 '정답'으로 삼을 명세(인구학+사전소득, 그대로, 전체)의 진단
fit0 <- lm(y ~ D + age + male + factor(educ) + lpre, data = dat)
bp   <- bptest(fit0)
cat(sprintf("\n기준 명세 Breusch-Pagan p = %.4f (이분산이면 강건 표준오차 보고)\n", bp$p.value))
X  <- model.matrix(fit0)[, c("D", "age", "male", "lpre")]
vifs <- sapply(colnames(X), function(v) 1 / (1 - summary(lm(X[, v] ~ X[, colnames(X) != v]))$r.squared))
cat(sprintf("VIF(D, age, male, lpre) = %s\n", paste(round(vifs, 2), collapse = ", ")))

# 그림용 자료 저장(추정치 순서대로 정렬)
res <- res[order(res$est), ]
out_csv <- "ch15_rlab_15_1_specs.csv"
write.csv(res, out_csv, row.names = FALSE, fileEncoding = "UTF-8")
cat(sprintf("\n그림용 자료 저장: %s\n", out_csv))
cat(sprintf("실행 환경: %s, sandwich %s, lmtest %s\n", R.version.string,
            packageVersion("sandwich"), packageVersion("lmtest")))
