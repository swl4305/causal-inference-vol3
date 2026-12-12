# ==============================================================
# 『계량 인과추론』 제16장  R Lab 16.1
# 5장의 실험을 전국으로 확대하면? 실험 표본의 효과를 목표집단으로 옮기기
# --------------------------------------------------------------
# 실습 단계
#  ① 5장 R Lab 5.1의 자료 생성식(사전 월소득이 효과를 조절)을 그대로 써서
#     '전국 목표집단'과 '사전소득이 낮은 시범 지역의 실험 표본'을 만든다.
#     5장과 달리 효과식의 중심을 표본 평균이 아니라 고정값(80만 원)으로 둔다.
#     그래야 두 집단의 참 평균 효과가 각각 정의된다.
#  ② 실험 표본의 단순 평균 차이(SATE 추정치)와, 목표집단으로 옮긴 세 추정치
#     (결과 모형 표준화, 역오즈 가중, 이중강건)를 계산하고 참값과 비교한다.
#     표준오차는 부트스트랩(500회)으로 구한다.
#  ③ 가중 후 공변량 균형, 가중치의 최댓값과 유효 표본 크기, 공통 분포범위를 점검한다.
# 자료: 이 스크립트가 만드는 가상 자료(5장 R Lab 5.1의 생성식을 확장).
# 본문에는 코드를 싣지 않았다. 실행하면 보조 웹 R Lab 16.1 페이지의 출력이 그대로
# 나온다(ch16_rlab_16_1_output.txt와 대조).
# ==============================================================

# ---- 0. 패키지 준비 ------------------------------------------------
for (p in c("sandwich", "lmtest", "car")) {                  # 필요한 패키지 목록
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)  # 없으면 설치
}
suppressPackageStartupMessages(library(sandwich))   # 강건 표준오차(HC2)
suppressPackageStartupMessages(library(lmtest))     # coeftest, Breusch-Pagan 검정
suppressPackageStartupMessages(library(car))        # 분산팽창계수(VIF)

set.seed(2015)      # Allcott(2015)의 연도로 난수 고정

# ---- ① 자료 만들기: 5장의 생성식을 두 집단에 적용 -------------------
gen_people <- function(n, scale) {
  x   <- round(rgamma(n, shape = 2, scale = scale))      # 사전 월소득(만 원). 오른쪽으로 긴 분포
  y0  <- round(30 + 0.8 * x + rexp(n, rate = 1/25))      # 처치를 받지 않았을 때의 사후 월소득 Y(0) (5장과 같음)
  tau <- 5 + 0.25 * (x - 80)                             # 사람마다 다른 효과. 5장과 같되 중심을 80만 원으로 고정
  data.frame(x = x, y0 = y0, y1 = y0 + tau, tau = tau)   # 잠재적 결과를 모두 담은 '신의 자료'
}
target <- gen_people(5000, scale = 40)   # 전국 목표집단의 무작위 표본(평균 사전소득 약 80만 원)
pilot  <- gen_people(1000, scale = 25)   # 시범 지역 참여자(평균 사전소득 약 50만 원): 저소득층이 많다

pilot$d <- sample(rep(c(1, 0), each = 500))              # 시범 지역 안에서 무작위 배정(500명 처치)
pilot$y <- ifelse(pilot$d == 1, pilot$y1, pilot$y0)      # 연구자가 관찰하는 결과
# 목표집단에서는 사전소득 x만 관찰한다고 가정한다(결과와 처치는 관찰하지 않음)

true_sate <- mean(pilot$tau)     # 실험 표본의 참 평균 효과
true_tate <- mean(target$tau)    # 목표집단의 참 평균 효과
cat("== ① 자료 ==\n")
cat(sprintf("평균 사전소득: 시범 지역 %.1f만 원, 목표집단 %.1f만 원\n", mean(pilot$x), mean(target$x)))
cat(sprintf("참 평균 효과: 실험 표본(SATE) %.2f만 원, 목표집단(TATE) %.2f만 원\n", true_sate, true_tate))

# ---- ② 추정량 ------------------------------------------------------
estimate_all <- function(pl, tg) {
  # (가) 실험 표본의 단순 평균 차이: 내적 타당성은 있지만 '시범 지역'의 효과다
  sate <- mean(pl$y[pl$d == 1]) - mean(pl$y[pl$d == 0])

  # (나) 결과 모형 표준화: 실험 표본에서 효과가 x에 따라 어떻게 달라지는지 배우고, 목표집단의 x 분포로 평균
  fit  <- lm(y ~ d * x, data = pl)                          # 처치, 사전소득, 상호작용
  m1   <- predict(fit, newdata = data.frame(d = 1, x = tg$x))   # 목표집단 각자가 처치받았을 때의 예측 결과
  m0   <- predict(fit, newdata = data.frame(d = 0, x = tg$x))   # 처치받지 않았을 때의 예측 결과
  om   <- mean(m1 - m0)

  # (다) 역오즈 가중(IOSW): 실험 참여(S = 1)를 x로 예측해, 목표집단에 흔한 x를 가진 참여자에게 큰 가중치
  st   <- data.frame(s = c(rep(1, nrow(pl)), rep(0, nrow(tg))), x = c(pl$x, tg$x))  # 두 집단을 쌓은 자료
  sfit <- glm(s ~ x, family = binomial, data = st)          # 참여 확률 모형(로짓)
  ps   <- predict(sfit, newdata = data.frame(x = pl$x), type = "response")  # 실험 참여자의 참여 확률
  w    <- (1 - ps) / ps                                     # 참여 오즈의 역수 = 역오즈 가중치
  iosw <- sum(w * pl$d * pl$y) / sum(w * pl$d) - sum(w * (1 - pl$d) * pl$y) / sum(w * (1 - pl$d))  # 정규화한 가중 평균 차이

  # (라) 이중강건: 결과 모형의 예측에, 가중한 잔차로 보정을 더한다(두 모형 중 하나만 맞아도 일치)
  r1 <- pl$y - predict(fit, newdata = data.frame(d = 1, x = pl$x))   # 처치받았을 때 모형의 잔차
  r0 <- pl$y - predict(fit, newdata = data.frame(d = 0, x = pl$x))   # 처치받지 않았을 때 모형의 잔차
  e  <- 0.5                                                           # 무작위 배정 확률(설계로 알려져 있음)
  aug <- sum(w * (pl$d * r1 / e - (1 - pl$d) * r0 / (1 - e))) / sum(w) # 가중 잔차 보정항
  dr <- om + aug
  list(est = c(SATE추정 = sate, 결과모형 = om, 역오즈가중 = iosw, 이중강건 = dr), w = w, fit = fit)
}
res <- estimate_all(pilot, target)

B <- 500                                                   # 부트스트랩 반복 수
boot <- t(replicate(B, {
  i <- sample.int(nrow(pilot), replace = TRUE)             # 실험 표본을 다시 뽑고
  j <- sample.int(nrow(target), replace = TRUE)            # 목표집단 표본도 다시 뽑는다
  estimate_all(pilot[i, ], target[j, ])$est
}))
tab <- data.frame(추정치 = res$est, 부트스트랩SE = apply(boot, 2, sd),
                  참값 = c(true_sate, true_tate, true_tate, true_tate))
cat("\n== ② 추정 결과(만 원) ==\n")
print(round(tab, 2))

# ---- ③ 점검: 균형, 가중치, 공통 분포범위 ------------------------------------
w <- res$w
cat("\n== ③ 점검 ==\n")
cat(sprintf("사전소득 평균: 가중 전 실험 표본 %.1f, 가중 후 %.1f, 목표집단 %.1f\n",
            mean(pilot$x), weighted.mean(pilot$x, w), mean(target$x)))
ess <- sum(w)^2 / sum(w^2)                                 # 유효 표본 크기(Kish)
cat(sprintf("가중치: 최댓값/평균 = %.1f, 유효 표본 크기 = %.0f명(실제 %d명)\n", max(w) / mean(w), ess, nrow(pilot)))
cut <- max(pilot$x)
cat(sprintf("공통 분포범위: 목표집단 가운데 사전소득이 실험 표본의 최댓값(%d만 원)을 넘는 사람 %.1f%%\n",
            cut, 100 * mean(target$x > cut)))

# 기본 가정 점검(결과 모형 회귀)
bp <- bptest(res$fit)                                      # Breusch-Pagan 이분산 검정
cat(sprintf("결과 모형: Breusch-Pagan p = %.3f; 처치·상호작용 계수(HC2 강건 표준오차)\n", bp$p.value))
ct <- coeftest(res$fit, vcov = vcovHC(res$fit, type = "HC2"))
print(round(ct[c("d", "d:x"), 1:2], 3))
fit_c <- lm(y ~ d * I(x - mean(x)), data = pilot)          # 사전소득을 평균으로 중심화한 같은 모형
cat(sprintf("VIF(중심화 후 d, x, d:x): %s\n",
            paste(round(suppressMessages(suppressWarnings(vif(fit_c, type = "terms"))), 2), collapse = ", ")))

cat(sprintf("\n실행 환경: %s, sandwich %s, lmtest %s, car %s\n", R.version.string,
            packageVersion("sandwich"), packageVersion("lmtest"), packageVersion("car")))
