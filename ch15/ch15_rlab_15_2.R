# ==============================================================
# 『계량 인과추론』 제15장  R Lab 15.2
# 충분통계량과 MVPF: 실험이 추정한 효과로 후생을 계산하기
# --------------------------------------------------------------
# 실습 단계
#  ① Harberger 공식(dW/dt = t * dx/dt): 기본 모수가 다른 두 '구조'가
#     같은 dx/dt를 만들면 후생 변화도 같다는 것을 확인한다.
#  ② 가상의 직업훈련 무작위 실험에서 연도별 소득 효과를 추정하고,
#     지불의사(WTP), 재정 외부효과(FE), 순비용, MVPF를 계산한다.
#     부트스트랩(1,000회)으로 MVPF의 신뢰구간을 구한다.
#  ③ 효과가 지속된다고 가정하는 기간을 바꾸며 MVPF가 어떻게 달라지는지 본다.
# 자료: 이 스크립트가 만드는 가상 자료. 세율·비용·지속 기간은 설명을 위한 가정이다.
# 본문에는 코드를 싣지 않았다. 실행하면 보조 웹 R Lab 15.2 페이지의 출력이 그대로
# 나온다(ch15_rlab_15_2_output.txt와 대조).
# ==============================================================
# 기본 R만 사용한다(패키지 설치 불필요).

set.seed(1964)   # Harberger(1964)의 연도로 난수 고정

# ---- ① Harberger 공식 --------------------------------------------
# 역수요 P_d = a - b x, 역공급 P_s = c + d x, 종량세 t 아래 균형 거래량 x(t) = (a - c - t)/(b + d)
structA <- c(a = 100, b = 1.0, c = 20, d = 1.0)   # 구조 A
structB <- c(a =  90, b = 1.5, c = 10, d = 0.5)   # 구조 B: 기본 모수는 다르지만 b + d가 같다
x_eq <- function(s, t) (s["a"] - s["c"] - t) / (s["b"] + s["d"])
dwl  <- function(s, t) t^2 / (2 * (s["b"] + s["d"]))      # 참 사중손실
t_obs <- runif(300, 0, 20)                                # 지역별로 다른 세율(외생적 변이 가정)
x_obs <- x_eq(structA, t_obs) + rnorm(300, 0, 2)          # 실제 세계는 구조 A
dxdt  <- coef(lm(x_obs ~ t_obs))["t_obs"]                 # 축약형 추정: 세율이 거래량에 미친 효과
t1 <- 15
cat("== ① Harberger 공식 ==\n")
cat(sprintf("추정 dx/dt = %.3f (참값 -0.5); 공식으로 계산한 누적 후생 변화(세율 0→15) = %.1f\n", dxdt, dxdt * t1^2 / 2))
cat(sprintf("참 후생 변화: 구조 A %.1f, 구조 B %.1f (기본 모수는 달라도 같다)\n",
            -dwl(structA, t1), -dwl(structB, t1)))

# ---- ② 가상의 직업훈련 실험과 MVPF -------------------------------
n     <- 2000                       # 실험 참여자 수
Tyr   <- 5                          # 추적 기간(년)
cost  <- 800                        # 참여자 1인당 사업비(만 원)
tau   <- 0.25                       # 소득 1만 원 증가 시 정부로 돌아오는 몫(세금·사회보험료 + 급여 감소, 가정)
r     <- 0.03                       # 할인율
eff_true <- 200                     # 참 연간 소득 효과(만 원), 추적 기간 동안 일정하다고 가정
treat <- rbinom(n, 1, 0.5)          # 무작위 배정(모두 참여한다고 단순화)
person <- rnorm(n, 0, 500)          # 개인 고유의 소득 수준(연도 간 상관을 만든다)
earn <- sapply(1:Tyr, function(t) 2000 + 100 * t + person + eff_true * treat + rnorm(n, 0, 400))  # 연 소득(만 원)

mvpf_calc <- function(earn, treat, horizon = Tyr) {
  eff  <- colMeans(earn[treat == 1, , drop = FALSE]) - colMeans(earn[treat == 0, , drop = FALSE])  # 연도별 효과
  eff_h <- c(eff, rep(mean(eff), max(0, horizon - length(eff))))[1:horizon]   # 추적 이후는 평균 효과가 지속된다고 가정
  pv   <- sum(eff_h / (1 + r)^(1:horizon))   # 소득 효과의 현재가치
  wtp  <- (1 - tau) * pv                     # 참여자의 지불의사 = 세후 소득 증가(이 실습의 가정)
  fe   <- tau * pv                           # 재정 외부효과: 정부 수입 증가·지출 감소
  net  <- cost - fe                          # 정부 순비용
  c(PV = pv, WTP = wtp, FE = fe, NetCost = net,
    MVPF = ifelse(net > 0, wtp / net, Inf),  # 순비용이 0 이하면 '스스로 비용을 갚는' 정책: MVPF = 무한대
    BC = (wtp + fe) / cost)                  # 비교용: 전통적 편익/비용 비(세수도 편익으로 셈)
}
est <- mvpf_calc(earn, treat)
eff_year <- colMeans(earn[treat == 1, ]) - colMeans(earn[treat == 0, ])
cat("\n== ② 가상의 직업훈련 실험 ==\n")
cat("연도별 소득 효과(만 원):", round(eff_year, 1), "\n")
print(round(est, 2))

B <- 1000
boot <- t(replicate(B, { i <- sample.int(n, n, replace = TRUE); mvpf_calc(earn[i, ], treat[i]) }))
ci <- quantile(boot[, "MVPF"], c(0.025, 0.975))
cat(sprintf("MVPF 95%% 부트스트랩 백분위 구간: [%.2f, %.2f]; 순비용이 0 이하인 반복의 비율: %.3f\n",
            ci[1], ci[2], mean(boot[, "NetCost"] <= 0)))
cat(sprintf("참값(효과 200만 원, 5년): MVPF = %.2f\n",
            { pv <- sum(200 / (1 + r)^(1:5)); (1 - tau) * pv / (cost - tau * pv) }))

# ---- ③ 효과 지속 기간 가정에 따른 민감도 --------------------------
cat("\n== ③ 효과 지속 기간 가정별 MVPF ==\n")
for (h in c(5, 10, 20, 25)) {
  e <- mvpf_calc(earn, treat, horizon = h)
  bh <- t(replicate(300, { i <- sample.int(n, n, replace = TRUE); mvpf_calc(earn[i, ], treat[i], horizon = h) }))
  cat(sprintf("%2d년: 순비용 %6.1f, MVPF %s, 순비용<=0 비율 %.2f\n", h, e["NetCost"],
              ifelse(is.finite(e["MVPF"]), sprintf("%6.2f", e["MVPF"]), "  무한대"), mean(bh[, "NetCost"] <= 0)))
}

# ---- 기본 가정 점검 ------------------------------------------------
cat("\n== 기본 가정 점검 ==\n")
bal <- t.test(person ~ treat)        # 배정 전 특성(개인 소득 수준)의 균형 확인
cat(sprintf("배정 전 소득 수준의 집단 차이 p = %.3f (무작위 배정 확인)\n", bal$p.value))
fit1 <- lm(earn[, 1] ~ treat)
r2 <- residuals(fit1)^2; bp_p <- summary(lm(r2 ~ treat))$coefficients[2, 4]   # Breusch-Pagan(처치 하나) 근사
cat(sprintf("1년 차 소득 회귀의 이분산 점검 p = %.3f; 부트스트랩은 이분산과 연도 간 상관을 함께 반영한다\n", bp_p))
cat(sprintf("\n실행 환경: %s (기본 패키지만 사용)\n", R.version.string))
