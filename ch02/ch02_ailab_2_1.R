# ==============================================================
# 제3권 제2장 AI Lab 2.1  LLM은 보이지 않는 잠재적 결과를 채울 수 있는가
#   LLM 예측만 쓰는 "실리콘 표본"과, 사람 표본에 LLM 예측을 보조 정보로 더하는
#   "혼합 표본 설계"(Broska, Howes, & van Loon, 2025의 예측강화 추론)를 비교한다.
# 이 실습은 실제 LLM을 호출하지 않는다. LLM의 예측을 흉내 낸 가상 자료를 쓴다.
#   - 가상 LLM은 사람의 반응을 어느 정도 맞히지만(상관이 있음)
#     처치효과를 실제의 약 두 배로 예측한다(Ashokkumar 외, 2026, p. 116의 관찰을 흉내 냄).
# 기본 R만 사용하므로 별도 패키지 설치가 필요 없다.
# 본문에는 코드를 싣지 않았다. 이 파일을 RStudio에서 열어 처음부터 끝까지 실행하면
# 본문 상자에 실린 출력이 그대로 나온다(같은 폴더의 *_output.txt와 대조).
# ==============================================================

set.seed(2026)                       # 누가 실행해도 같은 결과가 나오도록 난수의 시작점을 고정

TAU   <- 0.30                        # 사람에게 나타나는 참 처치효과(가상)
n_h   <- 200                         # 사람 응답자 수(무작위로 절반씩 처치·통제)
N_llm <- 4000                        # LLM에게 물어볼 가상 응답자 수(절반씩 처치·통제)

# 한 사람(또는 가상 응답자)의 특성과 결과를 만드는 함수
make_people <- function(n) {
  x  <- rnorm(n)                                 # 응답자 특성(나이·이념 등을 한 숫자로 줄인 것)
  d  <- rep(0:1, length.out = n)                 # 처치 배정: 절반씩
  y  <- x + TAU * d + rnorm(n)                   # 사람의 실제 응답(Y(1) 또는 Y(0) 중 하나)
  # 가상 LLM의 예측: 특성은 잘 반영하지만 처치효과를 두 배로 부풀리고, 자기 잡음이 있다
  f  <- x + 2 * TAU * d + rnorm(n, 0, 0.5)
  data.frame(x, d, y, f)
}

# 한 번의 연구에서 세 가지 추정치와 95% 신뢰구간을 계산한다
one_study <- function() {
  H <- make_people(n_h)                          # 사람 표본: y와 f를 모두 안다
  L <- make_people(N_llm)                        # LLM 표본: f만 쓴다(y는 실제로 관찰할 수 없음)
  # (가) 사람만: 처치·통제 평균 차이
  est_h <- mean(H$y[H$d == 1]) - mean(H$y[H$d == 0])
  se_h  <- sqrt(var(H$y[H$d == 1]) / sum(H$d == 1) + var(H$y[H$d == 0]) / sum(H$d == 0))
  # (나) LLM만(실리콘 표본): 예측값의 평균 차이
  est_l <- mean(L$f[L$d == 1]) - mean(L$f[L$d == 0])
  se_l  <- sqrt(var(L$f[L$d == 1]) / sum(L$d == 1) + var(L$f[L$d == 0]) / sum(L$d == 0))
  # (다) 혼합 표본(예측강화 추론): 집단별로
  #     사람 평균 − λ × (사람에 대한 LLM 예측 평균 − LLM 표본의 예측 평균)
  #     λ는 분산이 가장 작아지도록 자료에서 정한다(λ = 0이면 사람만 쓰는 추정과 같다)
  pp <- function(k) {
    h <- H[H$d == k, ]; l <- L[L$d == k, ]
    n <- nrow(h); N <- nrow(l)
    lam <- cov(h$y, h$f) / ((1 + n / N) * var(h$f))
    m <- mean(h$y) - lam * (mean(h$f) - mean(l$f))
    v <- var(h$y - lam * h$f) / n + lam^2 * var(l$f) / N
    c(m, v)
  }
  p1 <- pp(1); p0 <- pp(0)
  est_p <- p1[1] - p0[1]; se_p <- sqrt(p1[2] + p0[2])
  c(est_h = est_h, se_h = se_h, est_l = est_l, se_l = se_l, est_p = est_p, se_p = se_p)
}

R   <- 1000                                       # 같은 연구를 1,000번 되풀이한다
sim <- t(replicate(R, one_study()))
cover <- function(est, se) mean(abs(est - TAU) <= 1.96 * se)   # 95% 구간이 참값을 포함한 비율

out <- data.frame(
  방법      = c("(가) 사람만(n = 200)", "(나) LLM만(N = 4,000)", "(다) 혼합 표본(사람 200 + LLM 4,000)"),
  평균추정치 = round(c(mean(sim[, "est_h"]), mean(sim[, "est_l"]), mean(sim[, "est_p"])), 3),
  추정치의SD = round(c(sd(sim[, "est_h"]), sd(sim[, "est_l"]), sd(sim[, "est_p"])), 3),
  평균SE     = round(c(mean(sim[, "se_h"]), mean(sim[, "se_l"]), mean(sim[, "se_p"])), 3),
  포함률     = round(c(cover(sim[, "est_h"], sim[, "se_h"]), cover(sim[, "est_l"], sim[, "se_l"]),
                       cover(sim[, "est_p"], sim[, "se_p"])), 3)
)
cat("참 처치효과 =", TAU, "\n")
print(out, row.names = FALSE)

# 사람 응답과 LLM 예측의 상관(혼합 표본의 이득을 정하는 값)
H <- make_people(n_h)
cat("사람 응답과 LLM 예측의 상관 =", round(cor(H$y, H$f), 3), "\n")
