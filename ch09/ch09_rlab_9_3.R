# ==============================================================================
# 『AI 시대 정책평가 시리즈 제3권: 계량 인과추론』
# 제9장 도구변수와 LATE
# R Lab 9.3 「약한 도구는 무엇을 망가뜨리는가」 (9.8절)
# ------------------------------------------------------------------------------
# 실습 단계
#   ① 비관찰 교란 U가 처치 D와 결과 Y에 함께 영향을 주는 가상 자료를 만든다.
#      참 효과는 1이다. 도구 Z의 강도를 강·중·약(1단계 F 기대값 약 100, 10, 2)
#      으로 바꾸고, 약한 도구 10개를 한꺼번에 쓰는 경우도 만든다.
#   ② 경우마다 1,000번 반복해 OLS와 2SLS를 추정하고, 통상적인 95% 신뢰구간
#      (Wald: 추정치 ± 1.96 x 표준오차)과 Anderson-Rubin(AR) 신뢰구간이
#      참값 1을 실제로 몇 % 포함하는지 센다.
#   ③ 표본 하나를 골라 ivmodel 패키지의 AR 검정과 직접 계산한 값을 대조하고,
#      강한 도구와 약한 도구에서 AR 신뢰구간이 어떻게 다른지 본다.
#
# 자료의 성격: 가상 자료(시뮬레이션). set.seed로 결과를 고정한다.
#
# 기호
#   실제 처치 D, 도구 Z, 결과 Y, 비관찰 교란 U
#   자료 생성: D = Z x pi + U + 0.5 x e_D,   Y = 1 x D + U + 0.5 x e_Y
#              Z, U, e_D, e_Y는 모두 서로 독립인 표준정규분포
#              -> 1단계 오차와 결과식 오차의 상관 = 0.8 (내생성이 강한 상황)
#   집중 모수 mu2 = n x pi^2 / Var(U + 0.5 e_D) = n x pi^2 / 1.25 (도구 정보의 총량)
#   1단계 F의 기대값은 대략 1 + mu2 / K (K = 도구 개수)
#
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch09_rlab_9_3_output.txt와 대조).
# ==============================================================================

# ---- 0. 패키지 설치와 불러오기 ------------------------------------------------
if (!requireNamespace("ivmodel", quietly = TRUE)) install.packages("ivmodel", repos = "https://cloud.r-project.org")
suppressPackageStartupMessages(library(ivmodel))  # ③의 AR 검정 대조용

set.seed(20261102)   # 난수 고정: 누가 돌려도 같은 결과
n    <- 500          # 표본 크기
R    <- 1000         # 반복 횟수
beta <- 1            # 참 효과

# ---- ① 자료 생성 함수 --------------------------------------------------------
# mu2(도구 정보 총량)와 K(도구 개수)를 주면 표본 하나를 만든다.
gen <- function(mu2, K) {
  pi_j <- sqrt(1.25 * mu2 / (n * K))         # 도구 하나당 1단계 계수
  Z <- matrix(rnorm(n * K), n, K)            # 도구 K개
  U <- rnorm(n)                              # 비관찰 교란
  D <- drop(Z %*% rep(pi_j, K)) + U + 0.5 * rnorm(n)  # 처치: Z와 U가 함께 결정
  Y <- beta * D + U + 0.5 * rnorm(n)         # 결과: U가 Y에도 영향 -> OLS 편의
  list(Y = Y, D = D, Z = Z)
}

# ---- ② 표본 하나에서 OLS, 2SLS, Wald 구간, AR 검정을 계산하는 함수 ----------
one <- function(s) {
  K  <- ncol(s$Z)
  Yc <- s$Y - mean(s$Y); Dc <- s$D - mean(s$D)    # 평균을 빼서 절편을 없앤다
  Zc <- scale(s$Z, scale = FALSE)
  qz <- qr(Zc)                                     # Z 위로의 투영 준비
  b_ols <- sum(Dc * Yc) / sum(Dc^2)                # OLS
  Dh <- qr.fitted(qz, Dc)                          # 1단계 적합값
  df <- n - K - 1
  F1 <- (sum(Dh^2) / K) / (sum((Dc - Dh)^2) / df)  # 1단계 F
  b_iv <- sum(Dh * Yc) / sum(Dh * Dc)              # 2SLS
  e  <- Yc - b_iv * Dc                             # 2단계 잔차(실제 D 사용)
  se <- sqrt(sum(e^2) / (n - 2) / sum(Dh^2))       # 2SLS 통상 표준오차
  wald_in <- abs(b_iv - beta) <= 1.96 * se         # Wald 구간이 참값을 포함?
  e0 <- Yc - beta * Dc                             # 참값에서의 '잔차'
  e0h <- qr.fitted(qz, e0)
  AR <- (sum(e0h^2) / K) / (sum((e0 - e0h)^2) / df)  # AR 통계량(H0: 효과=1)
  crit <- qf(0.95, K, df)
  c(F = F1, ols = b_ols, iv = b_iv,
    wald = wald_in,
    ar = AR <= crit,          # AR 구간이 참값을 포함?(= H0을 기각하지 않음)
    ar_inf = F1 < crit)       # 1단계 F가 임계값보다 작으면 AR 구간은 무한히 길다
}

# ---- 실험 설계: 도구 강도 4가지 -----------------------------------------------
design <- data.frame(
  label = c("강한 도구", "중간 도구", "약한 도구", "약한 도구 10개"),
  K     = c(1, 1, 1, 10),
  mu2   = c(99, 9, 1, 9))          # 1단계 F 기대값: 약 100, 10, 2, 1.9
design$EF <- 1 + design$mu2 / design$K

t0 <- Sys.time()
res <- lapply(seq_len(nrow(design)), function(i) {
  out <- t(replicate(R, one(gen(design$mu2[i], design$K[i]))))  # R번 반복
  c(F = mean(out[, "F"]), ols = mean(out[, "ols"]), iv = median(out[, "iv"]),
    wald = mean(out[, "wald"]), ar = mean(out[, "ar"]), ar_inf = mean(out[, "ar_inf"]))
})
res <- as.data.frame(do.call(rbind, res))
res$rel <- (res$iv - beta) / (res$ols - beta)   # 2SLS 편의가 OLS 편의의 몇 배인가
secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))

# 한글 폭을 고려해 칸을 맞추는 함수(한글 1자 = 2칸)
padw <- function(x, w, right = TRUE) {
  sp <- strrep(" ", pmax(0, w - nchar(x, type = "width")))
  if (right) paste0(sp, x) else paste0(x, sp)
}

cat("==============================================================\n")
cat(" R Lab 9.3  약한 도구는 무엇을 망가뜨리는가\n")
cat("==============================================================\n")
cat(sprintf("가상 자료: n = %d, 경우마다 %s번 반복, 참 효과 = %g\n",
            n, format(R, big.mark = ","), beta))
cat("자료 생성: D = Z*pi + U + 0.5*e_D,  Y = 1*D + U + 0.5*e_Y  (U = 비관찰 교란)\n")
cat("          두 식 오차의 상관 = 0.8 (OLS는 참값 1보다 크게 치우친다)\n")
cat("\n[①②] 도구 강도별 결과\n")
hdr <- c("경우", "K", "기대F", "평균F", "OLS평균", "2SLS중앙값",
         "편의비", "Wald포함", "AR포함", "AR무한")
wid <- c(15, 3, 6, 7, 8, 11, 7, 9, 7, 7)
cat(paste0("  ", padw(hdr[1], wid[1], FALSE),
           paste(mapply(padw, hdr[-1], wid[-1]), collapse = ""), "\n"))
for (i in seq_len(nrow(design))) {
  v <- c(sprintf("%d", design$K[i]), sprintf("%.1f", design$EF[i]),
         sprintf("%.1f", res$F[i]), sprintf("%.3f", res$ols[i]),
         sprintf("%.3f", res$iv[i]), sprintf("%.2f", res$rel[i]),
         sprintf("%.3f", res$wald[i]), sprintf("%.3f", res$ar[i]),
         sprintf("%.3f", res$ar_inf[i]))
  cat(paste0("  ", padw(design$label[i], wid[1], FALSE),
             paste(mapply(padw, v, wid[-1]), collapse = ""), "\n"))
}
cat("  편의비 = (2SLS 중앙값 - 1) / (OLS 평균 - 1): 0이면 편의 없음, 1이면 OLS만큼 치우침\n")
cat("  Wald포함·AR포함 = 95% 신뢰구간이 참값 1을 포함한 비율(명목 0.950)\n")
cat("  AR무한 = AR 신뢰구간이 한쪽 또는 양쪽으로 끝없이 열린 비율\n")

# ---- ③ 표본 하나로 AR 검정 대조와 AR 신뢰구간 모양 보기 ----------------------
fmt_ci <- function(ci) {                    # ivmodel의 AR 신뢰구간을 글자로
  f <- function(x) ifelse(is.infinite(x), ifelse(x > 0, "+Inf", "-Inf"), sprintf("%.3f", x))
  paste(apply(ci, 1, function(r) sprintf("[%s, %s]", f(r[1]), f(r[2]))), collapse = " U ")
}
cat("\n[③] 표본 하나씩 뽑아 AR 신뢰구간 보기(ivmodel::AR.test로 대조)\n")
for (i in c(1, 3)) {
  s  <- gen(design$mu2[i], design$K[i])
  my <- one(s)
  m  <- ivmodel(Y = s$Y, D = s$D, Z = s$Z)               # 절편은 자동 포함
  a  <- AR.test(m, beta0 = beta)
  cat(sprintf("  %s: 1단계 F = %.1f, 2SLS = %.3f\n", design$label[i], my["F"], my["iv"]))
  cat(sprintf("    AR 검정(H0: 효과=1) p = %.3f (직접 계산과 같은 판정: %s)\n",
              a$p.value, ifelse((a$p.value > 0.05) == as.logical(my["ar"]), "예", "아니오")))
  cat(sprintf("    AR 95%% 신뢰구간 = %s\n", fmt_ci(a$ci)))
}
# 반복 계산에 걸린 시간은 콘솔에만 알린다(출력 파일과 대조할 때 달라지지 않도록)
message(sprintf("반복 계산 시간: 약 %.0f초", secs))
