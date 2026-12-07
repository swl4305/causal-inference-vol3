# ==============================================================================
# 『계량 인과추론』 제8장 [R Lab 8.3] 매칭 추정치는 얼마나 큰 숨은 편의를 견디는가:
#                                     NSW 직업훈련 자료의 Rosenbaum Γ
# ------------------------------------------------------------------------------
# 실습 단계
#   ① 7장 [R Lab 7.1]과 같은 방식으로 성향점수 매칭(1:1 최근접, 캘리퍼 0.2)을 한다
#   ② 짝지은 처치·비교 집단의 1978년 소득 차이에 Wilcoxon 부호순위 검정을 적용하고,
#      Γ를 1부터 키워 가며 p값의 상한을 계산한다(Rosenbaum 경계)
#   ③ p값의 상한이 0.05를 처음 넘는 Γ(결론이 흔들리기 시작하는 지점)를 찾는다
#   ④ 그 Γ를 증폭(Rosenbaum & Silber, 2009)해, 처치 쪽 연관 Λ와 결과 쪽 연관 Δ의 조합으로 읽는다
# 자료: MatchIt 패키지에 들어 있는 lalonde 자료(NSW 처치집단 185명 + CPS-3 비교 집단 429명).
#       7장 [R Lab 7.1]과 같은 자료다.
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch08_rlab_8_3_output.txt와 대조). 매칭 결과는 MatchIt 판에 따라 조금 달라질 수 있다.
# ==============================================================================

# ---- 0. 패키지 설치와 불러오기 ----------------------------------------------
pkgs <- c("MatchIt", "rbounds")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")  # 없으면 설치
}
suppressPackageStartupMessages(library(MatchIt))   # 성향점수 매칭
suppressPackageStartupMessages(library(rbounds))   # Rosenbaum 경계

set.seed(2026)
data("lalonde", package = "MatchIt")
d <- lalonde
d$black  <- as.numeric(d$race == "black")    # 인종을 0/1 변수로 바꾼다
d$hispan <- as.numeric(d$race == "hispan")
xs <- c("age", "educ", "black", "hispan", "married", "nodegree", "re74", "re75")
f_ps <- as.formula(paste("treat ~", paste(xs, collapse = " + ")))

# ---- 1. 성향점수 매칭(8장과 같은 설정) ---------------------------------------
m_out <- matchit(f_ps, data = d, method = "nearest", distance = "glm",
                 link = "linear.logit", caliper = 0.2, ratio = 1)
mm <- m_out$match.matrix                  # 행: 처치 단위, 값: 짝지은 비교 단위
keep <- !is.na(mm[, 1])                   # 짝을 찾은 처치 단위만
yt <- d[rownames(mm)[keep], "re78"]       # 처치 단위의 1978년 소득
yc <- d[mm[keep, 1], "re78"]              # 짝지은 비교 단위의 1978년 소득
cat("짝을 찾은 처치집단:", sum(keep), "명 / 185명\n")
cat("짝 안의 1978년 소득 차이(처치 − 비교) 평균:", round(mean(yt - yc)), "달러",
    "| 중앙값:", round(median(yt - yc)), "달러\n")

# ---- 2. Rosenbaum 경계: Γ별 p값의 범위 ---------------------------------------
# psens(): Wilcoxon 부호순위 검정의 한쪽 p값이 Γ에 따라 가질 수 있는 하한과 상한
ps <- psens(yt, yc, Gamma = 2, GammaInc = 0.1)
cat("\n[Rosenbaum 경계] '훈련 효과 없음' 가설의 한쪽 p값 범위(Wilcoxon 부호순위 검정)\n")
cat(sprintf("  %5s %10s %10s\n", "Γ", "p 하한", "p 상한"))
for (i in seq_len(nrow(ps$bounds))) {
  cat(sprintf("  %5.1f %10.4f %10.4f\n", ps$bounds[i, 1], ps$bounds[i, 2], ps$bounds[i, 3]))
}

# ---- 3. 결론이 흔들리기 시작하는 Γ -------------------------------------------
fine <- psens(yt, yc, Gamma = 3, GammaInc = 0.01)$bounds
g_star <- fine[which(fine[, 3] > 0.05)[1], 1]
cat("\n[붕괴점] p값의 상한이 0.05를 처음 넘는 Γ:", g_star, "\n")

# ---- 4. 증폭: 같은 Γ를 (Λ, Δ)의 조합으로 읽기 ---------------------------------
# Γ = (ΛΔ + 1) / (Λ + Δ)  →  Δ = (ΓΛ − 1) / (Λ − Γ)   (Λ > Γ일 때)
amp <- function(G, L) (G * L - 1) / (L - G)
L_eq <- g_star + sqrt(g_star^2 - 1)          # Λ = Δ인 경우
cat("[증폭] Γ =", g_star, "에 해당하는 (Λ, Δ) 조합의 예\n")
for (L in c(1.5, 2, 3)) if (L > g_star) cat(sprintf("  Λ = %.2f  ↔  Δ = %.2f\n", L, amp(g_star, L)))
cat(sprintf("  Λ = Δ = %.2f\n", L_eq))

cat("\n[실행 환경]", R.version.string, "| MatchIt", as.character(packageVersion("MatchIt")),
    "| rbounds", as.character(packageVersion("rbounds")), "\n")
