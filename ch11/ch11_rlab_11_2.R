# =====================================================================
# 『계량 인과추론』 제11장 [R Lab 11.2]
# 실험이 판정한 이중차분: 효과가 0이어야 하는 비교에서 추정량 비교하기
#
# 실습 단계
#   ① NSW 실험의 통제집단(직업훈련을 받지 않은 사람들)과 CPS 비교집단을
#      묶는다. 두 집단 모두 훈련을 받지 않았으므로 참값은 0이다.
#   ② 단순 이중차분, 공변량을 넣은 회귀, 결과 회귀(OR), 역확률가중(IPW, Abadie 방식),
#      이중강건(DR) 이중차분으로 '효과'를 추정한다. 0과의 차이가 편의의 추정치다.
#   ③ 배정 전 특성의 차이와 성향점수의 분포(공통 분포범위)를 확인한다.
#
# 자료: DRDID 패키지의 nsw_long(LaLonde 자료의 NSW 표본과 CPS 비교집단,
#       1975년=처치 전, 1978년=처치 후). 실제 관측 자료다.
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch11_rlab_11_2_output.txt와 대조).
# =====================================================================

# ---- 0. 패키지 준비 ----
pkgs <- c("DRDID", "sandwich", "lmtest")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
}
library(DRDID)     # 이중강건 이중차분(Sant'Anna & Zhao, 2020)
library(sandwich)
library(lmtest)

data("nsw_long")
f0 <- function(x) formatC(x, format = "f", digits = 0, big.mark = ",")
f2 <- function(x) formatC(x, format = "f", digits = 2)

# ---- ① 평가 표본: NSW 실험 통제집단(treated == 0) + CPS 비교집단(sample == 2) ----
ev <- subset(nsw_long, treated == 0 | sample == 2)
ev$post <- as.numeric(ev$year == 1978)   # 1978년이 처치 후 시점
cat("[자료] 사람 수: NSW 통제집단", sum(ev$experimental == 1 & ev$post == 0),
    "| CPS 비교집단", sum(ev$experimental == 0 & ev$post == 0),
    "(각 2개 시점)\n\n")

# 집단·시기별 평균 소득
mm <- tapply(ev$re, list(집단 = ifelse(ev$experimental == 1, "NSW 통제", "CPS"),
                         시점 = ev$year), mean)
cat("[평균 실질소득(달러)] 1975 = 처치 전, 1978 = 처치 후\n")
for (g in c("NSW 통제", "CPS")) {
  cat(sprintf("  %s: 1975 %s | 1978 %s | 변화 %s\n", g,
              f0(mm[g, "1975"]), f0(mm[g, "1978"]),
              f0(mm[g, "1978"] - mm[g, "1975"])))
}
cat("\n")

# ---- ② 다섯 가지 추정 ----
xf <- ~ age + educ + black + married + nodegree + hisp + re74   # 처치 전 특성
res <- list()

# (a) 단순 이중차분: 공변량 없이 집단×시점 회귀, 사람 단위 군집 SE
a <- lm(re ~ experimental * post, data = ev)
ca <- coeftest(a, vcov = vcovCL(a, cluster = ~ id))
res[["(a) 단순 DiD"]] <- c(ca["experimental:post", 1], ca["experimental:post", 2])

# (b) 공변량을 더한 회귀(실무에서 흔한 방식)
b <- lm(update(re ~ experimental * post, paste("~ . +", as.character(xf)[2])),
        data = ev)
cb <- coeftest(b, vcov = vcovCL(b, cluster = ~ id))
res[["(b) 공변량 추가 회귀"]] <- c(cb["experimental:post", 1], cb["experimental:post", 2])

# (c)~(e) DRDID 패키지의 조건부 평행추세 추정량(패널 자료)
fit <- function(fun, ...) {
  o <- fun(yname = "re", tname = "year", idname = "id", dname = "experimental",
           xformla = xf, data = ev, panel = TRUE, ...)
  c(o$ATT, o$se)
}
res[["(c) 결과 회귀(OR)"]]   <- fit(ordid)
res[["(d) 역확률가중(IPW)"]] <- fit(ipwdid, normalized = TRUE)   # Abadie(2005)의 IPW, 가중치를 1로 정규화
res[["(e) 이중강건(DR)"]]   <- fit(drdid, estMethod = "imp")

cat("[추정] 참값은 0(두 집단 모두 훈련을 받지 않음). 추정치 = 기준치(0)와의 차이(편의의 추정치)\n")
for (k in names(res)) {
  e <- res[[k]]
  cat(sprintf("  %s: 추정치 %s | SE %s | 95%% CI [%s, %s]\n", k,
              f0(e[1]), f0(e[2]), f0(e[1] - 1.96 * e[2]), f0(e[1] + 1.96 * e[2])))
}
cat("\n")

# ---- ③ 배정 전 특성 차이와 성향점수 분포 ----
base <- subset(ev, post == 0)
cat("[배정 전 특성 평균] NSW 통제 | CPS\n")
for (v in c("age", "educ", "black", "nodegree", "re74")) {
  cat(sprintf("  %s: %s | %s\n", v,
              f2(mean(base[base$experimental == 1, v])),
              f2(mean(base[base$experimental == 0, v]))))
}
ps <- glm(update(experimental ~ 1, paste("~", as.character(xf)[2])),
          family = binomial, data = base)
p  <- fitted(ps)
cat(sprintf("\n[성향점수] NSW 통제의 최솟값 %s | CPS 중 그 값 이상인 사람 %d명(전체 %d명), 0.01 미만인 CPS %d명\n",
            formatC(min(p[base$experimental == 1]), format = "g", digits = 3),
            sum(p[base$experimental == 0] >= min(p[base$experimental == 1])),
            sum(base$experimental == 0),
            sum(p[base$experimental == 0] < 0.01)))

# 처치집단(NSW 통제)과 비교집단(CPS)의 성향점수 분포를 함께 보고,
# ATT용 가중치 p/(1-p)가 소수의 CPS 응답자에게 몰리는지 확인한다
pc <- p[base$experimental == 0]                 # CPS의 성향점수
w  <- pc / (1 - pc)                             # ATT 추정에서 비교집단에 주는 가중치
ess <- sum(w)^2 / sum(w^2)                      # 가중치의 유효 표본 크기(Kish)
top <- sum(sort(w, decreasing = TRUE)[1:100]) / sum(w)   # 상위 100명의 가중치 비중
cat(sprintf("  성향점수 중앙값: NSW 통제 %s | CPS %s\n",
            formatC(median(p[base$experimental == 1]), format = "f", digits = 3),
            formatC(median(pc), format = "f", digits = 4)))
cat(sprintf("  CPS 가중치의 유효 표본 크기 %s명(전체 %d명) | 가중치 상위 100명의 비중 %s%%\n",
            f0(ess), length(pc), formatC(100 * top, format = "f", digits = 1)))

cat("\n실행 환경:", R.version.string, "| DRDID", as.character(packageVersion("DRDID")),
    "| sandwich", as.character(packageVersion("sandwich")),
    "| lmtest", as.character(packageVersion("lmtest")), "\n")
