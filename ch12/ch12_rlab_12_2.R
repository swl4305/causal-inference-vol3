# ============================================================
# 『계량 인과추론』 제12장 R Lab 12.2
# 같은 자료, 네 가지 반사실: 이중차분, 합성통제, 합성 이중차분, 증강 합성통제
# ------------------------------------------------------------
# 실습 단계
#  ① R Lab 12.1과 같은 California 담배 판매 자료(39개 주, 1970–2000)를 읽는다.
#  ② 네 추정량이 각각 '어떤 가중치'로 반사실을 만드는지 계산한다.
#     - 이중차분(DiD): 모든 공여 주와 모든 사전 연도에 같은 가중치
#     - 합성통제(SC): 사전 결과를 맞추는 주 가중치(0 이상, 합 1), 시점 가중치 없음
#     - 합성 이중차분(SDID): 주 가중치(평행 추세를 맞춤, 정칙화) + 시점 가중치
#     - 증강 합성통제(ASCM): SC에 릿지 회귀 결과 모형으로 사전 불일치를 보정
#  ③ 사후 평균 효과 추정치를 한 표로 비교하고, 원 논문(Arkhangelsky 외, 2021, 표 1)
#     의 DiD −27.3, SC −19.6, SDID −15.6과 대조한다.
# 자료: synthdid 패키지의 california_prop99.csv(보조 사이트에서 함께 내려받음).
# 이 스크립트는 원리를 보이려고 추정량을 직접 구현한 교육용 판이다.
# 실무에서는 synthdid, augsynth 패키지를 쓴다(설치와 사용법은 보조 사이트 README 참조).
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch12_rlab_12_2_output.txt와 대조).
# ============================================================

if (!requireNamespace("quadprog", quietly = TRUE)) install.packages("quadprog", repos = "https://cloud.r-project.org")
library(quadprog)

# --- 1. 자료 ---
dat <- read.csv("california_prop99.csv", sep = ";")
Y <- with(dat, tapply(PacksPerCapita, list(State, Year), mean))
years <- as.integer(colnames(Y))
pre <- years <= 1988; post <- !pre
T0 <- sum(pre); T1 <- sum(post)
y1 <- Y["California", ]                         # 처치 단위
Y0 <- Y[rownames(Y) != "California", ]          # 공여 주 38개 (행=주, 열=연도)
J <- nrow(Y0)

# --- 2. 단순 가중치 문제 풀이기: min ||a - B x||^2 + pen*||x||^2, x>=0, sum(x)=1 ---
simplex_ls <- function(a, B, pen = 0, intercept = FALSE) {
  if (intercept) {                       # 절편을 허용하면 평균을 빼고 맞춘다(수준 차이는 무시)
    a <- a - mean(a); B <- sweep(B, 2, colMeans(B))
  }
  k <- ncol(B)
  D <- crossprod(B) + diag(pen + 1e-8, k)
  d <- crossprod(B, a)
  sol <- solve.QP(D, d, cbind(rep(1, k), diag(k)), c(1, rep(0, k)), meq = 1)$solution
  sol[sol < 1e-6] <- 0; sol / sum(sol)
}

# --- 3. 네 추정량 ---
# (가) 이중차분: (처치 단위 사후 평균 - 사전 평균) - (공여 주 사후 평균 - 사전 평균)
did <- (mean(y1[post]) - mean(y1[pre])) - (mean(Y0[, post]) - mean(Y0[, pre]))

# (나) 합성통제: 사전 결과를 맞추는 주 가중치 w, 사후 기간 차이의 평균
w_sc <- simplex_ls(y1[pre], t(Y0[, pre]))
sc   <- mean(y1[post] - colSums(w_sc * Y0[, post]))

# (다) 합성 이중차분(Arkhangelsky 외, 2021의 절차를 따른 단순 구현)
#   주 가중치: 절편 허용(평행이면 충분) + 정칙화 zeta^2 * T0 * ||w||^2
#   zeta = (처치 단위 수 x 사후 기간 수)^(1/4) x (공여 주 사전 1기 변화의 표준편차)
dY <- t(apply(Y0[, pre], 1, diff))
zeta <- (1 * T1)^(1/4) * sd(as.vector(dY))
w_sdid <- simplex_ls(y1[pre], t(Y0[, pre]), pen = zeta^2 * T0, intercept = TRUE)
#   시점 가중치: 공여 주의 '사후 평균'을 사전 연도들의 가중평균(절편 허용)으로 맞춤
lam <- simplex_ls(rowMeans(Y0[, post]), Y0[, pre], intercept = TRUE)
sdid <- (mean(y1[post]) - sum(lam * y1[pre])) -
        sum(w_sdid * (rowMeans(Y0[, post]) - as.vector(Y0[, pre] %*% lam)))

# (라) 증강 합성통제(릿지): SC 반사실 + (처치 단위와 합성의 사전 차이) x 릿지 계수
#   공여 주 자료로 '사후 평균'을 '사전 결과'에 릿지 회귀하고, 그 계수로 사전 불일치를 보정한다.
#   릿지 벌점은 공여 주를 하나씩 빼고 예측하는 교차검증으로 고른다.
Xc <- scale(Y0[, pre], scale = FALSE); ctr <- attr(Xc, "scaled:center")
yc <- rowMeans(Y0[, post])
ridge_coef <- function(X, y, lam) solve(crossprod(X) + diag(lam, ncol(X)), crossprod(X, y - mean(y)))
grid <- 10^seq(1, 6, by = 0.25)
cv <- sapply(grid, function(l) mean(sapply(1:J, function(i) {
  b <- ridge_coef(Xc[-i, ], yc[-i], l)
  (yc[i] - (mean(yc[-i]) + sum((Xc[i, ]) * b)))^2 })))
lam_r <- grid[which.min(cv)]
beta <- ridge_coef(Xc, yc, lam_r)
imbalance <- y1[pre] - colSums(w_sc * Y0[, pre])          # 처치 단위 - 합성의 사전 차이
ascm <- sc - sum(imbalance * beta)                        # 사전 불일치만큼 보정

# --- 4. 결과 비교 ---
res <- data.frame(
  추정량 = c("이중차분(DiD)", "합성통제(SC)", "합성 이중차분(SDID)", "증강 합성통제(ASCM, 릿지)"),
  사후평균효과 = round(c(did, sc, sdid, ascm), 1),
  원논문_표1 = c("-27.3", "-19.6", "-15.6", "—"))
print(res, row.names = FALSE)

cat("\n== 가중치의 모습 ==\n")
cat("SC 주 가중치(>0):\n"); print(round(sort(setNames(w_sc, rownames(Y0))[w_sc > 0], decreasing = TRUE), 3))
cat(sprintf("SDID 주 가중치: 0보다 큰 주 %d개, 최대 %.3f\n", sum(w_sdid > 0), max(w_sdid)))
cat("SDID 시점 가중치(>0):\n"); print(round(setNames(lam, years[pre])[lam > 0], 3))
cat(sprintf("SC의 사전 RMSPE = %.2f, 릿지 벌점(교차검증) = %g\n",
            sqrt(mean(imbalance^2)), lam_r))

write.csv(data.frame(state = rownames(Y0), w_sc = w_sc, w_sdid = w_sdid,
                     w_did = 1 / J), "ch12_rlab_12_2_weights.csv", row.names = FALSE)
cat("\n실행 환경: ", R.version.string, ", quadprog ", as.character(packageVersion("quadprog")), "\n", sep = "")
