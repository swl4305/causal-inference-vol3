# ============================================================
# 『계량 인과추론』 제12장 R Lab 12.1
# 합성 캘리포니아 만들기: 가중치, 사전 적합, 위약(placebo) 추론
# ------------------------------------------------------------
# 실습 단계
#  ① 39개 주의 1970–2000년 1인당 담배 판매량 자료를 읽는다.
#  ② 1970–1988년(처치 전 19년)의 판매량을 가장 잘 따라가도록
#     38개 공여 주의 가중치(0 이상, 합 1)를 구해 '합성 캘리포니아'를 만든다.
#  ③ 38개 공여 주에 차례로 가짜 처치를 주는 위약 검정으로
#     사후/사전 평균제곱예측오차(MSPE) 비의 순위와 p값을 구한다.
# 자료: synthdid 패키지(Arkhangelsky 외, 2021)에 실린 california_prop99.csv
#       (원자료는 Abadie, Diamond & Hainmueller, 2010의 담배 판매 자료).
#       보조 사이트에서 이 스크립트와 함께 내려받는다.
# 주의: 원 논문(ADH, 2010)은 소득·가격 같은 공변량도 예측변수로 썼다.
#       이 실습은 결과 변수(사전 판매량)만 맞추므로 가중치와 추정치가 원 논문과 조금 다르다.
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch12_rlab_12_1_output.txt와 대조).
# ============================================================

# --- 0. 패키지 준비: 없으면 설치하고 불러온다 ---
if (!requireNamespace("quadprog", quietly = TRUE)) install.packages("quadprog", repos = "https://cloud.r-project.org")
library(quadprog)   # 가중치를 구하는 2차 계획법(quadratic programming) 풀이기

# --- 1. 자료 읽기 ---
dat <- read.csv("california_prop99.csv", sep = ";")   # 열: State, Year, PacksPerCapita, treated
Y <- with(dat, tapply(PacksPerCapita, list(State, Year), mean))  # 행=주(39), 열=연도(31) 행렬
years <- as.integer(colnames(Y))
pre  <- years <= 1988            # 처치 전: 1970–1988 (19년)
post <- years >= 1989            # 처치 후: 1989–2000 (12년)
treated <- "California"
donors  <- setdiff(rownames(Y), treated)   # 공여 집단: 나머지 38개 주

# --- 2. 합성통제 가중치 함수 ---
# 처치 단위의 사전 결과 y1 (길이 T0)과 공여 단위의 사전 결과 Y0 (T0 x J)을 받아
# ||y1 - Y0 w||^2 를 최소화하는 w (w >= 0, sum(w) = 1)를 구한다.
sc_weights <- function(y1, Y0) {
  J <- ncol(Y0)
  D <- crossprod(Y0) + diag(1e-8, J)       # 2차항 행렬(수치 안정을 위해 아주 작은 값을 더함)
  d <- crossprod(Y0, y1)                   # 1차항 벡터
  A <- cbind(rep(1, J), diag(J))           # 제약: 합 = 1, 각 가중치 >= 0
  b <- c(1, rep(0, J))
  w <- solve.QP(D, d, A, b, meq = 1)$solution
  w[w < 1e-6] <- 0                         # 아주 작은 값은 0으로 정리
  w / sum(w)
}

# --- 3. 합성 캘리포니아 ---
w <- sc_weights(Y[treated, pre], t(Y[donors, pre]))
names(w) <- donors
synth <- as.vector(t(Y[donors, ]) %*% w)   # 연도별 합성 캘리포니아의 판매량
gap   <- Y[treated, ] - synth             # 실제 - 합성 = 연도별 효과 추정치

cat("== 합성 캘리포니아의 가중치(0보다 큰 주만) ==\n")
print(round(sort(w[w > 0], decreasing = TRUE), 3))

rmspe_pre <- sqrt(mean(gap[pre]^2))
cat(sprintf("\n사전 적합: 1970–1988 RMSPE = %.2f갑\n", rmspe_pre))
cat(sprintf("1988년: 실제 %.1f, 합성 %.1f\n", Y[treated, "1988"], synth[years == 1988]))
cat(sprintf("2000년: 실제 %.1f, 합성 %.1f, 차이 %.1f갑\n",
            Y[treated, "2000"], synth[years == 2000], gap[years == 2000]))
cat(sprintf("1989–2000 평균 차이(사후 평균 효과) = %.1f갑\n", mean(gap[post])))

# --- 4. 위약(placebo) 검정: 공여 주에 차례로 가짜 처치를 준다 ---
ratio_of <- function(g) mean(g[post]^2) / mean(g[pre]^2)   # 사후 MSPE / 사전 MSPE
ratios <- c(California = ratio_of(gap))
placebo_gaps <- list()
for (s in donors) {
  others <- setdiff(donors, s)                 # 캘리포니아는 위약 공여 집단에서 뺀다
  ws <- sc_weights(Y[s, pre], t(Y[others, pre]))
  g  <- Y[s, ] - as.vector(t(Y[others, ]) %*% ws)
  placebo_gaps[[s]] <- g
  ratios[s] <- ratio_of(g)
}
rank_ca <- rank(-ratios)[["California"]]
cat(sprintf("\n사후/사전 MSPE 비: 캘리포니아 = %.1f, 39개 주 가운데 %d위\n",
            ratios[["California"]], rank_ca))
cat(sprintf("위약 p값 = %d/%d = %.3f\n", rank_ca, length(ratios), rank_ca / length(ratios)))
cat("MSPE 비 상위 5개 주:\n"); print(round(head(sort(ratios, decreasing = TRUE), 5), 1))

# --- 5. 그림 자료 저장(본문 그림 12-1, 12-2용) ---
write.csv(data.frame(year = years, california = Y[treated, ], synthetic = synth, gap = gap),
          "ch12_rlab_12_1_path.csv", row.names = FALSE)
pg <- do.call(rbind, lapply(names(placebo_gaps), function(s)
  data.frame(state = s, year = years, gap = placebo_gaps[[s]],
             pre_rmspe = sqrt(mean(placebo_gaps[[s]][pre]^2)))))
write.csv(pg, "ch12_rlab_12_1_placebo.csv", row.names = FALSE)
cat("\n그림용 자료 저장: ch12_rlab_12_1_path.csv, ch12_rlab_12_1_placebo.csv\n")
cat("\n실행 환경: ", R.version.string, ", quadprog ", as.character(packageVersion("quadprog")), "\n", sep = "")
