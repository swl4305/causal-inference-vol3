# ==============================================================================
# 『계량 인과추론』 제8장 [AI Lab 8.2] 언어모형이 계산한 E-value를 검증하기
# ------------------------------------------------------------------------------
# 언어모형에게 E-value 계산을 맡긴 뒤, 그 답을 이 스크립트의 결과와 대조한다.
#   ① 위험비: VanderWeele & Ding(2017)의 모유수유 예(RR 3.9, 95% CI 1.8–8.7)
#   ② 위험비가 1보다 작은 경우: 같은 논문의 백혈병 예(RR 0.80, 95% CI 0.71–0.91)
#   ③ 위험률비(HR), 결과가 흔한 경우: Choi & Bae(2025)의 간접흡연–대사증후군(HR 1.15, 1.02–1.27,
#      추적 기간 중 발생률 50.1%) — 드문 결과 공식과 흔한 결과 공식의 차이를 확인
# 자료: 논문에 보고된 요약 수치만 쓴다.
# 본문에는 코드를 싣지 않았다. 실행 결과는 ch08_ailab_8_2_output.txt와 대조한다.
# ==============================================================================

if (!requireNamespace("EValue", quietly = TRUE)) install.packages("EValue", repos = "https://cloud.r-project.org")  # 없으면 설치
suppressPackageStartupMessages(library(EValue))

show <- function(lab, m) {
  cat(sprintf("%-46s 점추정치 E-value %.2f | 신뢰구간 E-value %.2f\n",
              lab, m["E-values", "point"], min(m["E-values", c("lower", "upper")], na.rm = TRUE)))
}
show("① RR 3.9 (1.8–8.7)", evalues.RR(3.9, 1.8, 8.7))
show("② RR 0.80 (0.71–0.91)", evalues.RR(0.80, 0.71, 0.91))
show("③ HR 1.15 (1.02–1.27), 드문 결과로 처리", evalues.HR(1.15, 1.02, 1.27, rare = TRUE))
show("③ HR 1.15 (1.02–1.27), 흔한 결과로 처리", evalues.HR(1.15, 1.02, 1.27, rare = FALSE))

cat("\n[실행 환경]", R.version.string, "| EValue", as.character(packageVersion("EValue")), "\n")
