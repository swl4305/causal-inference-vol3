# =====================================================================
# 『계량 인과추론』 제14장  R Lab 14.1
# 불안은 뉴스 프레임의 효과를 매개하는가: 인과 매개효과의 추정과 민감도 분석
#
# 실습 단계
#   ① 이민 뉴스 프레이밍 실험 자료(framing)를 불러오고, 전통적 계수곱 방식으로
#      간접효과를 계산한다(비교 기준).
#   ② 매개변수 모형과 결과 모형을 적합한 뒤, 시뮬레이션 알고리즘(mediate)으로
#      평균 인과 매개효과(ACME), 평균 직접효과(ADE), 총효과를 추정한다.
#      처치와 매개변수의 상호작용을 넣은 모형도 함께 추정한다.
#   ③ 매개변수-결과 사이에 관찰되지 않은 교란이 있을 때 결론이 얼마나
#      버티는지 민감도 분석(medsens)으로 확인한다.
#
# 자료의 성격: mediation 패키지에 들어 있는 공개 자료
#   (Brader, Valentino & Suhay, 2008의 무작위 실험).
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch14_rlab_14_1_output.txt와 대조). 시뮬레이션을 쓰므로 난수 씨앗을
# 고정했다. 패키지 판이 다르면 마지막 자리 숫자가 조금 다를 수 있다.
# 실행 환경(책): R 4.5.3, mediation 4.5.1, sandwich 3.1.3, lmtest 0.9.40, car 3.1.5
# =====================================================================

# ---- 0. 패키지 설치와 불러오기 ------------------------------------------
# 처음 한 번만 설치된다. 이미 설치되어 있으면 건너뛴다.
for (p in c("mediation", "sandwich", "lmtest", "car")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
}
suppressPackageStartupMessages({
  library(mediation)  # 인과 매개분석: mediate(), medsens()
  library(sandwich)   # 이분산에 강건한 표준오차
  library(lmtest)     # coeftest(), bptest()
  suppressMessages(library(car))  # vif(): 다중공선성 점검
})
options(warn = 1)
options(digits = 4)

# ---- ① 자료 불러오기와 전통적 계수곱 ----------------------------------------
data("framing", package = "mediation")   # 패키지에 든 실험 자료를 불러온다
# treat    : 처치(1 = 이민의 비용을 부정적으로 다루고 라틴계 이민자가 등장하는 기사.
#            원 실험은 2x2 요인설계였고, 이 칸과 나머지 세 칸을 비교한다)
# emo      : 매개변수(실험 중 느낀 불안 등 부정적 감정의 척도, 3-12점)
# cong_mesg: 결과(반이민 메시지를 의원에게 보내 달라고 요청하면 1)
# age, educ, gender, income: 처치 전 공변량
cat("== ① 자료와 전통적 계수곱 ==\n")
cat("표본 크기:", nrow(framing), " 처치집단:", sum(framing$treat), "\n")
cat("편지 요청 비율(통제/처치):",
    round(tapply(framing$cong_mesg, framing$treat, mean), 3), "\n")

# 전통적 방식: 선형 회귀 두 개로 a(처치 -> 매개)와 b(매개 -> 결과)를 구해 곱한다
a_fit <- lm(emo ~ treat + age + educ + gender + income, data = framing)
b_fit <- lm(cong_mesg ~ emo + treat + age + educ + gender + income, data = framing)
a <- coef(a_fit)["treat"]; b <- coef(b_fit)["emo"]
cat("a(처치->불안):", round(a, 3), " b(불안->편지):", round(b, 3),
    " 계수곱 a*b:", round(a * b, 3), " 직접효과(c'):", round(coef(b_fit)["treat"], 3), "\n")

# ---- ② 인과 매개분석: 시뮬레이션 알고리즘 ----------------------------------
# 매개변수 모형: 불안을 처치와 처치 전 공변량으로 설명하는 선형 회귀
med.fit <- lm(emo ~ treat + age + educ + gender + income, data = framing)
# 결과 모형: 편지 동의(0/1)를 매개변수, 처치, 공변량으로 설명하는 프로빗
out.fit <- glm(cong_mesg ~ emo + treat + age + educ + gender + income,
               data = framing, family = binomial("probit"))

set.seed(2026)                         # 시뮬레이션 결과를 고정한다
med.out <- mediate(med.fit, out.fit, treat = "treat", mediator = "emo",
                   robustSE = TRUE, sims = 1000)
cat("\n== ② 인과 매개분석(상호작용 없음) ==\n")
print(summary(med.out))

# 처치와 매개변수의 상호작용을 허용한 결과 모형
out.fit.int <- glm(cong_mesg ~ emo * treat + age + educ + gender + income,
                   data = framing, family = binomial("probit"))
set.seed(2026)
med.int <- mediate(med.fit, out.fit.int, treat = "treat", mediator = "emo",
                   robustSE = TRUE, sims = 1000)
cat("\n== ② 인과 매개분석(처치x매개 상호작용) ==\n")
print(summary(med.int))
set.seed(2026)
cat("\n상호작용 검정(ACME(처치) - ACME(통제)):\n")
print(test.TMint(med.int, conf.level = .95))

# ---- 기본 가정 점검 -------------------------------------------------------
cat("\n== 기본 가정 점검 ==\n")
cat("결과 모형 VIF:\n"); print(round(vif(out.fit), 2))
cat("매개변수 모형 Breusch-Pagan 검정:\n"); print(bptest(med.fit))
cat("매개변수 모형 처치계수(HC2 강건 표준오차):\n")
print(coeftest(med.fit, vcov = vcovHC(med.fit, type = "HC2"))["treat", ])

# ---- ③ 민감도 분석 ---------------------------------------------------------
# rho: 매개변수 모형과 결과 모형 오차항의 상관. 0이면 순차적 무시가능성의
# 둘째 부분이 성립한다. rho를 -0.9부터 0.9까지 0.1씩 바꾸며 ACME를 다시 계산한다.
set.seed(2026)
sens.out <- suppressWarnings(  # 패키지 내부의 배열 연산 경고(결과와 무관)를 숨긴다
  medsens(med.out, rho.by = 0.1, effect.type = "indirect", sims = 100))
cat("\n== ③ 민감도 분석 ==\n")
print(summary(sens.out))
