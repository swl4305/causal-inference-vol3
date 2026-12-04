# 제14장 복습 문제와 더 읽을거리

> 『계량 인과추론』 제14장 「인과 매개분석: 효과는 어떤 경로로 생기는가」의 보조 자료입니다. 종이책 장 끝의 ‘▶ 복습 문제와 더 읽을거리: 보조 웹 14장’에서 이 자료를 안내합니다.

## 복습 문제

1. 조절변수와 매개변수의 차이를 측정 시점과 처치의 영향이라는 기준으로 설명하고, 직업훈련 사업에서 각각의 예를 하나씩 들라.
2. 14.2.1의 가상의 예에서 훈련을 받았지만 자격증을 따지 못했다면 소득이 170만 원이었다고 하자. 자연 직접효과와 자연 간접효과는 각각 얼마인가? 이때 $Y_i(1, M_i(0))$이 왜 관찰될 수 없는지 설명하라.
3. 통제 직접효과와 자연 직접효과가 답하는 정책 질문의 차이를 들고, 처치유발 교란요인이 있을 때 둘 가운데 무엇이 식별되는지 이유와 함께 쓰라.
4. ‘처치를 무작위로 배정했으므로 매개분석의 결과도 인과적이다’라는 주장의 문제를 순차적 무시가능성의 두 부분으로 나누어 설명하라.
5. [R Lab 14.1](rlab_14_1.md)에서 총효과는 유의하지 않은데 간접효과는 유의했다. 이런 결과가 나올 수 있는 이유를 설명하고, 이 상황에서 매개 비율을 보고하면 왜 안 되는지 쓰라.
6. 민감도 분석에서 ‘$\rho = 0.3$이면 ACME가 0이 된다’는 결과를 정책 보고서 독자에게 어떻게 설명하겠는가? 관찰된 공변량을 이용한 비교 기준을 하나 제안하라.
7. WorkAdvance 연구에서 도구변수 추정치(56센트)가 통제집단의 횡단면 관계(23센트)보다 훨씬 컸다. 저자들이 이 차이를 어떻게 해석했는지, 그리고 측정오차가 왜 그 해석의 한계가 되는지 설명하라.
8. 대리지수의 대리 가정을 매개분석의 언어로 바꾸어 설명하고, 이 가정을 점검하는 방법을 하나 제시하라.

## 더 읽을거리

- Keele, L., Tingley, D., & Yamamoto, T. (2015). Identifying mechanisms behind policy interventions via causal mediation analysis. *Journal of Policy Analysis and Management, 34*(4), 937–963. 정책평가 연구자를 위한 인과 매개분석 입문이며, Perry 사업과 JOBS II로 식별·추정·민감도 분석을 차례로 보여 준다.
- VanderWeele, T. J. (2016). Mediation analysis: A practitioner’s guide. *Annual Review of Public Health, 37*, 17–32. 교란 가정, 상호작용, 측정오차, 민감도 분석을 실무 관점에서 짧게 정리했다.
- Nguyen, T. Q., Schmid, I., & Stuart, E. A. (2021). Clarifying causal mediation analysis for the applied researcher: Defining effects based on what we want to learn. *Psychological Methods, 26*(2), 255–271. 연구 질문에 맞는 추정대상을 고르는 법을 쉬운 말로 설명한다.
- Imai, K., Tingley, D., & Yamamoto, T. (2013). Experimental designs for identifying causal mechanisms. *Journal of the Royal Statistical Society: Series A, 176*(1), 5–51. 매개변수까지 움직이는 실험 설계를 제안하고, 함께 실린 토론에서 쟁점을 볼 수 있다.
- Athey, S., Chetty, R., Imbens, G. W., & Kang, H. (2026). The surrogate index: Combining short-term proxies to estimate long-term treatment effects more rapidly and precisely. *Review of Economic Studies, 93*(4), 2284–2312. 대리지수의 가정과 검증을 GAIN 실험으로 보여 준다.

---
[← 제14장 자료 목록](README.md) · [전체 목록](../README.md)
