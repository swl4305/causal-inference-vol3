# [보충 15.1] 설문으로 측정한 효과, 행정 자료로 측정한 효과: 미국 평가기관들의 경험

> 『계량 인과추론』 제15장 「AI와 실증연구: AI가 만든 변수, 워크플로·재현성, 논문 쓰기」의 보조 자료입니다. 종이책 본문 15.5.2에서 이 자료를 안내합니다.

측정 도구가 효과 추정을 바꾸는 문제는 AI 이전부터 정책평가의 오랜 과제였다. 미국의 고용·훈련 사업 평가는 소득과 고용을 두 방식으로 측정해 왔다. 평가를 위해 따로 하는 설문과, 고용주가 실업보험 기관에 신고하는 임금 기록 같은 행정 자료이다. 두 자료를 함께 쓴 사회실험 8건을 검토한 Barnow & Greenberg(2015)는 둘 사이에 중요한 득실이 있다고 정리했다. 행정 자료는 훨씬 싸지만 모든 소득을 포괄하지 못하고 원하는 기간을 다루지 못할 수 있으며, 설문은 이런 문제를 피하도록 설계할 수 있지만 무응답과 보고의 오류가 생긴다. 이들은 오류가 처치집단과 통제집단에 고르게 퍼질 수도, 한쪽에 치우칠 수도 있다고 보았고, 설문 자료를 쓴 평가가 대개 더 큰 효과를, 때로는 훨씬 더 큰 효과를 찾는다고 보고했다.

두 자료가 같은 효과를 보여 줄 때도 있었다. 직업훈련파트너십법(JTPA) 평가의 12개 현장 자료를 비교한 Kornfeld & Bloom(1999)은 두 자료로 추정한 효과가 대체로 비슷했지만, 설문에서 보고된 평균 소득은 행정 자료의 소득보다 높았다고 보고했다. 그러나 다른 결론을 낸 경우도 많다. MDRC가 평가한 뉴욕시의 두 조건부 현금이전 사업(Family Rewards, Work Rewards)에서는 두 사업 모두 설문 자료로는 고용 효과가 양수였지만 행정 자료로는 유의한 효과가 없었다(Yang & Hendra, 2018). 저자들의 분석으로는 Family Rewards는 주로 실업보험이 적용되지 않는 일자리의 고용을 늘렸고, Work Rewards의 양의 설문 효과는 일부 설문 무응답 편의 때문이었다. 서로 다른 원인이 설문에서만 나타나는 양의 효과라는 같은 결과를 낳은 것이다. Mathematica의 직업훈련 바우처 실험을 분해한 Moore 외(2018)는 두 자료의 평균 소득 차이는 고용 보고의 차이에서, 효과 추정치의 차이는 두 자료 모두에서 고용된 사람의 소득 보고 차이에서 주로 나왔다고 보고했다. Abt Associates의 의료직업훈련 사업(HPOG 1.0) 평가 자료를 쓴 Harvill 외(2025)에서는 고용 효과는 자료에 따라 다르지 않았지만, 소득 효과는 행정 자료에서 양수, 설문에서는 확인되지 않아 설문 쪽 효과가 더 크게 나오곤 했던 기존 연구와 반대 방향이었다.

이 경험의 교훈은 두 가지이다. 하나는 어느 자료도 참값이 아니라는 것이다. 다른 하나는 측정 방식의 차이가 처치와 얽힐 때, 곧 사업이 실업보험이 적용되지 않는 일자리로 사람들을 이끌거나 처치집단의 응답률이 달라질 때 효과 추정이 달라진다는 것이다. 이는 종이책 15.5.2의 표 15-5에서 마지막 행, 곧 차등 측정오차에 해당한다. Yang과 Hendra가 결론에서 권한 것처럼, 서로 다른 약점을 가진 자료를 함께 써서 결론을 맞추어 보는 삼각검증이 필요하다.

정책학 연구라면 무엇을 측정해야 하는가? ① 결과를 AI든 행정 자료든 하나의 도구로만 측정한다면, 그 도구가 놓치는 사람과 일자리가 처치집단과 통제집단에서 같은 비율인지 따로 확인해야 한다. 사업이 그 비율을 바꾼다면 효과가 측정 방식에서 생길 수 있다. ② 가능하면 일부 표본에서 두 번째 측정 도구(설문, 현장 확인, 사람의 판정)를 함께 써서 측정 도구 사이의 차이를 집단별로 비교해야 한다. 이것이 종이책 15.6절에서 말하는 검증 표본의 출발점이다. ③ 한국의 고용보험 자료처럼 행정 자료로 효과를 추정할 때도, 고용보험이 적용되지 않는 특수고용·플랫폼 노동으로의 이동이 사업의 효과일 수 있다는 점을 보고서에 밝혀야 한다.

### 참고문헌

Barnow, B. S., & Greenberg, D. (2015). Do estimated impacts on earnings depend on the source of the data used to measure them? Evidence from previous social experiments. *Evaluation Review, 39*(2), 179–228. https://doi.org/10.1177/0193841X14564154

Harvill, E. L., Peck, L. R., & Walton, D. (2025). Do administrative and survey data tell the same impact story? *Journal of Human Resources, 60*(3), 1019–1053. https://doi.org/10.3368/jhr.0120-10673R2

Kornfeld, R., & Bloom, H. S. (1999). Measuring program impacts on earnings and employment: Do unemployment insurance wage reports from employers agree with surveys of individuals? *Journal of Labor Economics, 17*(1), 168–197. https://doi.org/10.1086/209917

Moore, Q., Perez-Johnson, I., & Santillano, R. (2018). Decomposing differences in impacts on survey- and administrative-measured earnings from a job training voucher experiment. *Evaluation Review, 42*(5–6), 515–549. https://doi.org/10.1177/0193841X18799434

Yang, E., & Hendra, R. (2018). The importance of using multiple data sources in policy assessments: Lessons from two conditional cash transfer programs in New York City. *Evaluation Review, 42*(5–6), 550–574. https://doi.org/10.1177/0193841X18799820

---
[← 제15장 자료 목록](README.md) · [전체 목록](../README.md)
