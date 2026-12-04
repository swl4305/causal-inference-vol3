# 제12장 복습 문제와 더 읽을거리

> 『계량 인과추론』 제12장 「합성통제법과 그 확장」의 보조 자료입니다. 종이책 장 끝의 ‘▶ 복습 문제와 더 읽을거리: 보조 웹 12장’에서 이 자료를 안내합니다.

## 복습 문제

1. 합성통제의 가중치가 0 이상이고 합이 1이라는 제약은 회귀로 반사실을 만들 때와 비교해 무엇을 막는가? 독일 통일 연구의 회귀 가중치를 예로 설명하라.
2. 요인모형에서 이중차분의 평행추세는 어떤 특수한 경우인가? 합성통제가 평행추세가 의심스러울 때의 대안이 되는 이유를 설명하라.
3. 처치 전 기간이 짧고 결과의 변동이 큰 자료에서 사전 적합이 아주 좋게 나왔다. 이를 왜 의심해야 하는지 ‘과적합’과 ‘공여 집단의 크기’로 설명하라.
4. [R Lab 12.1](rlab_12_1.md)의 위약 p값(3/39)이 원 논문(1/39)과 다른 이유 두 가지를 들고, 이 차이가 위약 검정에 대해 무엇을 알려 주는지 쓰라.
5. 단위가 17개인 자료에서 위약 검정으로 5% 수준의 검정을 할 수 없는 이유는 무엇인가? 이를 보완하는 방법 두 가지를 들라.
6. 증강 합성통제에서 릿지 벌점의 크기는 무엇을 정하는가? 벌점이 아주 클 때와 아주 작을 때 추정량은 각각 무엇에 가까워지는가?
7. 합성 이중차분의 단위 가중치와 시점 가중치는 각각 무엇을 맞추는가? [R Lab 12.2](rlab_12_2.md)의 시점 가중치가 1986–1988년에만 실린 것을 해석하라.
8. [현장 12.2](field_12_2.md)의 연구를 다시 설계한다면 가중치를 정하는 기간, 보고할 표, 추가할 검정을 어떻게 바꾸겠는가?

## 더 읽을거리

- Abadie, A. (2021). Using synthetic controls: Feasibility, data requirements, and methodological aspects. *Journal of Economic Literature*, 59(2), 391–425. 방법을 만든 저자가 쓴 개관으로, 맥락·자료 요건과 진단을 한곳에 모았다.
- Abadie, A., Diamond, A., & Hainmueller, J. (2010). Synthetic control methods for comparative case studies. *Journal of the American Statistical Association*, 105(490), 493–505. 캘리포니아 사례와 위약 추론의 원전.
- Ferman, B., Pinto, C., & Possebom, V. (2020). Cherry picking with synthetic controls. *Journal of Policy Analysis and Management*, 39(2), 510–532. 명세 탐색의 위험을 정책학 학술지에서 다룬 글.
- Arkhangelsky, D., Athey, S., Hirshberg, D. A., Imbens, G. W., & Wager, S. (2021). Synthetic difference-in-differences. *American Economic Review*, 111(12), 4088–4118. 합성통제와 이중차분을 잇는 현재의 표준.
- Arkhangelsky, D., & Imbens, G. W. (2024). Causal models for longitudinal and panel data: A survey. *The Econometrics Journal*, 27(3), C1–C61. 11–12장의 패널 방법 전체를 한 틀로 정리한 개관.

---
[← 제12장 자료 목록](README.md) · [전체 목록](../README.md)
