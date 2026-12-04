# 제15장 복습 문제와 더 읽을거리

> 『계량 인과추론』 제15장 「AI와 실증연구: AI가 만든 변수, 워크플로·재현성, 논문 쓰기」의 보조 자료입니다. 종이책 장 끝의 ‘▶ 복습 문제와 더 읽을거리: 보조 웹 15장’에서 이 자료를 안내합니다.

## 복습 문제

1. 계산 재현성, 강건성, 재현을 구별하라. 계산은 완벽하게 재현되었지만 코드에 오류가 있었던 논문을 예로 들어, 계산 재현을 통과해도 정확성이 보장되지 않는 이유를 설명하고 나머지 두 기준을 평가하려면 무엇이 더 필요한지 쓰라.
2. [R Lab 15.1](rlab_15_1.md)에서 32개 명세의 중앙값이 −0.045로 부호까지 틀린 이유를 설명하라. 이 결과는 ‘명세 곡선의 중앙값을 보고하라’는 권고에 어떤 주의점을 시사하는가?
3. Brodeur 외(2024)에 따르면 사전등록만 있는 연구에서는 p-해킹의 징후가 줄지 않았지만 사전분석계획이 함께 있는 연구에서는 적었다. 둘의 차이가 이런 결과를 낳는 이유를 설명하라.
4. 설명변수의 고전적 측정오차와 결과변수의 고전적 측정오차가 효과 추정치에 미치는 영향은 어떻게 다른가? AI가 판정한 이진 결과변수의 오분류가 두 집단에서 같은 비율이어도 효과가 줄어드는 이유를 식 (15.2)로 설명하라.
5. [R Lab 15.2](rlab_15_2.md)에서 짧은 글에서만 고른 검증 표본으로 보정한 PPI++가 AI 판정을 그대로 쓴 추정보다도 나빠진 이유를 설명하고, 검증 표본을 설계할 때 지켜야 할 원칙을 두 가지 쓰라.
6. [사례 15.3]에서 LLM의 예측이 실제 효과와 상관계수 0.85를 보였는데도 정책 결정의 근거로 쓰기 어려운 이유는 무엇인가? LLM 응답을 쓰면서도 효과의 크기를 믿을 만하게 추정하는 설계를 제안하라.

## 더 읽을거리

- Christensen, G., & Miguel, E. (2018). Transparency, reproducibility, and the credibility of economics research. *Journal of Economic Literature, 56*(3), 920–980. 출판 편의, p-해킹, 사전등록, 자료 공개, 재현을 경제학의 증거로 정리한 종합 리뷰이다.
- Brodeur, A., Mikola, D., Cook, N., Fiala, L., Brailey, T., Briggs, R., de Gendre, A., Dupraz, Y., Gabani, J., Gauriot, R., Haddad, J., Lima, G., Ankel-Peters, J., Dreber, A., Campbell, D., Kattan, L., Marino Fages, D., Mierisch, F., Sun, P., … Zhong, Y. (2026a). Reproducibility and robustness of economics and political science research. *Nature, 652*(8108), 151–156. 상위 학술지 논문 110편의 계산 재현과 강건성을 점검한 대규모 연구로, 재현 점검의 방법과 결과를 함께 보여 준다.
- Angelopoulos, A. N., Bates, S., Fannjiang, C., Jordan, M. I., & Zrnic, T. (2023). Prediction-powered inference. *Science, 382*(6671), 669–674. AI의 예측과 작은 검증 표본을 결합해 타당한 추론을 하는 방법의 출발점이다.
- Ludwig, J., Mullainathan, S., & Rambachan, A. (2025). *Large language models: An applied econometric framework* (NBER Working Paper No. 33344). LLM의 쓰임을 예측 문제와 추정 문제로 나누고, 학습 누수와 검증 표본의 조건을 계량경제학의 언어로 정리한다.

---
[← 제15장 자료 목록](README.md) · [전체 목록](../README.md)
