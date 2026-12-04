# 제10장 복습 문제와 더 읽을거리

> 『계량 인과추론』 제10장 「회귀단절설계」의 보조 자료입니다. 종이책 장 끝의 ‘▶ 복습 문제와 더 읽을거리: 보조 웹 10장’에서 이 자료를 안내합니다.

## 복습 문제

1. 회귀단절설계를 정의하는 세 요소는 무엇인가? 학년 등록생 수에 따라 학급을 나누는 마이모니데스 규칙에서 세 요소를 각각 짚고, 이 설계가 샤프인지 퍼지인지 설명하라.
2. 샤프 회귀단절설계에서는 추가적인 숨은 선택($B_3$)이 없지만 공통 분포범위는 전혀 없다. 두 진술이 각각 무슨 뜻인지, 그리고 이것이 추정대상(누구의 효과인가)에 어떤 의미를 갖는지 설명하라.
3. 연속성 가정이 무너지는 두 가지 상황을 예로 들고, 각 상황을 자료로 점검하는 방법을 하나씩 제시하라.
4. 전역 4차 다항식으로 효과를 추정하면 안 되는 이유 세 가지는 무엇인가? [R Lab 10.1](rlab_10_1.md)의 그림을 이용해 설명하라.
5. MSE 최적 대역폭을 쓰고 관례적 신뢰구간(추정치 ± 1.96 × 표준오차)을 보고하면 어떤 문제가 생기는가? 편의보정 강건 신뢰구간은 이 문제를 어떻게 해결하는가?
6. 어떤 장학금의 자격 문턱에서 실제 수혜율이 30%에서 70%로 뛰고, 다음 학기 성적이 2점 뛰었다. 퍼지 회귀단절의 효과 추정치를 계산하고, 그 값이 누구의 효과인지 설명하라. 수혜율이 30%에서 35%로만 뛰었다면 어떤 문제가 생기는가?
7. 밀도 검정과 공변량 균형 검정을 모두 통과한 연구를 심사한다고 하자. 이것만으로 설계가 타당하다고 볼 수 없는 이유 두 가지와, 추가로 요구할 정보를 제시하라.
8. [현장 10.1]의 교훈을 이용해, 한국의 연령 기준 정책(예: 65세)을 회귀단절로 평가하기 전에 확인해야 할 사항 세 가지를 쓰라.

## 더 읽을거리

- Cattaneo, M. D., Idrobo, N., & Titiunik, R. (2020). *A practical introduction to regression discontinuity designs: Foundations*. Cambridge University Press. 이 장의 표준 절차(그림, 국소선형 추정, 편의보정 추론, 반증 검정)를 R·Stata 코드와 함께 설명한 실무 입문서. 속편인 *Extensions*(2024)는 국소 무작위화, 퍼지, 다중 문턱을 다룬다.
- Lee, D. S., & Lemieux, T. (2010). Regression discontinuity designs in economics. *Journal of Economic Literature, 48*(2), 281–355. 회귀단절을 ‘국소 무작위 실험’으로 보는 관점과 경제학 응용을 정리한 고전적 개관.
- Cattaneo, M. D., & Titiunik, R. (2022). Regression discontinuity designs. *Annual Review of Economics, 14*, 821–851. 연속성과 국소 무작위화의 두 틀, 추정·추론·확장의 최근 흐름을 정리한 개관.
- Cattaneo, M. D., Titiunik, R., & Vazquez-Bare, G. (2017). Comparing inference approaches for RD designs: A reexamination of the effect of Head Start on child mortality. *Journal of Policy Analysis and Management, 36*(3), 643–681. 이 장의 R Lab 자료로 여러 추론 방법을 비교한 정책분석 학술지 논문. 재현 코드가 공개되어 있다.
- Chaplin, D., Cook, T. D., Zurovac, J., Coopersmith, J. S., Finucane, M. M., Vollmer, L., & Morris, R. E. (2018). The internal and external validity of the regression discontinuity design: A meta-analysis of 15 within-study comparisons. *Journal of Policy Analysis and Management, 37*(2), 403–429. 회귀단절과 실험을 같은 문턱에서 비교한 연구들의 메타분석.

---
[← 제10장 자료 목록](README.md) · [전체 목록](../README.md)
