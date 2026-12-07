# 제8장 복습 문제와 더 읽을거리

> 『계량 인과추론』 제8장 「민감도 분석과 부분식별」의 보조 자료입니다. 종이책 장 끝의 ‘▶ 복습 문제와 더 읽을거리: 보조 웹 8장’에서 이 자료를 안내합니다.

## 복습 문제

1. 8.1절의 가상 예에서 참여자의 취업률이 70%, 비참여자의 취업률이 50%라면 ATT의 가정 없는 경계와, $0 \le B_3 \le 15$%p일 때의 경계는 각각 얼마인가? 결론이 뒤집히는 $B_3$는 얼마인가?
2. 가정 없는 경계가 언제나 0을 포함하는 이유를 두 빈칸의 관점에서 설명하라. 단조 처치선택(MTS)과 단조 처치반응(MTR)은 각각 경계의 어느 쪽 끝을 움직이는가?
3. 식별집합과 신뢰구간은 어떻게 다른가? 참값을 포함하는 신뢰구간의 임계값이 경계의 폭에 따라 1.645와 1.96 사이에서 정해지는 이유를 설명하라.
4. Rosenbaum의 Γ = 2는 무엇을 뜻하는가? 같은 Γ = 2를 증폭하면 어떤 (Λ, Δ) 조합과 같은가? 왜 Γ만으로는 숨은 요인이 결과와 얼마나 강하게 연관되는지 알 수 없는가?
5. 관찰연구에서 위험비 2.0(95% 신뢰구간 1.2~3.3)을 얻었다. 점추정치와 신뢰구간의 E-value를 계산하고 해석 문장을 써라. 만약 제시된 값이 위험비가 아니라 오즈비나 위험률비라면 무엇을 먼저 확인해야 하는가?
6. 강건성 값(RV) 13.9%와 처치의 편$R^2$ 2.2%는 각각 어떤 질문에 대한 답인가? 회귀계수나 t값을 숨은 요인과 그대로 비교하는 비공식 벤치마킹은 왜 문제가 되는가?
7. Oster의 δ가 3이라는 결과가 부호 반전에도 견고하다고 말할 수 없는 이유를 설명하라.
8. 민감도 분석에서 붕괴점이 작다는 것은 편의가 있다는 증거인가? [R Lab 8.3](rlab_8_3.md)과 [현장 8.1](field_8_1.md)의 결과를 근거로 답하라.

## 더 읽을거리

- Rosenbaum, P. R. (2002). Sensitivity to hidden bias. In *Observational studies* (2nd ed., pp. 105–170). Springer. Γ의 정의, 해석, 여러 검정 통계량에서의 계산을 흡연·납·비타민 C 등의 사례로 보여 준다.
- Richardson, A., Hudgens, M. G., Gilbert, P. B., & Fine, J. P. (2014). Nonparametric bounds and sensitivity analysis of treatment effects. *Statistical Science, 29*(4), 596–618. 경계와 민감도 분석이라는 두 접근을 처치 선택, 주층, 매개, 시간 변화 처치에 걸쳐 비교한다.
- Tamer, E. (2010). Partial identification in econometrics. *Annual Review of Economics, 2*, 167–195. 부분식별의 원리와 추론 방법을 경제학의 관점에서 개관한다.
- VanderWeele, T. J., & Ding, P. (2017). Sensitivity analysis in observational research: Introducing the E-value. *Annals of Internal Medicine, 167*(4), 268–274. E-value의 정의와 계산, 해석 문장의 예를 담았다.
- Cinelli, C., & Hazlett, C. (2020). Making sense of sensitivity: Extending omitted variable bias. *Journal of the Royal Statistical Society: Series B, 82*(1), 39–67. 편$R^2$, 강건성 값, 정식 벤치마킹을 다르푸르 자료로 설명하고 보고 방식을 제안한다.

---
[← 제8장 자료 목록](README.md) · [전체 목록](../README.md)
