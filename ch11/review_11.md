# 제11장 복습 문제와 더 읽을거리

> 『계량 인과추론』 제11장 「이중차분법: 2×2에서 시차 도입과 사건연구까지」의 보조 자료입니다. 종이책 장 끝의 ‘▶ 복습 문제와 더 읽을거리: 보조 웹 11장’에서 이 자료를 안내합니다.

## 복습 문제

### 2×2 이중차분과 평행추세(11.1–11.9절)

1. 표 11-1의 네 칸 평균으로 이중차분 추정치를 계산하고, 그것이 누구의 어떤 효과인지 한 문장으로 쓰라. 위약 비교 행이 0에 가깝다는 것은 무엇을 말해 주며, 무엇을 말해 주지 못하는가?
2. 전후 비교가 효과를 잘못 추정하는 세 가지 이유를 들고, 각각에 대해 이중차분이 해결하는 것과 해결하지 못하는 것을 구분하라.
3. 평행추세가 처치집단과 비교집단의 처음 수준이 같을 것을 요구하지 않는 이유를 식 (11.2)로 설명하라. 그런데도 수준 차이를 설명해야 하는 이유는 무엇인가?
4. [주의 11.1]의 예에서 수준과 로그의 이중차분이 다른 이유를 설명하라. 결과가 월평균 소득인 사업을 평가할 때 어느 척도를 주 분석으로 할지 정하는 근거를 제시하라.
5. 2×2에서 1차 차분, 고정효과, 이원고정효과 회귀가 같은 추정치를 주는 이유를 설명하라. 고정효과 회귀가 의존하는 두 가지 동태적 가정을 쓰고, 직업훈련 평가에서 각 가정이 깨지는 예를 들라.
6. [R Lab 11.2](rlab_11_2.md)에서 공변량을 회귀에 더해도 추정치가 바뀌지 않은 이유는 무엇인가? 조건부 평행추세 추정량과 참값의 차이에 공통 분포범위, 조건부 평행추세, 모형 명세가 어떻게 관련될 수 있는지 논의하고, 이를 구별하려면 무엇을 더 확인해야 하는지 설명하라.
7. 어떤 연구가 “처치 전 추세 차이가 유의하지 않으므로(p = 0.4) 평행추세 가정이 성립한다”고 썼다. 이 문장의 문제를 두 가지 지적하고, 대신 보고해야 할 것을 제시하라.
8. 한 광역시만 새 교통 정책을 시행했고 나머지 광역시 다섯 곳을 비교집단으로 삼아 개인 자료 10만 명으로 이중차분을 했다. 보통의 표준오차와 광역시 단위 군집강건 표준오차가 각각 왜 적절하지 않은지 설명하고, 대안을 제시하라.

### 시차 도입과 사건연구(11.10–11.17절)

9. 표 11-3의 다섯 연구가 서로 다른 결론에 이른 이유를 「무엇과 무엇을 비교했는가」, 「효과를 어떻게 요약했는가」, 「도입 시점을 어떻게 기록했는가」로 나누어 설명하라.
10. 그림 11-2의 자료에서 2014년 코호트의 2018년 집단-시점 평균처치효과를 끝내 처치받지 않은 단위로 추정하는 2×2 비교를 말로 쓰라. 같은 효과를 아직 처치받지 않은 단위로 추정하면 어떤 코호트가 비교집단이 되며, 필요한 가정은 어떻게 달라지는가?
11. 표 11-4에서 지역 A의 효과가 도입 첫해 1, 둘째 해 1로 일정하다면 두 2×2 이중차분과 TWFE 계수는 각각 얼마인가? 이 계산이 Goodman-Bacon(2021)의 결론과 어떻게 이어지는지 설명하라.
12. [R Lab 11.3](rlab_11_3.md)에서 금지된 비교만 음수인데도 깨끗한 비교의 평균(1.571, 1.526)이 참값(1.880)보다 작은 이유를 TWFE의 가중치로 설명하라.
13. 대체 추정량과 Callaway–Sant'Anna 추정량(끝내 처치받지 않은 단위 비교)은 반사실을 채우는 데 쓰는 정보가 어떻게 다른가? 대체 추정량이 더 정밀할 수 있는 이유와, 그 대가로 필요한 가정을 설명하라.
14. 어떤 연구가 「사건연구의 처치 전 계수가 모두 유의하지 않으므로 평행추세가 성립한다」고 썼다. [R Lab 11.4](rlab_11_4.md)의 민감도 분석 결과를 예로 이 문장의 문제를 지적하고, 대신 보고해야 할 것을 제시하라.
15. 1장 [현장 1.1]의 노인일자리사업 연구는 2004·2005·2006년에 처음 참여한 세 코호트를 비교한 코호트 순차설계이다. 이 설계를 이 장의 기준으로 다시 점검한다면, 비교집단의 정의, 추정대상, 효과의 동태와 관련해 무엇을 확인하겠는가?
16. 처치 단위가 시·도 다섯 곳인 정책을 Callaway–Sant'Anna 추정량으로 평가했다. 새 추정량을 썼으므로 표준오차 문제가 해결되었다고 말할 수 없는 이유를 설명하고 대안을 제시하라.

## 더 읽을거리

- Roth, J., Sant'Anna, P. H. C., Bilinski, A., & Poe, J. (2023). What's trending in difference-in-differences? A synthesis of the recent econometrics literature. *Journal of Econometrics, 235*(2), 2218–2244. 2×2 이중차분의 가정에서 출발해 시차 도입, 평행추세 완화, 추론의 최근 문헌을 정리한 개관. 이 장 전체(2×2에서 시차 도입까지)를 잇는 지도로 읽기 좋다.
- Wing, C., Simon, K., & Bello-Gómez, R. A. (2018). Designing difference in difference studies: Best practices for public health policy research. *Annual Review of Public Health, 39*, 453–469. 공중보건 정책 연구를 예로 이중차분 설계의 실무 지침을 정리한 개관.
- Duflo, E. (2001). Schooling and labor market consequences of school construction in Indonesia: Evidence from an unusual policy experiment. *American Economic Review, 91*(4), 795–813. 여는 사례의 원 논문. 2×2 표, 위약 코호트, 회귀 확장, 도구변수 추정으로 이어지는 전개가 이중차분 논문의 모범이다.
- Kahn-Lang, A., & Lang, K. (2020). The promise and pitfalls of differences-in-differences: Reflections on *16 and Pregnant* and other applications. *Journal of Business & Economic Statistics, 38*(3), 613–620. 수준 차이의 설명, 척도의 정당화, 사전추세 검정의 한계를 응용 논쟁을 통해 짚은 짧은 글.
- MacKinnon, J. G., Nielsen, M. Ø., & Webb, M. D. (2023). Cluster-robust inference: A guide to empirical practice. *Journal of Econometrics, 232*(2), 272–299. 군집강건 추론과 와일드 군집 부트스트랩의 실무 지침.
- Goodman-Bacon, A. (2021). Difference-in-differences with variation in treatment timing. *Journal of Econometrics, 225*(2), 254–277. TWFE 계수를 2×2 비교의 가중평균으로 분해한 논문. 11.12절의 출발점이다.
- Callaway, B., & Sant'Anna, P. H. C. (2021). Difference-in-differences with multiple time periods. *Journal of Econometrics, 225*(2), 200–230. 집단-시점 평균처치효과와 집계를 정식화하고, 조건부 평행추세 아래의 추정과 추론을 제시한 논문. [R Lab 11.4](rlab_11_4.md)의 mpdta 자료가 이 논문에서 왔다.
- Rambachan, A., & Roth, J. (2023). A more credible approach to parallel trends. *The Review of Economic Studies, 90*(5), 2555–2591. 평행추세 위반을 허용하는 민감도 분석과 강건 추론. 11.15절과 [R Lab 11.4](rlab_11_4.md)의 근거이다.
- de Chaisemartin, C., & D'Haultfœuille, X. (2023). Two-way fixed effects and differences-in-differences with heterogeneous treatment effects: A survey. *The Econometrics Journal, 26*(3), C1–C30. 이질적 효과 아래 TWFE의 문제와 대안 추정량을 개관하고, 표 11-3의 이혼법 자료를 다시 분석한 글.
- Baker, A., Callaway, B., Cunningham, S., Goodman-Bacon, A., & Sant'Anna, P. H. C. (2026). Difference-in-differences designs: A practitioner's guide. *Journal of Economic Literature, 64*(2), 498–557. 공변량, 가중치, 여러 시점, 시차 도입을 하나의 틀로 정리한 실무 지침.

---
[← 제11장 자료 목록](README.md) · [전체 목록](../README.md)
