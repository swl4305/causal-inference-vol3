# ==============================================================
# 『계량 인과추론』 제3장 AI Lab 3.1
# LLM이 만든 인과 그래프 초안을 사람이 검증하기: 조정집합은 그래프에 달려 있다
# --------------------------------------------------------------
# 실습 단계
#  ① 1장 [AI Lab 1.1]의 노인일자리 예(참여 → 의료비)에서, LLM이 내놓을 법한
#     그래프 초안과 사람이 시점·출처를 검증해 고친 그래프를 화살표 목록으로 적는다.
#     (두 그래프 모두 이 책이 만든 가상의 예시다. 실제 LLM의 출력이 아니다.)
#  ② 두 그래프 각각에서 후보 통제 집합이 뒷문 기준을 만족하는지 판정하고,
#     관찰되는 변수만으로 만들 수 있는 최소 조정집합을 모두 찾는다.
#  ③ 고친 그래프가 자료에 남기는 검정 가능한 함의 몇 가지를 d-분리로 확인한다.
# 외부 패키지를 쓰지 않고 d-분리를 직접 계산한다(조상 그래프의 도덕화 방법).
# 같은 계산은 R 패키지 dagitty의 adjustmentSets(), dseparated()로도 할 수 있다.
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch03_ailab_3_1_output.txt와 대조).
# ==============================================================

# --- 0. 그래프 도구: 화살표 목록으로 그래프를 다루는 함수들 ------------
# 그래프는 "원인 -> 결과" 형태의 문자열 벡터로 적는다
make_graph <- function(edges) {
  p <- strsplit(edges, " -> ")
  data.frame(from = sapply(p, `[`, 1), to = sapply(p, `[`, 2), stringsAsFactors = FALSE)
}
parents_of  <- function(g, v) unique(g$from[g$to %in% v])     # 부모 노드
children_of <- function(g, v) unique(g$to[g$from %in% v])     # 자식 노드

ancestors_of <- function(g, v) {          # v와 v의 모든 조상
  out <- v
  repeat { new <- setdiff(parents_of(g, out), out); if (!length(new)) break; out <- c(out, new) }
  out
}
descendants_of <- function(g, v) {        # v의 모든 후손(v 자신 제외)
  out <- character(0); front <- v
  repeat { new <- setdiff(children_of(g, front), c(out, v)); if (!length(new)) break
           out <- c(out, new); front <- new }
  out
}

# d-분리 판정: x와 y가 z를 조건으로 d-분리되면 TRUE
# 방법: {x, y, z}의 조상만 남기고, 같은 자식을 둔 부모끼리 잇고(도덕화),
#       방향을 없앤 뒤 z를 지웠을 때 x에서 y로 가는 길이 없으면 d-분리다
dsep <- function(g, x, y, z = character(0)) {
  keep <- ancestors_of(g, c(x, y, z))
  sg <- g[g$from %in% keep & g$to %in% keep, ]
  und <- unique(rbind(sg, setNames(sg[, 2:1], c("from", "to"))))     # 방향 제거
  for (ch in unique(sg$to)) {                                         # 도덕화
    pa <- unique(sg$from[sg$to == ch])
    if (length(pa) > 1) for (a in pa) for (b in setdiff(pa, a)) und <- rbind(und, data.frame(from = a, to = b))
  }
  und <- und[!(und$from %in% z) & !(und$to %in% z), ]                 # z 제거
  seen <- x; front <- x                                               # 너비 우선 탐색
  repeat { nb <- setdiff(und$to[und$from %in% front], seen); if (!length(nb)) break
           seen <- c(seen, nb); front <- nb }
  !(y %in% seen)
}

# 뒷문 기준: z에 처치의 후손이 없고, 처치에서 나가는 화살표를 지운 그래프에서
#            처치와 결과가 z로 d-분리되면 z는 조정집합이다
backdoor_ok <- function(g, d, y, z) {
  if (any(z %in% descendants_of(g, d))) return(FALSE)
  dsep(g[g$from != d, ], d, y, z)
}

# 관찰 변수 가운데 최소 조정집합을 모두 찾는다(작은 집합부터 차례로 검사)
minimal_sets <- function(g, d, y, observed) {
  cand <- setdiff(observed, c(d, y)); found <- list()
  for (k in 0:length(cand)) {
    if (k == 0) subs <- list(character(0)) else subs <- combn(cand, k, simplify = FALSE)
    for (s in subs) if (backdoor_ok(g, d, y, s) &&
                        !any(sapply(found, function(f) all(f %in% s)))) found[[length(found) + 1]] <- s
  }
  found
}
show_set <- function(s) if (length(s)) paste0("{", paste(s, collapse = ", "), "}") else "{} (통제 없음)"

# --- ① 두 그래프 ---------------------------------------------------
# 변수: D 참여, Y 참여 후 1년 의료비, E 연령, H 참여 전 만성질환 수,
#       A 참여 후 신체활동량, S 사업 지속 여부, Q 지역 사업 정원,
#       W 근로 의욕·사회적 관계망(관찰 안 됨), U 참여 후 건강 충격(관찰 안 됨)
draft <- make_graph(c(        # LLM 초안(가상): 신체활동을 참여 전 교란 요인으로 보고,
  "E -> D", "E -> Y",         # 사업 지속을 결과의 원인으로만 보았으며, W·U·Q를 빠뜨렸다
  "H -> D", "H -> Y",
  "A -> D", "A -> Y",
  "D -> S", "S -> Y",
  "D -> Y"))
revised <- make_graph(c(      # 사람이 시점·제도 문서·선행연구로 검증해 고친 그래프(가상)
  "E -> D", "E -> Y", "E -> H",
  "H -> D", "H -> Y",
  "W -> D", "W -> Y",         # 관찰되지 않는 교란 요인을 더함
  "D -> A", "A -> Y",         # 신체활동은 참여 이후에 생기는 매개변수로 고침
  "D -> S", "U -> S", "U -> Y",  # 사업 지속은 건강 충격의 영향도 받는 충돌자로 고침
  "Q -> D",                   # 제도 문서에서 찾은 지역 정원(처치에만 영향)
  "D -> Y"))
observed <- c("D", "Y", "E", "H", "A", "S", "Q")
cat("[① 그래프] 초안 화살표", nrow(draft), "개, 검증 후 화살표", nrow(revised), "개\n\n")

# --- ② 후보 통제 집합의 판정 ---------------------------------------
cands <- list(c("E", "H"), c("E", "H", "A"), c("E", "H", "S"), c("E", "H", "W"), c("E", "H", "W", "Q"))
res <- data.frame(
  set = sapply(cands, show_set),
  draft_graph = sapply(cands, function(z) backdoor_ok(draft, "D", "Y", z)),
  revised_graph = sapply(cands, function(z) backdoor_ok(revised, "D", "Y", z)))
cat("[② 뒷문 기준 판정(TRUE = 조정집합)]\n"); print(res, row.names = FALSE)

cat("\n[②-1 관찰 변수만으로 만든 최소 조정집합]\n")
md <- minimal_sets(draft, "D", "Y", observed)
mr <- minimal_sets(revised, "D", "Y", observed)
cat("초안 그래프:   ", if (length(md)) paste(sapply(md, show_set), collapse = "; ") else "없음", "\n")
cat("검증 후 그래프:", if (length(mr)) paste(sapply(mr, show_set), collapse = "; ") else "없음", "\n")
mm <- minimal_sets(revised, "D", "Y", c(observed, "W"))
cat("검증 후 그래프에서 W를 측정할 수 있다면:", paste(sapply(mm, show_set), collapse = "; "), "\n")

# --- ③ 검증 후 그래프의 검정 가능한 함의(관찰 변수끼리) -----------------
cat("\n[③ 검증 후 그래프의 d-분리 확인]\n")
chk <- data.frame(
  statement = c("Q _||_ E", "Q _||_ H", "Q _||_ Y | D, E, H", "A _||_ E | D", "S _||_ H | D"),
  dsep = c(dsep(revised, "Q", "E"), dsep(revised, "Q", "H"),
           dsep(revised, "Q", "Y", c("D", "E", "H")),
           dsep(revised, "A", "E", "D"), dsep(revised, "S", "H", "D")))
print(chk, row.names = FALSE)
cat("\n[실행 환경]", R.version.string, "(외부 패키지 사용 안 함)\n")
