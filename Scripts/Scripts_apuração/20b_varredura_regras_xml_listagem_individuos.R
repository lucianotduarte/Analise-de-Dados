# ============================================================
# 20b_varredura_regras_xml_individuo.R
# RGPH4 - Varredura sequencial das regras de universo no XML
# Módulo: indivíduo
# ============================================================
# Objetivo:
# 1. Ler o XML do questionário de indivíduo.
# 2. Identificar todas as variáveis na ordem declarada no XML.
# 3. Para cada variável, localizar a pergunta/bloco onde ela aparece.
# 4. Varrer as regras condicionais anteriores e identificar quais
#    variáveis precedentes podem afetar o preenchimento da variável.
# 5. Produzir arquivos CSV/HTML de diagnóstico para revisão técnica.
#
# Observação metodológica:
# Este script NÃO tenta fechar automaticamente a regra final de universo.
# Ele produz uma tabela auditável com regras candidatas:
# - regras de entrada no bloco/pergunta;
# - regras de salto que podem desviar/bloquear a pergunta;
# - variáveis precedentes mencionadas nessas regras.
# A regra final deve ser revisada antes de ser usada pelo script 21.
# ============================================================

# ------------------------------------------------------------
# 1. Pacotes
# ------------------------------------------------------------

pacotes_necessarios <- c("xml2", "dplyr", "stringr", "readr", "purrr", "tidyr")

for (p in pacotes_necessarios) {
  if (!requireNamespace(p, quietly = TRUE)) {
    stop(paste0("Pacote necessário não instalado: ", p, ". Instale com install.packages('", p, "')."))
  }
}

library(xml2)
library(dplyr)
library(stringr)
library(readr)
library(purrr)
library(tidyr)

# ------------------------------------------------------------
# 2. Caminhos
# ------------------------------------------------------------
arquivo_paths_rgph4 <- file.path(getwd(), "00_paths.R")
if (!file.exists(arquivo_paths_rgph4)) {
  arquivo_paths_rgph4 <- file.path(dirname(getwd()), "Scripts_apuração", "00_paths.R")
}
if (!file.exists(arquivo_paths_rgph4)) {
  arquivo_paths_rgph4 <- "C:/Analise de Dados/Scripts/Scripts_apuração/00_paths.R"
}
if (file.exists(arquivo_paths_rgph4)) {
  source(arquivo_paths_rgph4, encoding = "UTF-8")
}

pasta_xml_questionarios <- if (exists("DIR_XML")) DIR_XML else "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/Documentação/XML"
arquivo_xml_individuo <- file.path(pasta_xml_questionarios, "rgphgb_individuo.xml")

# Alternativa caso o arquivo esteja com acento no nome.
if (!file.exists(arquivo_xml_individuo)) {
  arquivo_xml_individuo <- file.path(pasta_xml_questionarios, "rgphgb_indivíduo.xml")
}

# Alternativa para testes em sandbox.
if (!file.exists(arquivo_xml_individuo) && file.exists("/mnt/data/rgphgb_individuo.xml")) {
  arquivo_xml_individuo <- "/mnt/data/rgphgb_individuo.xml"
}

if (!file.exists(arquivo_xml_individuo)) {
  stop(paste0("XML de indivíduo não encontrado: ", arquivo_xml_individuo))
}

pasta_saida <- if (exists("DIR_OUTPUT_PLAUSIBILIDADE")) file.path(DIR_OUTPUT_PLAUSIBILIDADE, "01_regras_e_dicionarios") else "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/output_plausibilidade_rgph4/01_regras_e_dicionarios"
if (!dir.exists(pasta_saida)) {
  dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)
}

arquivo_saida_variaveis <- file.path(pasta_saida, "varredura_individuo_variaveis_xml.csv")
arquivo_saida_perguntas <- file.path(pasta_saida, "varredura_individuo_perguntas_xml.csv")
arquivo_saida_expressoes <- file.path(pasta_saida, "varredura_individuo_expressoes_condicionais_xml.csv")
arquivo_saida_switch_case <- file.path(pasta_saida, "varredura_individuo_switch_case_xml.csv")
arquivo_saida_aplicabilidade <- file.path(pasta_saida, "varredura_individuo_regras_aplicabilidade_start_false_jump.csv")
arquivo_saida_arestas <- file.path(pasta_saida, "varredura_individuo_arestas_fluxo_xml.csv")
arquivo_saida_regras <- file.path(pasta_saida, "varredura_individuo_regras_candidatas_universo.csv")
arquivo_saida_regras_rds <- file.path(pasta_saida, "varredura_individuo_regras_candidatas_universo.rds")
arquivo_saida_html <- file.path(pasta_saida, "relatorio_varredura_regras_universo_individuo.html")

# ------------------------------------------------------------
# 3. Funções auxiliares
# ------------------------------------------------------------

xml_attr_chr <- function(nodes, atributo) {
  x <- xml2::xml_attr(nodes, atributo)
  x[is.na(x)] <- NA_character_
  x
}

limpar_texto <- function(x) {
  x <- as.character(x)
  x <- stringr::str_replace_all(x, "\\s+", " ")
  stringr::str_trim(x)
}

coalesce_chr <- function(...) {
  x <- dplyr::coalesce(...)
  x[is.na(x)] <- ""
  x
}

extrair_variaveis_expressao <- function(expr) {
  if (is.na(expr) || trimws(expr) == "") return(character())
  m <- stringr::str_match_all(expr, "\\[([A-Za-z0-9_]+)\\]")[[1]]
  if (nrow(m) == 0) return(character())
  unique(m[, 2])
}

traduzir_expressao_para_r <- function(expr) {
  if (is.na(expr) || trimws(expr) == "") return(NA_character_)
  x <- expr
  x <- stringr::str_replace_all(x, "\\[([A-Za-z0-9_]+)\\]", "\\1")
  x <- stringr::str_replace_all(x, regex("\\bn\\.eq\\b", ignore_case = TRUE), "==")
  x <- stringr::str_replace_all(x, regex("\\bn\\.ne\\b", ignore_case = TRUE), "!=")
  x <- stringr::str_replace_all(x, regex("\\bn\\.lt\\b", ignore_case = TRUE), "<")
  x <- stringr::str_replace_all(x, regex("\\bn\\.le\\b|\\bn\\.lte\\b", ignore_case = TRUE), "<=")
  x <- stringr::str_replace_all(x, regex("\\bn\\.gt\\b", ignore_case = TRUE), ">")
  x <- stringr::str_replace_all(x, regex("\\bn\\.ge\\b|\\bn\\.gte\\b", ignore_case = TRUE), ">=")
  x <- stringr::str_replace_all(x, regex("\\beq\\b", ignore_case = TRUE), "==")
  x <- stringr::str_replace_all(x, regex("\\bne\\b", ignore_case = TRUE), "!=")
  x <- stringr::str_replace_all(x, regex("\\bAND\\b|\\band\\b", ignore_case = TRUE), "&")
  x <- stringr::str_replace_all(x, regex("\\bOR\\b|\\bor\\b", ignore_case = TRUE), "|")
  limpar_texto(x)
}

traduzir_expressao_para_base_plausibilidade <- function(expr) {
  if (is.na(expr) || trimws(expr) == "") return(NA_character_)
  x <- expr
  # Conversão operacional para a base de plausibilidade.
  # Por padrão, variáveis referidas no XML são lidas como *_SERVIDOR e
  # convertidas com PL_NUM(). Essa escolha atende às regras numéricas como:
  # [IDADE_INDIVIDUO_EM_ANOS] n.gte 6 -> PL_NUM(IDADE_INDIVIDUO_EM_ANOS_SERVIDOR) >= 6
  x <- stringr::str_replace_all(x, "\\[([A-Za-z0-9_]+)\\]", "PL_NUM(\\1_SERVIDOR)")
  x <- stringr::str_replace_all(x, regex("\\bn\\.eq\\b", ignore_case = TRUE), "==")
  x <- stringr::str_replace_all(x, regex("\\bn\\.ne\\b", ignore_case = TRUE), "!=")
  x <- stringr::str_replace_all(x, regex("\\bn\\.lt\\b", ignore_case = TRUE), "<")
  x <- stringr::str_replace_all(x, regex("\\bn\\.le\\b|\\bn\\.lte\\b", ignore_case = TRUE), "<=")
  x <- stringr::str_replace_all(x, regex("\\bn\\.gt\\b", ignore_case = TRUE), ">")
  x <- stringr::str_replace_all(x, regex("\\bn\\.ge\\b|\\bn\\.gte\\b", ignore_case = TRUE), ">=")
  x <- stringr::str_replace_all(x, regex("\\beq\\b", ignore_case = TRUE), "==")
  x <- stringr::str_replace_all(x, regex("\\bne\\b", ignore_case = TRUE), "!=")
  x <- stringr::str_replace_all(x, regex("\\bAND\\b|\\band\\b", ignore_case = TRUE), "&")
  x <- stringr::str_replace_all(x, regex("\\bOR\\b|\\bor\\b", ignore_case = TRUE), "|")
  limpar_texto(x)
}


normalizar_nome_arquivo <- function(x) {
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
  x <- stringr::str_to_lower(x)
  x <- stringr::str_replace_all(x, "[^a-z0-9]+", "_")
  x <- stringr::str_replace_all(x, "^_+|_+$", "")
  ifelse(is.na(x) | x == "", "sem_nome", x)
}

html_escape <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x
}

pegar_ancestral <- function(node, nome_tag) {
  atual <- xml2::xml_parent(node)
  while (!inherits(atual, "xml_missing")) {
    if (xml2::xml_name(atual) == nome_tag) return(atual)
    atual <- xml2::xml_parent(atual)
  }
  xml2::xml_missing()
}

# ------------------------------------------------------------
# 4. Leitura do XML
# ------------------------------------------------------------

doc <- xml2::read_xml(arquivo_xml_individuo)

# ------------------------------------------------------------
# 5. Dicionário de variáveis na ordem do XML
# ------------------------------------------------------------

var_nodes <- xml2::xml_find_all(doc, ".//*[local-name()='dictionary']/*[local-name()='var']")

variaveis_xml <- tibble::tibble(
  variavel = xml_attr_chr(var_nodes, "id"),
  tipo_xml = xml_attr_chr(var_nodes, "type"),
  question = xml_attr_chr(var_nodes, "question"),
  descricao_variavel = xml_attr_chr(var_nodes, "description"),
  tamanho_xml = suppressWarnings(as.integer(xml_attr_chr(var_nodes, "size"))),
  ordem_xml = suppressWarnings(as.integer(xml_attr_chr(var_nodes, "order")))
) %>%
  mutate(
    descricao_variavel = limpar_texto(descricao_variavel),
    ordem_xml = ifelse(is.na(ordem_xml), dplyr::row_number(), ordem_xml)
  ) %>%
  arrange(ordem_xml, variavel)

# ------------------------------------------------------------
# 6. Perguntas na ordem em que aparecem no XML
# ------------------------------------------------------------

question_nodes <- xml2::xml_find_all(doc, ".//*[local-name()='question']")
block_nodes <- xml2::xml_find_all(doc, ".//*[local-name()='block']")

blocos <- map_dfr(seq_along(block_nodes), function(i) {
  b <- block_nodes[[i]]
  tibble::tibble(
    bloco_pos_xml = i,
    bloco_id = xml2::xml_attr(b, "id"),
    bloco_label = xml2::xml_attr(b, "label"),
    bloco_titulo = limpar_texto(xml2::xml_attr(b, "title")),
    bloco_start = xml2::xml_attr(b, "start")
  )
})

perguntas <- map_dfr(seq_along(question_nodes), function(i) {
  q <- question_nodes[[i]]
  bloco <- pegar_ancestral(q, "block")
  bloco_id <- if (!inherits(bloco, "xml_missing")) xml2::xml_attr(bloco, "id") else NA_character_
  bloco_titulo <- if (!inherits(bloco, "xml_missing")) limpar_texto(xml2::xml_attr(bloco, "title")) else NA_character_
  vars_qitem <- xml2::xml_find_all(q, ".//*[local-name()='qitem'][@var]") %>% xml_attr_chr("var")
  var_pergunta <- xml2::xml_attr(q, "var")
  vars_pergunta <- unique(c(var_pergunta, vars_qitem))
  vars_pergunta <- vars_pergunta[!is.na(vars_pergunta) & trimws(vars_pergunta) != ""]
  tibble::tibble(
    pergunta_pos_xml = i,
    pergunta_id = xml2::xml_attr(q, "id"),
    pergunta_label = xml2::xml_attr(q, "label"),
    pergunta_titulo = limpar_texto(xml2::xml_attr(q, "title")),
    pergunta_next = xml2::xml_attr(q, "next"),
    bloco_id = bloco_id,
    bloco_titulo = bloco_titulo,
    variaveis_pergunta = paste(vars_pergunta, collapse = ";")
  )
})

# Mapa variável -> pergunta.
mapa_variavel_pergunta <- perguntas %>%
  tidyr::separate_rows(variaveis_pergunta, sep = ";") %>%
  filter(!is.na(variaveis_pergunta), trimws(variaveis_pergunta) != "") %>%
  transmute(
    variavel = variaveis_pergunta,
    pergunta_pos_xml,
    pergunta_id,
    pergunta_label,
    pergunta_titulo,
    pergunta_next,
    bloco_id,
    bloco_titulo
  ) %>%
  distinct(variavel, .keep_all = TRUE)

variaveis_xml <- variaveis_xml %>%
  left_join(mapa_variavel_pergunta, by = "variavel")

# ------------------------------------------------------------
# 7. Resolver alvo de setnext/default next
# ------------------------------------------------------------

resolver_alvo <- function(alvo) {
  if (is.na(alvo) || trimws(alvo) == "") return(NA_character_)
  alvo <- as.character(alvo)
  if (alvo %in% perguntas$pergunta_id) return(alvo)
  idx_bloco <- which(blocos$bloco_id == alvo)
  if (length(idx_bloco) > 0) {
    return(blocos$bloco_start[idx_bloco[1]])
  }
  alvo
}

posicao_pergunta <- function(pergunta_id) {
  idx <- which(perguntas$pergunta_id == pergunta_id)
  if (length(idx) == 0) return(NA_integer_)
  perguntas$pergunta_pos_xml[idx[1]]
}

# ------------------------------------------------------------
# 8. Extrair expressões condicionais e arestas de fluxo
# ------------------------------------------------------------

expressoes_condicionais <- map_dfr(seq_along(question_nodes), function(i) {
  q <- question_nodes[[i]]
  qid <- xml2::xml_attr(q, "id")
  qlabel <- xml2::xml_attr(q, "label")
  if_nodes <- xml2::xml_find_all(q, ".//*[local-name()='if'][@expression]")
  
    # Separar por tipo de evento: para universo de preenchimento, a regra segura vem de event start/jump.
    # Ifs de next/change/select/onclear/onend ficam para diagnóstico e não devem ser aplicados cegamente.
if (length(if_nodes) == 0) return(tibble::tibble())
  map_dfr(seq_along(if_nodes), function(j) {
    expr <- xml2::xml_attr(if_nodes[[j]], "expression")
    vars <- extrair_variaveis_expressao(expr)
    tibble::tibble(
      pergunta_pos_xml = i,
      pergunta_id = qid,
      pergunta_label = qlabel,
      indice_if_na_pergunta = j,
      expressao_xml = limpar_texto(expr),
      expressao_r_candidata = traduzir_expressao_para_r(expr),
      variaveis_referidas = paste(vars, collapse = ";"),
      qtd_variaveis_referidas = length(vars)
    )
  })
})


# Regras de aplicabilidade dentro do evento start da própria pergunta.
#
# Padrão XML observado no módulo indivíduo:
# <event type="start">
#   <if expression="X">
#     <false><do action="jump" target="..."/></false>
#   </if>
# </event>
#
# Interpretação metodológica:
# - Se, no início da pergunta, a condição X é testada;
# - e o ramo FALSE executa um jump para fora/para outro bloco;
# - então a pergunta só é aplicável quando X é TRUE.
#
# Exemplo:
# [IDADE_INDIVIDUO_EM_ANOS] n.gte 6 + false jump
# => universo positivo da variável = [IDADE_INDIVIDUO_EM_ANOS] n.gte 6
regras_aplicabilidade_start_false_jump <- map_dfr(seq_along(question_nodes), function(i) {
  q <- question_nodes[[i]]
  qid <- xml2::xml_attr(q, "id")
  qlabel <- xml2::xml_attr(q, "label")

  if_nodes <- xml2::xml_find_all(
    q,
    ".//*[local-name()='event' and (translate(@type, 'ABCDEFGHIJKLMNOPQRSTUVWXYZ', 'abcdefghijklmnopqrstuvwxyz')='start' or translate(@name, 'ABCDEFGHIJKLMNOPQRSTUVWXYZ', 'abcdefghijklmnopqrstuvwxyz')='start')]//*[local-name()='if'][@expression]"
  )

  if (length(if_nodes) == 0) return(tibble::tibble())

  map_dfr(seq_along(if_nodes), function(j) {
    ifn <- if_nodes[[j]]
    expr <- xml2::xml_attr(ifn, "expression")

    false_jump_nodes <- xml2::xml_find_all(
      ifn,
      "./*[local-name()='false']//*[local-name()='do'][@action='jump']"
    )

    if (length(false_jump_nodes) == 0) return(tibble::tibble())

    alvos <- dplyr::coalesce(
      xml_attr_chr(false_jump_nodes, "target"),
      xml_attr_chr(false_jump_nodes, "value")
    )
    alvos <- alvos[!is.na(alvos) & trimws(alvos) != ""]
    alvo_txt <- paste(unique(alvos), collapse = ";")

    vars <- extrair_variaveis_expressao(expr)

    tibble::tibble(
      pergunta_pos_xml = i,
      pergunta_id = qid,
      pergunta_label = qlabel,
      indice_if_start = j,
      tipo_regra_aplicabilidade = "event_start_if_false_jump",
      expressao_universo_xml = limpar_texto(expr),
      expressao_universo_r = traduzir_expressao_para_r(expr),
      expressao_universo_base_plausibilidade = traduzir_expressao_para_base_plausibilidade(expr),
      variaveis_condicionantes = paste(vars, collapse = ";"),
      alvo_false_jump = alvo_txt,
      interpretacao = "No event start da própria pergunta, if X com false jump implica universo positivo X."
    )
  })
})



if (!"pergunta_pos_xml" %in% names(regras_aplicabilidade_start_false_jump)) {
  regras_aplicabilidade_start_false_jump <- tibble::tibble(
    pergunta_pos_xml = integer(),
    pergunta_id = character(),
    pergunta_label = character(),
    indice_if_start = integer(),
    tipo_regra_aplicabilidade = character(),
    expressao_universo_xml = character(),
    expressao_universo_r = character(),
    expressao_universo_base_plausibilidade = character(),
    variaveis_condicionantes = character(),
    alvo_false_jump = character(),
    interpretacao = character()
  )
}

# Arestas default: pergunta -> next.
arestas_default <- perguntas %>%
  mutate(
    tipo_aresta = "default_next",
    condicao_xml = "TRUE",
    condicao_r_candidata = "TRUE",
    alvo_original = pergunta_next,
    alvo_resolvido = vapply(pergunta_next, resolver_alvo, character(1)),
    origem_pergunta_pos = pergunta_pos_xml,
    alvo_pergunta_pos = vapply(alvo_resolvido, posicao_pergunta, integer(1)),
    variaveis_condicionantes = ""
  ) %>%
  select(
    tipo_aresta,
    origem_pergunta_pos,
    origem_pergunta_id = pergunta_id,
    origem_pergunta_label = pergunta_label,
    alvo_original,
    alvo_resolvido,
    alvo_pergunta_pos,
    condicao_xml,
    condicao_r_candidata,
    variaveis_condicionantes
  )

# Arestas condicionais: do action=setnext dentro de if.
arestas_condicionais <- map_dfr(seq_along(question_nodes), function(i) {
  q <- question_nodes[[i]]
  qid <- xml2::xml_attr(q, "id")
  qlabel <- xml2::xml_attr(q, "label")
  do_nodes <- xml2::xml_find_all(q, ".//*[local-name()='do'][@action='setnext']")
  if (length(do_nodes) == 0) return(tibble::tibble())
  map_dfr(seq_along(do_nodes), function(j) {
    d <- do_nodes[[j]]
    alvo <- xml2::xml_attr(d, "value")
    ifs_anc <- xml2::xml_find_all(d, "ancestor::*[local-name()='if'][@expression]")
    exprs <- xml_attr_chr(ifs_anc, "expression")
    exprs <- exprs[!is.na(exprs) & trimws(exprs) != ""]
    cond_xml <- if (length(exprs) == 0) "TRUE" else paste0("(", limpar_texto(exprs), ")", collapse = " AND ")
    vars <- unique(unlist(lapply(exprs, extrair_variaveis_expressao)))
    tibble::tibble(
      tipo_aresta = "condicional_setnext",
      origem_pergunta_pos = i,
      origem_pergunta_id = qid,
      origem_pergunta_label = qlabel,
      alvo_original = alvo,
      alvo_resolvido = resolver_alvo(alvo),
      alvo_pergunta_pos = posicao_pergunta(resolver_alvo(alvo)),
      condicao_xml = cond_xml,
      condicao_r_candidata = traduzir_expressao_para_r(cond_xml),
      variaveis_condicionantes = paste(vars, collapse = ";")
    )
  })
})

arestas_fluxo <- bind_rows(arestas_default, arestas_condicionais) %>%
  mutate(
    tipo_movimento = case_when(
      is.na(alvo_pergunta_pos) ~ "alvo_nao_resolvido",
      alvo_pergunta_pos > origem_pergunta_pos ~ "avanco",
      alvo_pergunta_pos == origem_pergunta_pos ~ "permanece_na_mesma_pergunta",
      alvo_pergunta_pos < origem_pergunta_pos ~ "retorno",
      TRUE ~ "indefinido"
    )
  )

# ------------------------------------------------------------
# 9. Varredura variável a variável na ordem do XML
# ------------------------------------------------------------

obter_regras_candidatas_variavel <- function(var_nome, ordem_var, pergunta_pos, pergunta_id, bloco_id) {
  if (is.na(pergunta_pos)) {
    return(tibble::tibble(
      regras_entrada_xml = NA_character_,
      regras_entrada_r = NA_character_,
      regras_salto_bypass_xml = NA_character_,
      regras_salto_bypass_r = NA_character_,
      regras_start_false_jump_xml = NA_character_,
      regras_start_false_jump_r = NA_character_,
      variaveis_precedentes_impactam = NA_character_,
      variaveis_derivadas_condicionantes = NA_character_,
      variaveis_precedentes_nao_dicionario = NA_character_,
      expressao_universo_candidata = NA_character_,
      expressao_universo_r_candidata = NA_character_,
      expressao_universo_base_plausibilidade = NA_character_,
      observacao_varredura = "Variável não associada a pergunta no XML."
    ))
  }

  vars_precedentes <- variaveis_xml %>%
    filter(!is.na(ordem_xml), ordem_xml < ordem_var) %>%
    pull(variavel) %>%
    unique()

  # 1. Arestas condicionais que entram diretamente na pergunta.
  regras_entrada <- arestas_fluxo %>%
    filter(
      tipo_aresta == "condicional_setnext",
      !is.na(alvo_pergunta_pos),
      alvo_pergunta_pos == pergunta_pos,
      origem_pergunta_pos < pergunta_pos
    )

  # 2. Arestas condicionais anteriores que saltam para depois da pergunta atual.
  # Se a condição for verdadeira, a pergunta atual pode ser ignorada.
  regras_bypass <- arestas_fluxo %>%
    filter(
      tipo_aresta == "condicional_setnext",
      !is.na(alvo_pergunta_pos),
      origem_pergunta_pos < pergunta_pos,
      alvo_pergunta_pos > pergunta_pos
    )

  # 3. Regras condicionais na própria pergunta que indicam controle interno.
  regras_internas <- expressoes_condicionais %>%
    filter(pergunta_pos_xml == pergunta_pos)

  # 4. Regras de aplicabilidade no event start da própria pergunta.
  # Quando existe if X com false jump, o universo positivo é X.
  regras_start_false_jump <- regras_aplicabilidade_start_false_jump %>%
    filter(pergunta_pos_xml == pergunta_pos)

  vars_candidatas <- unique(c(
    unlist(strsplit(paste(regras_entrada$variaveis_condicionantes, collapse = ";"), ";", fixed = TRUE)),
    unlist(strsplit(paste(regras_bypass$variaveis_condicionantes, collapse = ";"), ";", fixed = TRUE)),
    unlist(strsplit(paste(regras_internas$variaveis_referidas, collapse = ";"), ";", fixed = TRUE)),
    unlist(strsplit(paste(regras_start_false_jump$variaveis_condicionantes, collapse = ";"), ";", fixed = TRUE))
  ))
  vars_candidatas <- vars_candidatas[!is.na(vars_candidatas) & trimws(vars_candidatas) != ""]

  vars_precedentes_impactam <- intersect(vars_candidatas, vars_precedentes)
  vars_nao_dicionario <- setdiff(vars_candidatas, variaveis_xml$variavel)
  vars_derivadas_condicionantes <- vars_nao_dicionario

  entrada_xml <- paste(unique(regras_entrada$condicao_xml), collapse = " || ")
  entrada_r <- paste(unique(regras_entrada$condicao_r_candidata), collapse = " || ")

  bypass_xml <- paste(unique(regras_bypass$condicao_xml), collapse = " || ")
  bypass_r <- paste(unique(regras_bypass$condicao_r_candidata), collapse = " || ")

  start_false_jump_xml <- paste(unique(regras_start_false_jump$expressao_universo_xml), collapse = " && ")
  start_false_jump_r <- paste(unique(regras_start_false_jump$expressao_universo_r), collapse = " & ")
  start_false_jump_base <- paste(unique(regras_start_false_jump$expressao_universo_base_plausibilidade), collapse = " & ")

  componentes_universo_xml <- character()
  componentes_universo_r <- character()
  componentes_universo_base <- character()

  # Prioridade: regra de aplicabilidade declarada no start da própria pergunta.
  # if X com false jump => universo positivo X.
  if (nchar(trimws(start_false_jump_xml)) > 0) {
    componentes_universo_xml <- c(componentes_universo_xml, paste0("(", start_false_jump_xml, ")"))
    componentes_universo_r <- c(componentes_universo_r, paste0("(", start_false_jump_r, ")"))
    componentes_universo_base <- c(componentes_universo_base, paste0("(", start_false_jump_base, ")"))
  }

  # Regras de entrada por setnext que chegam diretamente à pergunta.
  if (nchar(trimws(entrada_xml)) > 0 && entrada_xml != "TRUE") {
    componentes_universo_xml <- c(componentes_universo_xml, paste0("(", entrada_xml, ")"))
    componentes_universo_r <- c(componentes_universo_r, paste0("(", entrada_r, ")"))
    componentes_universo_base <- c(componentes_universo_base, paste0("(", traduzir_expressao_para_base_plausibilidade(entrada_xml), ")"))
  }

  # Regras anteriores que desviam para depois da pergunta permanecem como bypass.
  if (nchar(trimws(bypass_xml)) > 0 && bypass_xml != "TRUE") {
    componentes_universo_xml <- c(componentes_universo_xml, paste0("!(", bypass_xml, ")"))
    componentes_universo_r <- c(componentes_universo_r, paste0("!(", bypass_r, ")"))
    componentes_universo_base <- c(componentes_universo_base, paste0("!(", traduzir_expressao_para_base_plausibilidade(bypass_xml), ")"))
  }

  expressao_universo <- if (length(componentes_universo_xml) == 0) {
    "TRUE ou regra não identificada automaticamente"
  } else {
    paste(componentes_universo_xml, collapse = " & ")
  }

  expressao_universo_r <- if (length(componentes_universo_r) == 0) {
    "TRUE ou regra não identificada automaticamente"
  } else {
    paste(componentes_universo_r, collapse = " & ")
  }

  expressao_universo_base <- if (length(componentes_universo_base) == 0) {
    NA_character_
  } else {
    paste(componentes_universo_base, collapse = " & ")
  }

  obs <- c()
  if (nrow(regras_start_false_jump) > 0) {
    obs <- c(obs, "Regra de aplicabilidade capturada no event start da própria pergunta: if X com false jump implica universo positivo X.")
  }
  if (nrow(regras_entrada) == 0) {
    obs <- c(obs, "Sem regra condicional explícita de entrada na pergunta.")
  }
  if (nrow(regras_bypass) == 0) {
    obs <- c(obs, "Sem salto condicional anterior que ultrapasse a pergunta.")
  }
  if (length(vars_precedentes_impactam) == 0 && length(vars_derivadas_condicionantes) == 0) {
    obs <- c(obs, "Nenhuma variável precedente candidata identificada automaticamente.")
  }

  tibble::tibble(
    regras_entrada_xml = ifelse(entrada_xml == "", NA_character_, entrada_xml),
    regras_entrada_r = ifelse(entrada_r == "", NA_character_, entrada_r),
    regras_salto_bypass_xml = ifelse(bypass_xml == "", NA_character_, bypass_xml),
    regras_salto_bypass_r = ifelse(bypass_r == "", NA_character_, bypass_r),
    regras_start_false_jump_xml = ifelse(start_false_jump_xml == "", NA_character_, start_false_jump_xml),
    regras_start_false_jump_r = ifelse(start_false_jump_r == "", NA_character_, start_false_jump_r),
    variaveis_precedentes_impactam = paste(vars_precedentes_impactam, collapse = ";"),
    variaveis_derivadas_condicionantes = paste(vars_derivadas_condicionantes, collapse = ";"),
    variaveis_precedentes_nao_dicionario = paste(vars_nao_dicionario, collapse = ";"),
    expressao_universo_candidata = expressao_universo,
    expressao_universo_r_candidata = expressao_universo_r,
    expressao_universo_base_plausibilidade = expressao_universo_base,
    observacao_varredura = paste(obs, collapse = " ")
  )
}

regras_candidatas <- map_dfr(seq_len(nrow(variaveis_xml)), function(i) {
  v <- variaveis_xml[i, ]
  regra <- obter_regras_candidatas_variavel(
    var_nome = v$variavel,
    ordem_var = v$ordem_xml,
    pergunta_pos = v$pergunta_pos_xml,
    pergunta_id = v$pergunta_id,
    bloco_id = v$bloco_id
  )
  bind_cols(v, regra)
}) %>%
  mutate(
    fonte_regra = "VARREDURA_SEQUENCIAL_XML",
    status_regra = case_when(
      !is.na(expressao_universo_candidata) & expressao_universo_candidata != "TRUE ou regra não identificada automaticamente" ~ "candidata_identificada",
      TRUE ~ "revisar_manual"
    )
  ) %>%
  arrange(ordem_xml, variavel)


# ----------------------------------------------------------------------------
# Diagnóstico adicional: switch/case
# ----------------------------------------------------------------------------
# O documento XML define que switch executa o primeiro case verdadeiro e que
# o case vazio funciona como alternativa final. Por segurança, esta varredura
# registra os cases para auditoria, mas não transforma automaticamente esses
# cases em universo de preenchimento.

switch_cases <- xml2::xml_find_all(xml, ".//*[local-name()='switch']/*[local-name()='case']") %>%
  purrr::map_dfr(function(cn) {
    evento <- tipo_evento_ancestral(cn)
    question_anc <- xml2::xml_find_first(cn, "ancestor::*[local-name()='question'][1]")
    qid <- if (inherits(question_anc, "xml_missing")) NA_character_ else xml2::xml_attr(question_anc, "id")
    qvar <- if (inherits(question_anc, "xml_missing")) NA_character_ else xml2::xml_attr(question_anc, "var")
    expr_xml <- normalizar_texto(xml2::xml_attr(cn, "expression"))
    expr_r <- converter_expressao_xml_para_r(expr_xml)

    tibble::tibble(
      question_id = qid,
      question_var = qvar,
      evento = evento,
      case_expression_xml = expr_xml,
      case_expression_r = expr_r,
      observacao = "switch/case registrado para auditoria; não aplicado automaticamente como universo"
    )
  })

# ------------------------------------------------------------
# 10. Gravar CSVs
# ------------------------------------------------------------

readr::write_excel_csv2(variaveis_xml, arquivo_saida_variaveis, na = "")
readr::write_excel_csv2(perguntas, arquivo_saida_perguntas, na = "")
readr::write_excel_csv2(expressoes_condicionais, arquivo_saida_expressoes, na = "")
readr::write_excel_csv2(regras_aplicabilidade_start_false_jump, arquivo_saida_aplicabilidade, na = "")
readr::write_excel_csv2(arestas_fluxo, arquivo_saida_arestas, na = "")
readr::write_excel_csv2(regras_candidatas, arquivo_saida_regras, na = "")
readr::write_excel_csv2(switch_cases, arquivo_saida_switch_case, na = "")
saveRDS(regras_candidatas, arquivo_saida_regras_rds)

# ------------------------------------------------------------
# 11. Relatório HTML simples
# ------------------------------------------------------------

colunas_html <- c(
  "ordem_xml",
  "variavel",
  "question",
  "descricao_variavel",
  "pergunta_id",
  "pergunta_label",
  "bloco_id",
  "bloco_titulo",
  "variaveis_precedentes_impactam",
  "variaveis_derivadas_condicionantes",
  "regras_entrada_xml",
  "regras_salto_bypass_xml",
  "regras_start_false_jump_xml",
  "expressao_universo_candidata",
  "expressao_universo_base_plausibilidade",
  "status_regra",
  "observacao_varredura"
)

for (cc in colunas_html) {
  if (!cc %in% names(regras_candidatas)) regras_candidatas[[cc]] <- NA_character_
}

linhas_html <- paste0(
  apply(regras_candidatas[, colunas_html, drop = FALSE], 1, function(x) {
    paste0(
      "<tr>",
      paste0("<td>", html_escape(x), "</td>", collapse = ""),
      "</tr>"
    )
  }),
  collapse = "\n"
)

cabecalho_html <- paste0("<th>", colunas_html, "</th>", collapse = "")

html <- paste0(
"<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>RGPH4 - Varredura sequencial do XML de indivíduo</title>
<style>
body { font-family: Arial, sans-serif; margin: 24px; background: #f5f7fa; color: #222; }
h1 { color: #12355b; }
.card { background: #fff; border-left: 5px solid #12355b; padding: 12px 16px; margin-bottom: 18px; }
.wrap { overflow-x: auto; background: #fff; border: 1px solid #d0d7de; }
table { border-collapse: collapse; width: 100%; font-size: 12px; table-layout: fixed; }
th, td { border: 1px solid #d0d7de; padding: 7px; vertical-align: top; overflow-wrap: anywhere; }
th { background: #12355b; color: white; position: sticky; top: 0; }
tr:nth-child(even) { background: #f0f3f7; }
.footer { margin-top: 20px; font-size: 12px; color: #666; }
</style>
</head>
<body>
<h1>RGPH4 - Varredura sequencial do XML de indivíduo</h1>
<div class='card'>
<p><strong>XML:</strong> ", html_escape(arquivo_xml_individuo), "</p>
<p><strong>Variáveis no dicionário XML:</strong> ", nrow(variaveis_xml), "</p>
<p><strong>Perguntas identificadas:</strong> ", nrow(perguntas), "</p>
<p><strong>Expressões condicionais identificadas:</strong> ", nrow(expressoes_condicionais), "</p>
<p><strong>Regras event start + false jump:</strong> ", nrow(regras_aplicabilidade_start_false_jump), "</p>
<p><strong>Arestas de fluxo identificadas:</strong> ", nrow(arestas_fluxo), "</p>
<p><strong>Atualizado em:</strong> ", html_escape(as.character(Sys.time())), "</p>
</div>
<div class='wrap'>
<table>
<thead><tr>", cabecalho_html, "</tr></thead>
<tbody>", linhas_html, "</tbody>
</table>
</div>
<div class='footer'>Tabela gerada automaticamente para revisão técnica. As expressões são candidatas e devem ser revisadas antes de uso operacional.</div>
</body>
</html>"
)

writeLines(html, arquivo_saida_html, useBytes = TRUE)

# ------------------------------------------------------------
# 12. Mensagem final
# ------------------------------------------------------------

cat("============================================================\n")
cat("Varredura sequencial do XML de indivíduo concluída\n")
cat("XML:", arquivo_xml_individuo, "\n")
cat("Variáveis:", nrow(variaveis_xml), "\n")
cat("Perguntas:", nrow(perguntas), "\n")
cat("Expressões condicionais:", nrow(expressoes_condicionais), "\n")
cat("Regras event start + false jump:", nrow(regras_aplicabilidade_start_false_jump), "\n")
cat("Arestas de fluxo:", nrow(arestas_fluxo), "\n")
cat("Regras candidatas:", nrow(regras_candidatas), "\n")
cat("CSV principal:", arquivo_saida_regras, "\n")
cat("RDS principal:", arquivo_saida_regras_rds, "\n")
cat("HTML:", arquivo_saida_html, "\n")
cat("============================================================\n")
