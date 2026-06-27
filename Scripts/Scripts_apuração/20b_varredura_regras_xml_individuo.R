# ============================================================
# 20b_varredura_regras_xml_individuo.R
# RGPH4 - Varredura das regras de universo no XML
# Módulo: indivíduo
# Revisão metodológica:
#   1) Considera INACOL para separar alojamentos comuns e coletivos.
#   2) Variáveis INU são tratadas como variáveis de alojamento coletivo.
#   3) Variáveis não INU do questionário individual comum recebem filtro INACOL != 1.
#   4) Saltos e fluxos consideram question id, block id e qitem id.
#   5) A varredura usa qitem id para regras internas de exibição/opcionalidade.
#   6) Gera saídas CSV/RDS/HTML com nomes fixos, sem id_execucao_plausibilidade.
# ============================================================

# ------------------------------------------------------------
# 1. Pacotes
# ------------------------------------------------------------

pacotes_necessarios <- c("xml2", "dplyr", "stringr", "readr", "purrr", "tidyr", "tibble")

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
library(tibble)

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

if (!file.exists(arquivo_xml_individuo)) {
  arquivo_xml_individuo <- file.path(pasta_xml_questionarios, "rgphgb_indivíduo.xml")
}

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
arquivo_saida_qitems <- file.path(pasta_saida, "varredura_individuo_qitems_xml.csv")
arquivo_saida_expressoes <- file.path(pasta_saida, "varredura_individuo_expressoes_condicionais_xml.csv")
arquivo_saida_aplicabilidade <- file.path(pasta_saida, "varredura_individuo_regras_aplicabilidade_start_jump.csv")
arquivo_saida_qitem_regras <- file.path(pasta_saida, "varredura_individuo_regras_qitem_visibilidade_opcionalidade.csv")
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

normalizar_texto <- function(x) {
  x <- as.character(x)
  x <- limpar_texto(x)
  x[x %in% c("", "NA", "NaN", "NULL", "null")] <- NA_character_
  x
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

extrair_variaveis_expressao <- function(expr) {
  if (is.na(expr) || trimws(expr) == "") return(character())
  m <- stringr::str_match_all(expr, "\\[([A-Za-z0-9_]+)\\]")[[1]]
  if (nrow(m) == 0) return(character())
  unique(m[, 2])
}

limpar_true_residual <- function(expr) {
  expr <- normalizar_texto(expr)
  if (is.na(expr) || expr == "") return(expr)

  if (stringr::str_to_upper(expr) == "TRUE") {
    return("TRUE")
  }

  x <- expr

  repetir <- TRUE

  while (repetir) {
    antigo <- x

    x <- stringr::str_replace_all(x, "\\(\\s*TRUE\\s*\\|\\s*([^()]+)\\s*\\)", "(\\1)")
    x <- stringr::str_replace_all(x, "\\(\\s*([^()]+)\\s*\\|\\s*TRUE\\s*\\)", "(\\1)")
    x <- stringr::str_replace_all(x, "\\(\\s*TRUE\\s*&\\s*([^()]+)\\s*\\)", "(\\1)")
    x <- stringr::str_replace_all(x, "\\(\\s*([^()]+)\\s*&\\s*TRUE\\s*\\)", "(\\1)")

    x <- stringr::str_replace_all(x, "\\bTRUE\\s*\\|\\s*", "")
    x <- stringr::str_replace_all(x, "\\s*\\|\\s*TRUE\\b", "")
    x <- stringr::str_replace_all(x, "\\bTRUE\\s*&\\s*", "")
    x <- stringr::str_replace_all(x, "\\s*&\\s*TRUE\\b", "")

    repetir <- !identical(antigo, x)
  }

  limpar_texto(x)
}

converter_termo_para_r_texto <- function(x) {
  x <- limpar_texto(x)
  if (is.na(x) || x == "") return(x)
  if (stringr::str_detect(x, "^\".*\"$")) return(x)
  if (stringr::str_detect(x, "^'.*'$")) {
    return(stringr::str_replace_all(x, "^'|'$", "\""))
  }
  paste0("as.character(", x, ")")
}

converter_termo_para_r_num <- function(x) {
  x <- limpar_texto(x)
  if (is.na(x) || x == "") return(x)
  if (stringr::str_detect(x, "^'.*'$")) {
    x <- stringr::str_replace_all(x, "^'|'$", "")
  }
  paste0("suppressWarnings(as.numeric(", x, "))")
}

traduzir_operadores_binarios <- function(expr, modo = c("r", "base")) {
  modo <- match.arg(modo)

  if (is.na(expr) || trimws(expr) == "") return(NA_character_)

  x <- expr
  x <- stringr::str_replace_all(x, "\u2018|\u2019", "'")
  x <- stringr::str_replace_all(x, "\\[([A-Za-z0-9_]+)\\]", "\\1")

  if (modo == "base") {
    # Na base de plausibilidade as variáveis de origem são esperadas como *_SERVIDOR.
    # A troca é feita antes de converter operadores para preservar constantes.
    vars <- unique(stringr::str_match_all(x, "\\b[A-Za-z_][A-Za-z0-9_]*\\b")[[1]][, 1])
    palavras_reservadas <- c("and", "or", "eq", "ne", "gt", "gte", "lt", "lte",
                             "n", "TRUE", "FALSE", "has", "size", "begins", "with", "ends")
    vars <- vars[!(stringr::str_to_lower(vars) %in% stringr::str_to_lower(palavras_reservadas))]
    vars <- vars[!stringr::str_detect(vars, "^[0-9]+$")]

    for (v in sort(vars, decreasing = TRUE)) {
      x <- stringr::str_replace_all(
        x,
        paste0("\\b", v, "\\b"),
        paste0(v, "_SERVIDOR")
      )
    }
  }

  termo <- "([A-Za-z_][A-Za-z0-9_]*|'[^']*'|\"[^\"]*\"|-?[0-9]+(?:\\.[0-9]+)?)"

  substituir_op <- function(x, operador_xml, operador_r, tipo) {
    padrao <- stringr::regex(
      paste0(termo, "\\s+", operador_xml, "\\s+", termo),
      ignore_case = TRUE
    )

    repetir <- TRUE

    while (repetir) {
      m <- stringr::str_match(x, padrao)

      if (all(is.na(m))) {
        repetir <- FALSE
      } else {
        a <- m[1, 2]
        b <- m[1, 3]

        if (tipo == "num") {
          aa <- if (modo == "base") paste0("PL_NUM(", a, ")") else converter_termo_para_r_num(a)
          bb <- if (modo == "base") paste0("PL_NUM(", b, ")") else converter_termo_para_r_num(b)
        } else {
          aa <- if (modo == "base") paste0("PL_TXT(", a, ")") else converter_termo_para_r_texto(a)
          bb <- if (modo == "base") paste0("PL_TXT(", b, ")") else converter_termo_para_r_texto(b)
        }

        repl <- paste(aa, operador_r, bb)
        x <- stringr::str_replace(x, padrao, repl)
      }
    }

    x
  }

  # Operadores numéricos.
  x <- substituir_op(x, "n\\.eq", "==", "num")
  x <- substituir_op(x, "n\\.ne", "!=", "num")
  x <- substituir_op(x, "n\\.gt", ">",  "num")
  x <- substituir_op(x, "n\\.gte|n\\.ge", ">=", "num")
  x <- substituir_op(x, "n\\.lt", "<",  "num")
  x <- substituir_op(x, "n\\.lte|n\\.le", "<=", "num")

  # Operadores textuais, conforme documentação XML.
  x <- substituir_op(x, "eq",  "==", "txt")
  x <- substituir_op(x, "ne",  "!=", "txt")
  x <- substituir_op(x, "gt",  ">",  "txt")
  x <- substituir_op(x, "gte|ge", ">=", "txt")
  x <- substituir_op(x, "lt",  "<",  "txt")
  x <- substituir_op(x, "lte|le", "<=", "txt")

  # Operadores lógicos.
  x <- stringr::str_replace_all(x, regex("\\band\\b", ignore_case = TRUE), "&")
  x <- stringr::str_replace_all(x, regex("\\bor\\b",  ignore_case = TRUE), "|")

  # Literais em aspas simples.
  x <- stringr::str_replace_all(x, "'([^']*)'", "\"\\1\"")

  limpar_true_residual(limpar_texto(x))
}

traduzir_expressao_para_r <- function(expr) {
  traduzir_operadores_binarios(expr, modo = "r")
}

traduzir_expressao_para_base_plausibilidade <- function(expr) {
  traduzir_operadores_binarios(expr, modo = "base")
}

pegar_ancestral <- function(node, nome_tag) {
  atual <- xml2::xml_parent(node)

  while (!inherits(atual, "xml_missing")) {
    if (xml2::xml_name(atual) == nome_tag) return(atual)
    atual <- xml2::xml_parent(atual)
  }

  xml2::xml_missing()
}

tipo_evento_ancestral <- function(no) {
  ev <- xml2::xml_find_first(no, "ancestor::*[local-name()='event'][1]")
  if (inherits(ev, "xml_missing")) return(NA_character_)
  normalizar_texto(xml2::xml_attr(ev, "type"))
}

ramo_no_if <- function(no, if_node) {
  atual <- xml2::xml_parent(no)
  caminho_if <- xml2::xml_path(if_node)

  while (!inherits(atual, "xml_missing")) {
    nome <- xml2::xml_name(atual)

    if (nome %in% c("true", "false")) {
      return(nome)
    }

    if (identical(xml2::xml_path(atual), caminho_if)) {
      break
    }

    atual <- xml2::xml_parent(atual)
  }

  NA_character_
}

condicao_ancestral_para_no <- function(no) {
  ifs_anc <- xml2::xml_find_all(no, "ancestor::*[local-name()='if'][@expression]")
  cases_anc <- xml2::xml_find_all(no, "ancestor::*[local-name()='case'][@expression]")

  componentes <- character()

  if (length(ifs_anc) > 0) {
    componentes_if <- purrr::map_chr(seq_along(ifs_anc), function(i) {
      ifn <- ifs_anc[[i]]
      expr <- normalizar_texto(xml2::xml_attr(ifn, "expression"))
      ramo <- ramo_no_if(no, ifn)

      if (is.na(expr) || expr == "") {
        return(NA_character_)
      }

      if (!is.na(ramo) && ramo == "false") {
        return(paste0("!(", expr, ")"))
      }

      paste0("(", expr, ")")
    })

    componentes <- c(componentes, componentes_if)
  }

  if (length(cases_anc) > 0) {
    componentes_case <- purrr::map_chr(seq_along(cases_anc), function(i) {
      expr <- normalizar_texto(xml2::xml_attr(cases_anc[[i]], "expression"))

      if (is.na(expr) || expr == "") {
        return(NA_character_)
      }

      paste0("(", expr, ")")
    })

    componentes <- c(componentes, componentes_case)
  }

  componentes <- componentes[!is.na(componentes) & trimws(componentes) != ""]

  if (length(componentes) == 0) {
    return("TRUE")
  }

  paste(componentes, collapse = " AND ")
}

separar_alvos <- function(x) {
  if (is.na(x) || trimws(x) == "") return(character())
  y <- unlist(strsplit(x, ",", fixed = TRUE))
  y <- trimws(y)
  y[y != ""]
}

# ------------------------------------------------------------
# 4. Leitura do XML
# ------------------------------------------------------------

doc <- xml2::read_xml(arquivo_xml_individuo)

# ------------------------------------------------------------
# 5. Dicionário de variáveis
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
    variavel = toupper(variavel),
    descricao_variavel = limpar_texto(descricao_variavel),
    ordem_xml = ifelse(is.na(ordem_xml), dplyr::row_number(), ordem_xml)
  ) %>%
  arrange(ordem_xml, variavel)

# ------------------------------------------------------------
# 6. Blocos, perguntas e qitems
# ------------------------------------------------------------

question_nodes <- xml2::xml_find_all(doc, ".//*[local-name()='question']")
block_nodes <- xml2::xml_find_all(doc, ".//*[local-name()='block']")
qitem_nodes <- xml2::xml_find_all(doc, ".//*[local-name()='qitem']")

blocos <- purrr::map_dfr(seq_along(block_nodes), function(i) {
  b <- block_nodes[[i]]

  tibble::tibble(
    bloco_pos_xml = i,
    bloco_id = xml2::xml_attr(b, "id"),
    bloco_label = xml2::xml_attr(b, "label"),
    bloco_titulo = limpar_texto(xml2::xml_attr(b, "title")),
    bloco_start = xml2::xml_attr(b, "start")
  )
})

perguntas <- purrr::map_dfr(seq_along(question_nodes), function(i) {
  q <- question_nodes[[i]]
  bloco <- pegar_ancestral(q, "block")

  bloco_id <- if (!inherits(bloco, "xml_missing")) xml2::xml_attr(bloco, "id") else NA_character_
  bloco_label <- if (!inherits(bloco, "xml_missing")) xml2::xml_attr(bloco, "label") else NA_character_
  bloco_titulo <- if (!inherits(bloco, "xml_missing")) limpar_texto(xml2::xml_attr(bloco, "title")) else NA_character_
  bloco_pos <- if (!inherits(bloco, "xml_missing")) {
    idx <- which(blocos$bloco_id == xml2::xml_attr(bloco, "id") & blocos$bloco_start == xml2::xml_attr(bloco, "start"))
    if (length(idx) == 0) NA_integer_ else idx[1]
  } else {
    NA_integer_
  }

  var_pergunta <- xml2::xml_attr(q, "var")

  vars_qitem <- xml2::xml_find_all(q, ".//*[local-name()='qitem'][@var]") %>%
    xml_attr_chr("var")

  vars_pergunta <- unique(c(var_pergunta, vars_qitem))
  vars_pergunta <- toupper(vars_pergunta[!is.na(vars_pergunta) & trimws(vars_pergunta) != ""])

  tibble::tibble(
    pergunta_pos_xml = i,
    pergunta_id = xml2::xml_attr(q, "id"),
    pergunta_label = xml2::xml_attr(q, "label"),
    pergunta_titulo = limpar_texto(xml2::xml_attr(q, "title")),
    pergunta_var = toupper(xml2::xml_attr(q, "var")),
    pergunta_next = xml2::xml_attr(q, "next"),
    bloco_pos_xml = bloco_pos,
    bloco_id = bloco_id,
    bloco_label = bloco_label,
    bloco_titulo = bloco_titulo,
    variaveis_pergunta = paste(vars_pergunta, collapse = ";")
  )
})

qitems <- purrr::map_dfr(seq_along(qitem_nodes), function(i) {
  qi <- qitem_nodes[[i]]
  q <- pegar_ancestral(qi, "question")
  bloco <- pegar_ancestral(qi, "block")

  tibble::tibble(
    qitem_pos_xml = i,
    qitem_id = xml2::xml_attr(qi, "id"),
    qitem_label = xml2::xml_attr(qi, "label"),
    qitem_title = limpar_texto(xml2::xml_attr(qi, "title")),
    qitem_var = toupper(xml2::xml_attr(qi, "var")),
    qitem_type = xml2::xml_attr(qi, "type"),
    qitem_value = xml2::xml_attr(qi, "value"),
    qitem_visible = xml2::xml_attr(qi, "visible"),
    qitem_optional = xml2::xml_attr(qi, "optional"),
    pergunta_id = if (!inherits(q, "xml_missing")) xml2::xml_attr(q, "id") else NA_character_,
    pergunta_pos_xml = if (!inherits(q, "xml_missing")) {
      idx <- which(perguntas$pergunta_id == xml2::xml_attr(q, "id"))
      if (length(idx) == 0) NA_integer_ else perguntas$pergunta_pos_xml[idx[1]]
    } else {
      NA_integer_
    },
    bloco_id = if (!inherits(bloco, "xml_missing")) xml2::xml_attr(bloco, "id") else NA_character_
  )
}) %>%
  mutate(
    qitem_var = ifelse(is.na(qitem_var) | qitem_var == "", NA_character_, qitem_var)
  )

mapa_variavel_pergunta <- perguntas %>%
  tidyr::separate_rows(variaveis_pergunta, sep = ";") %>%
  filter(!is.na(variaveis_pergunta), trimws(variaveis_pergunta) != "") %>%
  transmute(
    variavel = toupper(variaveis_pergunta),
    pergunta_pos_xml,
    pergunta_id,
    pergunta_label,
    pergunta_titulo,
    pergunta_next,
    bloco_pos_xml,
    bloco_id,
    bloco_titulo
  ) %>%
  distinct(variavel, .keep_all = TRUE)

mapa_variavel_qitem <- qitems %>%
  filter(!is.na(qitem_var), trimws(qitem_var) != "") %>%
  transmute(
    variavel = toupper(qitem_var),
    qitem_id,
    qitem_type,
    qitem_label,
    qitem_title,
    qitem_visible,
    qitem_optional,
    pergunta_id_qitem = pergunta_id
  ) %>%
  distinct(variavel, .keep_all = TRUE)

variaveis_xml <- variaveis_xml %>%
  left_join(mapa_variavel_pergunta, by = "variavel") %>%
  left_join(mapa_variavel_qitem, by = "variavel")

# ------------------------------------------------------------
# 7. Resolver alvos de saltos, considerando question id, block id e qitem id
# ------------------------------------------------------------

resolver_alvo <- function(alvo, origem_pergunta_pos = NA_integer_) {
  if (is.na(alvo) || trimws(alvo) == "") return(NA_character_)

  alvo <- as.character(alvo)
  alvo <- trimws(alvo)

  if (alvo %in% perguntas$pergunta_id) {
    return(alvo)
  }

  if (alvo %in% qitems$qitem_id) {
    qid <- qitems$pergunta_id[match(alvo, qitems$qitem_id)]
    return(qid[1])
  }

  idx_bloco <- which(blocos$bloco_id == alvo)

  if (length(idx_bloco) > 0) {
    if (!is.na(origem_pergunta_pos)) {
      bloco_atual <- perguntas$bloco_pos_xml[match(origem_pergunta_pos, perguntas$pergunta_pos_xml)]
      idx_pos <- idx_bloco[is.na(bloco_atual) | blocos$bloco_pos_xml[idx_bloco] >= bloco_atual]

      if (length(idx_pos) > 0) {
        return(blocos$bloco_start[idx_pos[1]])
      }
    }

    return(blocos$bloco_start[idx_bloco[1]])
  }

  alvo
}

posicao_pergunta <- function(pergunta_id) {
  idx <- which(perguntas$pergunta_id == pergunta_id)

  if (length(idx) == 0) {
    return(NA_integer_)
  }

  perguntas$pergunta_pos_xml[idx[1]]
}

# ------------------------------------------------------------
# 8. Expressões condicionais
# ------------------------------------------------------------

expressoes_condicionais <- purrr::map_dfr(seq_along(question_nodes), function(i) {
  q <- question_nodes[[i]]
  qid <- xml2::xml_attr(q, "id")
  qlabel <- xml2::xml_attr(q, "label")

  if_nodes <- xml2::xml_find_all(q, ".//*[local-name()='if'][@expression]")

  if (length(if_nodes) == 0) {
    return(tibble::tibble())
  }

  purrr::map_dfr(seq_along(if_nodes), function(j) {
    expr <- xml2::xml_attr(if_nodes[[j]], "expression")
    vars <- extrair_variaveis_expressao(expr)
    evento <- tipo_evento_ancestral(if_nodes[[j]])

    tibble::tibble(
      pergunta_pos_xml = i,
      pergunta_id = qid,
      pergunta_label = qlabel,
      evento = evento,
      indice_if_na_pergunta = j,
      expressao_xml = limpar_texto(expr),
      expressao_r_candidata = traduzir_expressao_para_r(expr),
      expressao_base_plausibilidade = traduzir_expressao_para_base_plausibilidade(expr),
      variaveis_referidas = paste(vars, collapse = ";"),
      qtd_variaveis_referidas = length(vars)
    )
  })
})

# ------------------------------------------------------------
# 9. Arestas de fluxo do questionário
# ------------------------------------------------------------

arestas_default <- perguntas %>%
  mutate(
    tipo_aresta = "default_next_atributo_question",
    evento = NA_character_,
    condicao_xml = "TRUE",
    condicao_r_candidata = "TRUE",
    condicao_base_plausibilidade = "TRUE",
    alvo_original = pergunta_next,
    alvo_resolvido = purrr::map2_chr(pergunta_next, pergunta_pos_xml, resolver_alvo),
    origem_pergunta_pos = pergunta_pos_xml,
    alvo_pergunta_pos = vapply(alvo_resolvido, posicao_pergunta, integer(1)),
    variaveis_condicionantes = ""
  ) %>%
  select(
    tipo_aresta,
    evento,
    origem_pergunta_pos,
    origem_pergunta_id = pergunta_id,
    origem_pergunta_label = pergunta_label,
    alvo_original,
    alvo_resolvido,
    alvo_pergunta_pos,
    condicao_xml,
    condicao_r_candidata,
    condicao_base_plausibilidade,
    variaveis_condicionantes
  )

do_setnext_nodes <- xml2::xml_find_all(doc, ".//*[local-name()='question']//*[local-name()='do'][@action='setnext']")

arestas_setnext <- purrr::map_dfr(seq_along(do_setnext_nodes), function(i) {
  d <- do_setnext_nodes[[i]]
  q <- pegar_ancestral(d, "question")

  if (inherits(q, "xml_missing")) {
    return(tibble::tibble())
  }

  qid <- xml2::xml_attr(q, "id")
  qpos <- posicao_pergunta(qid)
  qlabel <- xml2::xml_attr(q, "label")
  evento <- tipo_evento_ancestral(d)

  alvo <- xml2::xml_attr(d, "value")
  cond_xml <- condicao_ancestral_para_no(d)

  vars <- extrair_variaveis_expressao(cond_xml)

  tibble::tibble(
    tipo_aresta = "do_setnext",
    evento = evento,
    origem_pergunta_pos = qpos,
    origem_pergunta_id = qid,
    origem_pergunta_label = qlabel,
    alvo_original = alvo,
    alvo_resolvido = resolver_alvo(alvo, qpos),
    alvo_pergunta_pos = posicao_pergunta(resolver_alvo(alvo, qpos)),
    condicao_xml = cond_xml,
    condicao_r_candidata = traduzir_expressao_para_r(cond_xml),
    condicao_base_plausibilidade = traduzir_expressao_para_base_plausibilidade(cond_xml),
    variaveis_condicionantes = paste(vars, collapse = ";")
  )
})

arestas_fluxo <- bind_rows(arestas_default, arestas_setnext) %>%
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
# 10. Regras de aplicabilidade por event start + jump
# ------------------------------------------------------------

do_jump_start_nodes <- xml2::xml_find_all(
  doc,
  ".//*[local-name()='question']/*[local-name()='event' and translate(@type,'ABCDEFGHIJKLMNOPQRSTUVWXYZ','abcdefghijklmnopqrstuvwxyz')='start']//*[local-name()='do'][@action='jump']"
)

regras_aplicabilidade_start_jump <- purrr::map_dfr(seq_along(do_jump_start_nodes), function(i) {
  d <- do_jump_start_nodes[[i]]
  q <- pegar_ancestral(d, "question")

  if (inherits(q, "xml_missing")) {
    return(tibble::tibble())
  }

  qid <- xml2::xml_attr(q, "id")
  qpos <- posicao_pergunta(qid)
  qlabel <- xml2::xml_attr(q, "label")
  alvo <- xml2::xml_attr(d, "target")
  cond_bypass <- condicao_ancestral_para_no(d)

  # Se a condição cond_bypass aciona o jump, a pergunta é aplicável quando NOT(cond_bypass).
  universo_xml <- ifelse(cond_bypass == "TRUE", "FALSE", paste0("!(", cond_bypass, ")"))

  vars <- extrair_variaveis_expressao(cond_bypass)

  tibble::tibble(
    pergunta_pos_xml = qpos,
    pergunta_id = qid,
    pergunta_label = qlabel,
    tipo_regra_aplicabilidade = "event_start_jump",
    condicao_bypass_xml = cond_bypass,
    expressao_universo_xml = universo_xml,
    expressao_universo_r = traduzir_expressao_para_r(universo_xml),
    expressao_universo_base_plausibilidade = traduzir_expressao_para_base_plausibilidade(universo_xml),
    variaveis_condicionantes = paste(vars, collapse = ";"),
    alvo_jump_original = alvo,
    alvo_jump_resolvido = resolver_alvo(alvo, qpos),
    alvo_jump_pos = posicao_pergunta(resolver_alvo(alvo, qpos)),
    interpretacao = "No event start, condição que aciona jump define bypass; universo positivo é a negação da condição de bypass."
  )
})

if (!"pergunta_pos_xml" %in% names(regras_aplicabilidade_start_jump)) {
  regras_aplicabilidade_start_jump <- tibble::tibble(
    pergunta_pos_xml = integer(),
    pergunta_id = character(),
    pergunta_label = character(),
    tipo_regra_aplicabilidade = character(),
    condicao_bypass_xml = character(),
    expressao_universo_xml = character(),
    expressao_universo_r = character(),
    expressao_universo_base_plausibilidade = character(),
    variaveis_condicionantes = character(),
    alvo_jump_original = character(),
    alvo_jump_resolvido = character(),
    alvo_jump_pos = integer(),
    interpretacao = character()
  )
}

# ------------------------------------------------------------
# 11. Regras de qitem por visibilidade/opcionalidade
# ------------------------------------------------------------

acoes_qitem_nodes <- xml2::xml_find_all(
  doc,
  ".//*[local-name()='do'][@action='show_clear' or @action='hide_clear' or @action='setoptional']"
)

qitem_regras <- purrr::map_dfr(seq_along(acoes_qitem_nodes), function(i) {
  d <- acoes_qitem_nodes[[i]]
  action <- xml2::xml_attr(d, "action")
  target <- xml2::xml_attr(d, "target")
  value <- xml2::xml_attr(d, "value")
  evento <- tipo_evento_ancestral(d)
  cond_xml <- condicao_ancestral_para_no(d)
  alvos <- separar_alvos(target)

  if (length(alvos) == 0) {
    return(tibble::tibble())
  }

  purrr::map_dfr(alvos, function(alvo) {
    qi <- qitems %>% filter(qitem_id == alvo) %>% slice_head(n = 1)

    if (nrow(qi) == 0) {
      return(tibble::tibble(
        qitem_id = alvo,
        variavel = NA_character_,
        pergunta_id = NA_character_,
        pergunta_pos_xml = NA_integer_,
        action = action,
        value = value,
        evento = evento,
        condicao_xml = cond_xml,
        condicao_r = traduzir_expressao_para_r(cond_xml),
        condicao_base_plausibilidade = traduzir_expressao_para_base_plausibilidade(cond_xml),
        tipo_impacto = "alvo_qitem_nao_resolvido"
      ))
    }

    tipo_impacto <- case_when(
      action == "show_clear" ~ "qitem_exibido",
      action == "hide_clear" ~ "qitem_ocultado",
      action == "setoptional" & tolower(value) == "false" ~ "qitem_obrigatorio",
      action == "setoptional" & tolower(value) == "true" ~ "qitem_opcional",
      TRUE ~ "qitem_acao_nao_classificada"
    )

    tibble::tibble(
      qitem_id = alvo,
      variavel = qi$qitem_var[1],
      pergunta_id = qi$pergunta_id[1],
      pergunta_pos_xml = qi$pergunta_pos_xml[1],
      action = action,
      value = value,
      evento = evento,
      condicao_xml = cond_xml,
      condicao_r = traduzir_expressao_para_r(cond_xml),
      condicao_base_plausibilidade = traduzir_expressao_para_base_plausibilidade(cond_xml),
      tipo_impacto = tipo_impacto
    )
  })
})

if (!"qitem_id" %in% names(qitem_regras)) {
  qitem_regras <- tibble::tibble(
    qitem_id = character(),
    variavel = character(),
    pergunta_id = character(),
    pergunta_pos_xml = integer(),
    action = character(),
    value = character(),
    evento = character(),
    condicao_xml = character(),
    condicao_r = character(),
    condicao_base_plausibilidade = character(),
    tipo_impacto = character()
  )
}

# ------------------------------------------------------------
# 12. Filtro INACOL por escopo
# ------------------------------------------------------------

filtro_inacol_variavel <- function(variavel, ordem_xml, bloco_id) {
  variavel <- toupper(as.character(variavel))

  if (is.na(variavel) || variavel == "") {
    return(list(
      escopo = NA_character_,
      filtro_xml = NA_character_,
      filtro_r = NA_character_,
      filtro_base = NA_character_
    ))
  }

  if (variavel == "INACOL" || (!is.na(ordem_xml) && ordem_xml <= 8)) {
    return(list(
      escopo = "IDENTIFICACAO_OU_CONTROLE",
      filtro_xml = NA_character_,
      filtro_r = NA_character_,
      filtro_base = NA_character_
    ))
  }

  if (startsWith(variavel, "INU") || (!is.na(bloco_id) && suppressWarnings(as.integer(bloco_id)) >= 20)) {
    return(list(
      escopo = "ALOJAMENTO_COLETIVO_INACOL_1",
      filtro_xml = "([INACOL] n.eq 1)",
      filtro_r = "(suppressWarnings(as.numeric(INACOL)) == suppressWarnings(as.numeric(1)))",
      filtro_base = "(PL_NUM(INACOL_SERVIDOR) == PL_NUM(1))"
    ))
  }

  list(
    escopo = "ALOJAMENTO_COMUM_INACOL_DIFERENTE_1",
    filtro_xml = "([INACOL] n.ne 1)",
    filtro_r = "(suppressWarnings(as.numeric(INACOL)) != suppressWarnings(as.numeric(1)))",
    filtro_base = "(PL_NUM(INACOL_SERVIDOR) != PL_NUM(1))"
  )
}

# ------------------------------------------------------------
# 13. Varredura variável a variável
# ------------------------------------------------------------

obter_regras_candidatas_variavel <- function(var_nome, ordem_var, pergunta_pos, pergunta_id, bloco_id, qitem_id, qitem_visible) {

  filtro_inacol <- filtro_inacol_variavel(var_nome, ordem_var, bloco_id)

  if (is.na(pergunta_pos)) {
    componentes_xml <- character()
    componentes_r <- character()
    componentes_base <- character()

    if (!is.na(filtro_inacol$filtro_xml)) {
      componentes_xml <- c(componentes_xml, filtro_inacol$filtro_xml)
      componentes_r <- c(componentes_r, filtro_inacol$filtro_r)
      componentes_base <- c(componentes_base, filtro_inacol$filtro_base)
    }

    expr_xml <- if (length(componentes_xml) == 0) NA_character_ else paste(componentes_xml, collapse = " & ")
    expr_r <- if (length(componentes_r) == 0) NA_character_ else paste(componentes_r, collapse = " & ")
    expr_base <- if (length(componentes_base) == 0) NA_character_ else paste(componentes_base, collapse = " & ")

    return(tibble::tibble(
      escopo_inacol = filtro_inacol$escopo,
      filtro_inacol_xml = filtro_inacol$filtro_xml,
      regras_entrada_xml = NA_character_,
      regras_entrada_r = NA_character_,
      regras_salto_bypass_xml = NA_character_,
      regras_salto_bypass_r = NA_character_,
      regras_start_jump_xml = NA_character_,
      regras_start_jump_r = NA_character_,
      regras_qitem_aplicabilidade_xml = NA_character_,
      regras_qitem_aplicabilidade_r = NA_character_,
      variaveis_precedentes_impactam = NA_character_,
      variaveis_derivadas_condicionantes = NA_character_,
      variaveis_precedentes_nao_dicionario = NA_character_,
      expressao_universo_candidata = expr_xml,
      expressao_universo_r_candidata = expr_r,
      expressao_universo_base_plausibilidade = expr_base,
      observacao_varredura = "Variável não associada a pergunta no XML; aplicado apenas filtro INACOL quando pertinente."
    ))
  }

  vars_precedentes <- variaveis_xml %>%
    filter(!is.na(ordem_xml), ordem_xml < ordem_var) %>%
    pull(variavel) %>%
    unique()

  regras_entrada <- arestas_fluxo %>%
    filter(
      tipo_aresta == "do_setnext",
      !is.na(alvo_pergunta_pos),
      alvo_pergunta_pos == pergunta_pos,
      origem_pergunta_pos < pergunta_pos,
      evento %in% c("next", NA_character_)
    )

  regras_bypass <- arestas_fluxo %>%
    filter(
      tipo_aresta == "do_setnext",
      !is.na(alvo_pergunta_pos),
      origem_pergunta_pos < pergunta_pos,
      alvo_pergunta_pos > pergunta_pos,
      evento %in% c("next", NA_character_)
    )

  regras_internas <- expressoes_condicionais %>%
    filter(pergunta_pos_xml == pergunta_pos)

  regras_start_jump <- regras_aplicabilidade_start_jump %>%
    filter(pergunta_pos_xml == pergunta_pos)

  regras_qi <- qitem_regras %>%
    filter(!is.na(variavel), toupper(variavel) == toupper(var_nome))

  regras_qi_positivas <- regras_qi %>%
    filter(tipo_impacto %in% c("qitem_exibido", "qitem_obrigatorio"))

  regras_qi_bloqueio <- regras_qi %>%
    filter(tipo_impacto %in% c("qitem_ocultado"))

  vars_candidatas <- unique(c(
    unlist(strsplit(paste(regras_entrada$variaveis_condicionantes, collapse = ";"), ";", fixed = TRUE)),
    unlist(strsplit(paste(regras_bypass$variaveis_condicionantes, collapse = ";"), ";", fixed = TRUE)),
    unlist(strsplit(paste(regras_internas$variaveis_referidas, collapse = ";"), ";", fixed = TRUE)),
    unlist(strsplit(paste(regras_start_jump$variaveis_condicionantes, collapse = ";"), ";", fixed = TRUE)),
    unlist(strsplit(paste(extrair_variaveis_expressao(paste(regras_qi$condicao_xml, collapse = " AND ")), collapse = ";"), ";", fixed = TRUE))
  ))

  vars_candidatas <- vars_candidatas[!is.na(vars_candidatas) & trimws(vars_candidatas) != ""]

  vars_precedentes_impactam <- intersect(vars_candidatas, vars_precedentes)
  vars_nao_dicionario <- setdiff(vars_candidatas, variaveis_xml$variavel)
  vars_derivadas_condicionantes <- vars_nao_dicionario

  entrada_xml <- paste(unique(regras_entrada$condicao_xml), collapse = " || ")
  entrada_r <- paste(unique(regras_entrada$condicao_r_candidata), collapse = " || ")
  entrada_base <- paste(unique(regras_entrada$condicao_base_plausibilidade), collapse = " || ")

  bypass_xml <- paste(unique(regras_bypass$condicao_xml), collapse = " || ")
  bypass_r <- paste(unique(regras_bypass$condicao_r_candidata), collapse = " || ")
  bypass_base <- paste(unique(regras_bypass$condicao_base_plausibilidade), collapse = " || ")

  start_jump_xml <- paste(unique(regras_start_jump$expressao_universo_xml), collapse = " && ")
  start_jump_r <- paste(unique(regras_start_jump$expressao_universo_r), collapse = " & ")
  start_jump_base <- paste(unique(regras_start_jump$expressao_universo_base_plausibilidade), collapse = " & ")

  qitem_pos_xml <- paste(unique(regras_qi_positivas$condicao_xml), collapse = " || ")
  qitem_pos_r <- paste(unique(regras_qi_positivas$condicao_r), collapse = " || ")
  qitem_pos_base <- paste(unique(regras_qi_positivas$condicao_base_plausibilidade), collapse = " || ")

  qitem_bloq_xml <- paste(unique(regras_qi_bloqueio$condicao_xml), collapse = " || ")
  qitem_bloq_r <- paste(unique(regras_qi_bloqueio$condicao_r), collapse = " || ")
  qitem_bloq_base <- paste(unique(regras_qi_bloqueio$condicao_base_plausibilidade), collapse = " || ")

  componentes_universo_xml <- character()
  componentes_universo_r <- character()
  componentes_universo_base <- character()

  if (!is.na(filtro_inacol$filtro_xml)) {
    componentes_universo_xml <- c(componentes_universo_xml, filtro_inacol$filtro_xml)
    componentes_universo_r <- c(componentes_universo_r, filtro_inacol$filtro_r)
    componentes_universo_base <- c(componentes_universo_base, filtro_inacol$filtro_base)
  }

  if (nchar(trimws(start_jump_xml)) > 0) {
    componentes_universo_xml <- c(componentes_universo_xml, paste0("(", start_jump_xml, ")"))
    componentes_universo_r <- c(componentes_universo_r, paste0("(", start_jump_r, ")"))
    componentes_universo_base <- c(componentes_universo_base, paste0("(", start_jump_base, ")"))
  }

  if (nchar(trimws(entrada_xml)) > 0 && entrada_xml != "TRUE") {
    componentes_universo_xml <- c(componentes_universo_xml, paste0("(", entrada_xml, ")"))
    componentes_universo_r <- c(componentes_universo_r, paste0("(", entrada_r, ")"))
    componentes_universo_base <- c(componentes_universo_base, paste0("(", entrada_base, ")"))
  }

  if (nchar(trimws(bypass_xml)) > 0 && bypass_xml != "TRUE") {
    componentes_universo_xml <- c(componentes_universo_xml, paste0("!(", bypass_xml, ")"))
    componentes_universo_r <- c(componentes_universo_r, paste0("!(", bypass_r, ")"))
    componentes_universo_base <- c(componentes_universo_base, paste0("!(", bypass_base, ")"))
  }

  # Qitem visible="no" normalmente depende de regra de exibição/obrigatoriedade.
  if (!is.na(qitem_visible) && tolower(qitem_visible) == "no" && nchar(trimws(qitem_pos_xml)) > 0) {
    componentes_universo_xml <- c(componentes_universo_xml, paste0("(", qitem_pos_xml, ")"))
    componentes_universo_r <- c(componentes_universo_r, paste0("(", qitem_pos_r, ")"))
    componentes_universo_base <- c(componentes_universo_base, paste0("(", qitem_pos_base, ")"))
  }

  if (nchar(trimws(qitem_bloq_xml)) > 0 && qitem_bloq_xml != "TRUE") {
    componentes_universo_xml <- c(componentes_universo_xml, paste0("!(", qitem_bloq_xml, ")"))
    componentes_universo_r <- c(componentes_universo_r, paste0("!(", qitem_bloq_r, ")"))
    componentes_universo_base <- c(componentes_universo_base, paste0("!(", qitem_bloq_base, ")"))
  }

  expressao_universo <- if (length(componentes_universo_xml) == 0) {
    "TRUE ou regra não identificada automaticamente"
  } else {
    limpar_true_residual(paste(componentes_universo_xml, collapse = " & "))
  }

  expressao_universo_r <- if (length(componentes_universo_r) == 0) {
    "TRUE ou regra não identificada automaticamente"
  } else {
    limpar_true_residual(paste(componentes_universo_r, collapse = " & "))
  }

  expressao_universo_base <- if (length(componentes_universo_base) == 0) {
    NA_character_
  } else {
    limpar_true_residual(paste(componentes_universo_base, collapse = " & "))
  }

  obs <- c()

  if (!is.na(filtro_inacol$filtro_xml)) {
    obs <- c(obs, paste0("Filtro INACOL aplicado: ", filtro_inacol$filtro_xml, "."))
  }

  if (nrow(regras_start_jump) > 0) {
    obs <- c(obs, "Regra de aplicabilidade capturada em event start com jump; universo é negação da condição de bypass.")
  }

  if (nrow(regras_entrada) == 0) {
    obs <- c(obs, "Sem regra condicional explícita de entrada por setnext.")
  }

  if (nrow(regras_bypass) == 0) {
    obs <- c(obs, "Sem salto condicional anterior que ultrapasse a pergunta.")
  }

  if (!is.na(qitem_visible) && tolower(qitem_visible) == "no") {
    obs <- c(obs, "Variável associada a qitem inicialmente invisível; qitem id usado para buscar show_clear/setoptional=false.")
  }

  if (nrow(regras_qi_positivas) > 0 || nrow(regras_qi_bloqueio) > 0) {
    obs <- c(obs, "Regras internas por qitem id incorporadas como candidatas.")
  }

  if (length(vars_precedentes_impactam) == 0 && length(vars_derivadas_condicionantes) == 0) {
    obs <- c(obs, "Nenhuma variável precedente candidata identificada automaticamente além dos filtros estruturais.")
  }

  tibble::tibble(
    escopo_inacol = filtro_inacol$escopo,
    filtro_inacol_xml = filtro_inacol$filtro_xml,
    regras_entrada_xml = ifelse(entrada_xml == "", NA_character_, entrada_xml),
    regras_entrada_r = ifelse(entrada_r == "", NA_character_, entrada_r),
    regras_salto_bypass_xml = ifelse(bypass_xml == "", NA_character_, bypass_xml),
    regras_salto_bypass_r = ifelse(bypass_r == "", NA_character_, bypass_r),
    regras_start_jump_xml = ifelse(start_jump_xml == "", NA_character_, start_jump_xml),
    regras_start_jump_r = ifelse(start_jump_r == "", NA_character_, start_jump_r),
    regras_qitem_aplicabilidade_xml = paste(c(qitem_pos_xml, paste0("BLOQUEIO: ", qitem_bloq_xml)), collapse = " | "),
    regras_qitem_aplicabilidade_r = paste(c(qitem_pos_r, paste0("BLOQUEIO: ", qitem_bloq_r)), collapse = " | "),
    variaveis_precedentes_impactam = paste(vars_precedentes_impactam, collapse = ";"),
    variaveis_derivadas_condicionantes = paste(vars_derivadas_condicionantes, collapse = ";"),
    variaveis_precedentes_nao_dicionario = paste(vars_nao_dicionario, collapse = ";"),
    expressao_universo_candidata = expressao_universo,
    expressao_universo_r_candidata = expressao_universo_r,
    expressao_universo_base_plausibilidade = expressao_universo_base,
    observacao_varredura = paste(obs, collapse = " ")
  )
}

regras_candidatas <- purrr::map_dfr(seq_len(nrow(variaveis_xml)), function(i) {
  v <- variaveis_xml[i, ]

  regra <- obter_regras_candidatas_variavel(
    var_nome = v$variavel,
    ordem_var = v$ordem_xml,
    pergunta_pos = v$pergunta_pos_xml,
    pergunta_id = v$pergunta_id,
    bloco_id = v$bloco_id,
    qitem_id = v$qitem_id,
    qitem_visible = v$qitem_visible
  )

  dplyr::bind_cols(v, regra)
}) %>%
  mutate(
    fonte_regra = "VARREDURA_XML_QITEM_INACOL",
    status_regra = case_when(
      !is.na(expressao_universo_candidata) &
        expressao_universo_candidata != "TRUE ou regra não identificada automaticamente" ~ "candidata_identificada",
      TRUE ~ "revisar_manual"
    )
  ) %>%
  arrange(ordem_xml, variavel)

# ------------------------------------------------------------
# 14. Gravar saídas
# ------------------------------------------------------------

readr::write_excel_csv2(variaveis_xml, arquivo_saida_variaveis, na = "")
readr::write_excel_csv2(perguntas, arquivo_saida_perguntas, na = "")
readr::write_excel_csv2(qitems, arquivo_saida_qitems, na = "")
readr::write_excel_csv2(expressoes_condicionais, arquivo_saida_expressoes, na = "")
readr::write_excel_csv2(regras_aplicabilidade_start_jump, arquivo_saida_aplicabilidade, na = "")
readr::write_excel_csv2(qitem_regras, arquivo_saida_qitem_regras, na = "")
readr::write_excel_csv2(arestas_fluxo, arquivo_saida_arestas, na = "")
readr::write_excel_csv2(regras_candidatas, arquivo_saida_regras, na = "")
saveRDS(regras_candidatas, arquivo_saida_regras_rds)

# ------------------------------------------------------------
# 15. Relatório HTML
# ------------------------------------------------------------

colunas_html <- c(
  "ordem_xml",
  "variavel",
  "tipo_xml",
  "descricao_variavel",
  "pergunta_id",
  "pergunta_label",
  "qitem_id",
  "qitem_type",
  "qitem_visible",
  "bloco_id",
  "bloco_titulo",
  "escopo_inacol",
  "filtro_inacol_xml",
  "variaveis_precedentes_impactam",
  "variaveis_derivadas_condicionantes",
  "regras_entrada_xml",
  "regras_salto_bypass_xml",
  "regras_start_jump_xml",
  "regras_qitem_aplicabilidade_xml",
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
<title>RGPH4 - Varredura XML de indivíduo com INACOL e qitem</title>
<style>
body { font-family: Arial, sans-serif; margin: 24px; background: #f5f7fa; color: #222; }
h1 { color: #12355b; }
.card { background: #fff; border-left: 5px solid #12355b; padding: 12px 16px; margin-bottom: 18px; }
.nota { background: #fff3cd; border: 1px solid #ffeeba; padding: 12px 16px; margin-bottom: 18px; }
.wrap { overflow-x: auto; background: #fff; border: 1px solid #d0d7de; }
table { border-collapse: collapse; width: 100%; font-size: 12px; table-layout: fixed; }
th, td { border: 1px solid #d0d7de; padding: 7px; vertical-align: top; overflow-wrap: anywhere; }
th { background: #12355b; color: white; position: sticky; top: 0; }
tr:nth-child(even) { background: #f0f3f7; }
.footer { margin-top: 20px; font-size: 12px; color: #666; }
</style>
</head>
<body>
<h1>RGPH4 - Varredura XML de indivíduo com INACOL e qitem</h1>
<div class='card'>
<p><strong>XML:</strong> ", html_escape(arquivo_xml_individuo), "</p>
<p><strong>Variáveis no dicionário XML:</strong> ", nrow(variaveis_xml), "</p>
<p><strong>Perguntas identificadas:</strong> ", nrow(perguntas), "</p>
<p><strong>Qitems identificados:</strong> ", nrow(qitems), "</p>
<p><strong>Expressões condicionais identificadas:</strong> ", nrow(expressoes_condicionais), "</p>
<p><strong>Regras event start + jump:</strong> ", nrow(regras_aplicabilidade_start_jump), "</p>
<p><strong>Regras por qitem id:</strong> ", nrow(qitem_regras), "</p>
<p><strong>Arestas de fluxo identificadas:</strong> ", nrow(arestas_fluxo), "</p>
<p><strong>Atualizado em:</strong> ", html_escape(as.character(Sys.time())), "</p>
</div>
<div class='nota'>
<p><strong>Interpretação metodológica:</strong></p>
<ul>
<li>INACOL = 1 identifica alojamento coletivo.</li>
<li>Variáveis INU são classificadas como variáveis de alojamento coletivo e recebem filtro INACOL = 1.</li>
<li>Variáveis não INU do questionário individual comum recebem filtro INACOL != 1.</li>
<li>Alvos de salto são resolvidos considerando question id, block id e qitem id.</li>
<li>Regras por qitem id, como show_clear, hide_clear e setoptional, são registradas e usadas como candidatas de aplicabilidade de campos internos.</li>
</ul>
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
# 16. Mensagem final
# ------------------------------------------------------------

cat("============================================================\n")
cat("Varredura do XML de indivíduo concluída\n")
cat("XML:", arquivo_xml_individuo, "\n")
cat("Variáveis:", nrow(variaveis_xml), "\n")
cat("Perguntas:", nrow(perguntas), "\n")
cat("Qitems:", nrow(qitems), "\n")
cat("Expressões condicionais:", nrow(expressoes_condicionais), "\n")
cat("Regras event start + jump:", nrow(regras_aplicabilidade_start_jump), "\n")
cat("Regras qitem:", nrow(qitem_regras), "\n")
cat("Arestas de fluxo:", nrow(arestas_fluxo), "\n")
cat("Regras candidatas:", nrow(regras_candidatas), "\n")
cat("CSV principal:", arquivo_saida_regras, "\n")
cat("RDS principal:", arquivo_saida_regras_rds, "\n")
cat("HTML:", arquivo_saida_html, "\n")
cat("============================================================\n")
