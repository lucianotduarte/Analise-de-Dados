# ============================================================================
# Script: 20d_preparar_regras_codificacao_plausibilidade.R
# Projeto: RGPH4 - Plausibilidade
# Objetivo:
#   Ler as regras candidatas geradas pelos scripts 20b e preparar uma regra
#   final de codificação para o script 21.
#
# Entrada:
#   output_plausibilidade_rgph4/01_regras_e_dicionarios/
#   varredura_<modulo>_regras_candidatas_universo.rds
#
# Regra principal de entrada:
#   expressao_universo_r_candidata
#
# Saída principal:
#   regras_codificacao_plausibilidade.rds
#
# Convenção adotada:
#   - TRUE isolado significa universo total.
#   - TRUE acompanhado de outra condição deve ser descartado.
#   - Operadores || e && são convertidos para | e &, para avaliação vetorial.
#   - Condições operacionais como VISITA != 1 devem ser preservadas.
# ============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
  library(readr)
  library(openxlsx)
  library(tidyr)
  library(purrr)
})

# ----------------------------------------------------------------------------
# 1. Caminhos
# ----------------------------------------------------------------------------

pasta_regras <- "C:\\Users\\AI-TIC--03\\Documents\\Guine Buissau\\Análise de dados\\output_plausibilidade_rgph4\\01_regras_e_dicionarios"

arquivo_saida_rds <- file.path(pasta_regras, "regras_codificacao_plausibilidade.rds")
arquivo_saida_csv <- file.path(pasta_regras, "regras_codificacao_plausibilidade.csv")
arquivo_saida_xlsx <- file.path(pasta_regras, "regras_codificacao_plausibilidade.xlsx")
relatorio_saida_xlsx <- file.path(pasta_regras, "relatorio_21a_preparacao_regras_codificacao.xlsx")

# ----------------------------------------------------------------------------
# 2. Funções auxiliares
# ----------------------------------------------------------------------------

normalizar_texto <- function(x) {
  x <- as.character(x)
  x <- str_squish(x)
  x[x %in% c("", "NA", "NaN", "NULL", "null")] <- NA_character_
  x
}

normalizar_status <- function(x) {
  x <- normalizar_texto(x)
  x <- if_else(is.na(x), "Valor inválido", x)
  x <- if_else(str_to_lower(x) == "indefinido", "Valor inválido", x)
  x
}

normalizar_tipo <- function(x) {
  x <- str_to_upper(normalizar_texto(x))
  case_when(
    x %in% c("N", "NUM", "NUMERICO", "NUMÉRICO", "NUMBER", "INTEGER", "DOUBLE") ~ "N",
    x %in% c("A", "ALFA", "ALFANUMERICO", "ALFANUMÉRICO", "CHAR", "CHARACTER", "TEXT") ~ "A",
    TRUE ~ x
  )
}

normalizar_tamanho <- function(x) {
  x <- normalizar_texto(x)
  suppressWarnings(as.integer(str_extract(x, "\\d+")))
}

converter_vazio_para_na <- function(df) {
  df %>% mutate(across(where(is.character), ~ na_if(str_squish(.x), "")))
}

padronizar_nomes_colunas <- function(df) {
  names(df) <- names(df) %>%
    str_replace_all("\\s+", "_") %>%
    str_replace_all("[^A-Za-z0-9_]", "_") %>%
    str_to_lower()
  df
}

coluna_ou_na <- function(df, possibilidades) {
  nomes <- names(df)
  achou <- possibilidades[possibilidades %in% nomes]
  if (length(achou) == 0) return(rep(NA_character_, nrow(df)))
  df[[achou[1]]]
}

extrair_modulo_arquivo <- function(arquivo) {
  nome <- basename(arquivo)
  nome <- str_remove(nome, "^varredura_")
  nome <- str_remove(nome, "_regras_candidatas_universo\\.rds$")
  nome
}

padronizar_expressao_r <- function(x) {
  x <- normalizar_texto(x)
  x <- str_replace_all(x, "\\bIDADE_INDIVIDUO_EM_ANOS\\b", "IDADE_INDIVIDUO_EM_ANOS_SERVIDOR")
  x
}

# Remove TRUE quando TRUE aparece junto com outra condição.
# Exemplo:
#   (X || TRUE)        -> (X)
#   (TRUE || X)        -> (X)
#   (X && TRUE)        -> (X)
#   !(TRUE || VISITA)  -> !(VISITA)
# TRUE isolado é preservado.
limpar_true_neutro <- function(expr) {
  expr <- padronizar_expressao_r(expr)

  if (is.na(expr)) return(NA_character_)
  if (expr == "TRUE ou regra não identificada automaticamente") return(expr)

  x <- expr
  x <- str_replace_all(x, "\\|\\|", "|")
  x <- str_replace_all(x, "&&", "&")
  x <- str_replace_all(x, "\\s+", " ")

  if (str_squish(x) %in% c("TRUE", "(TRUE)")) return("TRUE")

  anterior <- NA_character_
  while (!identical(anterior, x)) {
    anterior <- x

    # TRUE à direita de OR/AND: X | TRUE -> X ; X & TRUE -> X
    x <- str_replace_all(x, "\\s*\\|\\s*TRUE\\b", "")
    x <- str_replace_all(x, "\\s*&\\s*TRUE\\b", "")

    # TRUE à esquerda de OR/AND: TRUE | X -> X ; TRUE & X -> X
    x <- str_replace_all(x, "\\bTRUE\\s*\\|\\s*", "")
    x <- str_replace_all(x, "\\bTRUE\\s*&\\s*", "")

    # Limpeza leve de espaços e parênteses vazios gerados por simplificação.
    x <- str_replace_all(x, "\\(\\s*\\)", "")
    x <- str_replace_all(x, "\\s+", " ")
    x <- str_squish(x)
  }

  if (x %in% c("", "()")) x <- "TRUE"
  x
}

validar_sintaxe_regra <- function(expr) {
  expr <- normalizar_texto(expr)
  if (is.na(expr) || expr == "TRUE ou regra não identificada automaticamente") return(FALSE)
  ok <- tryCatch({ parse(text = expr); TRUE }, error = function(e) FALSE)
  ok
}

ler_rds_regras <- function(arquivo) {
  obj <- readRDS(arquivo)
  if (!inherits(obj, "data.frame")) {
    stop("O arquivo RDS não contém data.frame/tibble: ", arquivo, call. = FALSE)
  }

  as_tibble(obj) %>%
    padronizar_nomes_colunas() %>%
    converter_vazio_para_na() %>%
    mutate(
      arquivo_origem = basename(arquivo),
      caminho_origem = arquivo,
      modulo_arquivo = extrair_modulo_arquivo(arquivo)
    )
}

# ----------------------------------------------------------------------------
# 3. Leitura das regras 20b
# ----------------------------------------------------------------------------

if (!dir.exists(pasta_regras)) {
  stop("Pasta de regras não encontrada: ", pasta_regras, call. = FALSE)
}

arquivos_rds <- list.files(
  pasta_regras,
  pattern = "^varredura_.*_regras_candidatas_universo\\.rds$",
  full.names = TRUE,
  recursive = FALSE
)

if (length(arquivos_rds) == 0) {
  stop("Nenhum RDS de regras candidatas encontrado em: ", pasta_regras, call. = FALSE)
}

base_bruta <- map_dfr(arquivos_rds, ler_rds_regras)

indice_arquivos <- tibble(
  arquivo = basename(arquivos_rds),
  caminho = arquivos_rds,
  modulo = map_chr(arquivos_rds, extrair_modulo_arquivo)
)

# ----------------------------------------------------------------------------
# 4. Preparação da regra final de codificação
# ----------------------------------------------------------------------------

regras_codificacao <- base_bruta %>%
  mutate(
    modulo = normalizar_texto(coluna_ou_na(cur_data(), c("modulo", "modulo_rgph", "nome_modulo"))),
    modulo = if_else(is.na(modulo), normalizar_texto(modulo_arquivo), modulo),
    variavel = normalizar_texto(coluna_ou_na(cur_data(), c("variavel", "variable", "nome_variavel", "var", "campo"))),
    question = normalizar_texto(coluna_ou_na(cur_data(), c("question", "alias", "pergunta", "questao"))),
    descricao = normalizar_texto(coluna_ou_na(cur_data(), c("descricao_variavel", "descricao", "descrição", "label", "rotulo", "rótulo"))),
    tipo = normalizar_tipo(coluna_ou_na(cur_data(), c("tipo", "tipo_xml", "type", "classe"))),
    tamanho = normalizar_tamanho(coluna_ou_na(cur_data(), c("tamanho", "tamanho_xml", "size", "length", "comprimento"))),
    ordem_xml = suppressWarnings(as.integer(coluna_ou_na(cur_data(), c("ordem_xml", "ordem", "order")))),
    pergunta_id = normalizar_texto(coluna_ou_na(cur_data(), c("pergunta_id", "question_id"))),
    pergunta_label = normalizar_texto(coluna_ou_na(cur_data(), c("pergunta_label", "question_label"))),
    bloco_id = normalizar_texto(coluna_ou_na(cur_data(), c("bloco_id", "block_id"))),
    bloco_titulo = normalizar_texto(coluna_ou_na(cur_data(), c("bloco_titulo", "block_title"))),
    regras_entrada_xml = normalizar_texto(coluna_ou_na(cur_data(), c("regras_entrada_xml"))),
    regras_entrada_r = padronizar_expressao_r(coluna_ou_na(cur_data(), c("regras_entrada_r"))),
    regras_salto_bypass_xml = normalizar_texto(coluna_ou_na(cur_data(), c("regras_salto_bypass_xml"))),
    regras_salto_bypass_r = padronizar_expressao_r(coluna_ou_na(cur_data(), c("regras_salto_bypass_r"))),
    regras_start_false_jump_xml = normalizar_texto(coluna_ou_na(cur_data(), c("regras_start_false_jump_xml"))),
    regras_start_false_jump_r = padronizar_expressao_r(coluna_ou_na(cur_data(), c("regras_start_false_jump_r"))),
    variaveis_precedentes_impactam = normalizar_texto(coluna_ou_na(cur_data(), c("variaveis_precedentes_impactam"))),
    variaveis_derivadas_condicionantes = normalizar_texto(coluna_ou_na(cur_data(), c("variaveis_derivadas_condicionantes"))),
    variaveis_precedentes_nao_dicionario = normalizar_texto(coluna_ou_na(cur_data(), c("variaveis_precedentes_nao_dicionario"))),
    expressao_universo_candidata = normalizar_texto(coluna_ou_na(cur_data(), c("expressao_universo_candidata"))),
    expressao_universo_r_candidata = padronizar_expressao_r(coluna_ou_na(cur_data(), c("expressao_universo_r_candidata"))),
    expressao_universo_base_plausibilidade = padronizar_expressao_r(coluna_ou_na(cur_data(), c("expressao_universo_base_plausibilidade"))),
    regra_codificacao_r = map_chr(expressao_universo_r_candidata, limpar_true_neutro),
    regra_preenchimento_r = regra_codificacao_r,
    regra_preenchimento_base_plausibilidade = regra_codificacao_r,
    regra_alterada_pelo_21a = coalesce(expressao_universo_r_candidata, "") != coalesce(regra_codificacao_r, ""),
    regra_sintaxe_valida = map_lgl(regra_codificacao_r, validar_sintaxe_regra),
    tem_regra_preenchimento = !is.na(regra_codificacao_r) &
      regra_codificacao_r != "TRUE ou regra não identificada automaticamente",
    tem_regra_base_plausibilidade = tem_regra_preenchimento,
    observacao_varredura = normalizar_texto(coluna_ou_na(cur_data(), c("observacao_varredura", "observacao", "observação"))),
    fonte_regra = normalizar_texto(coluna_ou_na(cur_data(), c("fonte_regra", "fonte", "origem", "source"))),
    status_regra = normalizar_status(coluna_ou_na(cur_data(), c("status_regra", "status", "situacao", "situação"))),
    fonte = if_else(is.na(fonte_regra), "scripts_20b_rds_21a", fonte_regra),
    problema_preparacao = case_when(
      is.na(modulo) ~ "Módulo ausente",
      is.na(variavel) ~ "Variável ausente",
      is.na(expressao_universo_r_candidata) ~ "Regra de preenchimento ausente em expressao_universo_r_candidata",
      expressao_universo_r_candidata == "TRUE ou regra não identificada automaticamente" ~ "Regra de preenchimento não identificada automaticamente",
      !regra_sintaxe_valida ~ "Regra de codificação com sintaxe R inválida após limpeza do TRUE",
      TRUE ~ NA_character_
    ),
    status_preparacao = case_when(
      !is.na(problema_preparacao) ~ "REVISAR",
      status_regra == "Valor inválido" ~ "REVISAR",
      TRUE ~ "OK"
    )
  ) %>%
  transmute(
    arquivo_origem,
    caminho_origem,
    modulo,
    ordem_xml,
    variavel,
    question,
    descricao,
    tipo,
    tamanho,
    pergunta_id,
    pergunta_label,
    bloco_id,
    bloco_titulo,
    regras_entrada_xml,
    regras_entrada_r,
    regras_salto_bypass_xml,
    regras_salto_bypass_r,
    regras_start_false_jump_xml,
    regras_start_false_jump_r,
    variaveis_precedentes_impactam,
    variaveis_derivadas_condicionantes,
    variaveis_precedentes_nao_dicionario,
    expressao_universo_candidata,
    expressao_universo_r_candidata,
    expressao_universo_base_plausibilidade,
    regra_codificacao_r,
    regra_preenchimento_r,
    regra_preenchimento_base_plausibilidade,
    regra_alterada_pelo_21a,
    regra_sintaxe_valida,
    tem_regra_preenchimento,
    tem_regra_base_plausibilidade,
    observacao_varredura,
    fonte,
    status_regra,
    problema_preparacao,
    status_preparacao
  ) %>%
  distinct(modulo, variavel, regra_codificacao_r, arquivo_origem, .keep_all = TRUE) %>%
  arrange(modulo, ordem_xml, variavel)

# ----------------------------------------------------------------------------
# 5. Diagnósticos e salvamento
# ----------------------------------------------------------------------------

resumo_por_modulo <- regras_codificacao %>%
  group_by(modulo) %>%
  summarise(
    variaveis = n_distinct(variavel, na.rm = TRUE),
    linhas_regras = n(),
    regras_alteradas_pelo_21a = sum(regra_alterada_pelo_21a, na.rm = TRUE),
    regras_sintaxe_invalida = sum(!regra_sintaxe_valida, na.rm = TRUE),
    revisar = sum(status_preparacao == "REVISAR", na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(modulo)

regras_alteradas <- regras_codificacao %>%
  filter(regra_alterada_pelo_21a) %>%
  select(modulo, ordem_xml, variavel, expressao_universo_r_candidata, regra_codificacao_r, status_preparacao, problema_preparacao)

problemas_preparacao <- regras_codificacao %>%
  filter(status_preparacao == "REVISAR" | !is.na(problema_preparacao)) %>%
  select(modulo, ordem_xml, variavel, expressao_universo_r_candidata, regra_codificacao_r, regra_sintaxe_valida, status_preparacao, problema_preparacao)

diagnostico_geral <- tibble(
  arquivos_rds_lidos = length(arquivos_rds),
  linhas_regras = nrow(regras_codificacao),
  variaveis_distintas = n_distinct(regras_codificacao$variavel, na.rm = TRUE),
  regras_alteradas_pelo_21a = sum(regras_codificacao$regra_alterada_pelo_21a, na.rm = TRUE),
  regras_revisar = sum(regras_codificacao$status_preparacao == "REVISAR", na.rm = TRUE)
)

saveRDS(regras_codificacao, arquivo_saida_rds)
write_csv2(regras_codificacao, arquivo_saida_csv, na = "")

wb <- createWorkbook()
addWorksheet(wb, "regras_codificacao")
writeData(wb, "regras_codificacao", regras_codificacao)
freezePane(wb, "regras_codificacao", firstRow = TRUE)
addFilter(wb, "regras_codificacao", row = 1, cols = seq_len(ncol(regras_codificacao)))
setColWidths(wb, "regras_codificacao", cols = 1:ncol(regras_codificacao), widths = "auto")
saveWorkbook(wb, arquivo_saida_xlsx, overwrite = TRUE)

wb_rel <- createWorkbook()
addWorksheet(wb_rel, "indice_arquivos")
writeData(wb_rel, "indice_arquivos", indice_arquivos)
setColWidths(wb_rel, "indice_arquivos", cols = 1:ncol(indice_arquivos), widths = "auto")

addWorksheet(wb_rel, "diagnostico_geral")
writeData(wb_rel, "diagnostico_geral", diagnostico_geral)
setColWidths(wb_rel, "diagnostico_geral", cols = 1:ncol(diagnostico_geral), widths = "auto")

addWorksheet(wb_rel, "resumo_por_modulo")
writeData(wb_rel, "resumo_por_modulo", resumo_por_modulo)
setColWidths(wb_rel, "resumo_por_modulo", cols = 1:ncol(resumo_por_modulo), widths = "auto")

addWorksheet(wb_rel, "regras_alteradas")
writeData(wb_rel, "regras_alteradas", regras_alteradas)
if (ncol(regras_alteradas) > 0) {
  freezePane(wb_rel, "regras_alteradas", firstRow = TRUE)
  addFilter(wb_rel, "regras_alteradas", row = 1, cols = seq_len(ncol(regras_alteradas)))
  setColWidths(wb_rel, "regras_alteradas", cols = 1:ncol(regras_alteradas), widths = "auto")
}

addWorksheet(wb_rel, "problemas_preparacao")
writeData(wb_rel, "problemas_preparacao", problemas_preparacao)
if (ncol(problemas_preparacao) > 0) {
  freezePane(wb_rel, "problemas_preparacao", firstRow = TRUE)
  addFilter(wb_rel, "problemas_preparacao", row = 1, cols = seq_len(ncol(problemas_preparacao)))
  setColWidths(wb_rel, "problemas_preparacao", cols = 1:ncol(problemas_preparacao), widths = "auto")
}

saveWorkbook(wb_rel, relatorio_saida_xlsx, overwrite = TRUE)

message("------------------------------------------------------------")
message("Script 21a concluído com sucesso.")
message("Regras preparadas: ", arquivo_saida_rds)
message("CSV: ", arquivo_saida_csv)
message("XLSX: ", arquivo_saida_xlsx)
message("Relatório: ", relatorio_saida_xlsx)
message("------------------------------------------------------------")

print(diagnostico_geral)
