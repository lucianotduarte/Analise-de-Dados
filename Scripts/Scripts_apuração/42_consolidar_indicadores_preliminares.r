# -*- coding: UTF-8 -*-
# ============================================================
# RGPH4 - Etapa 3: Indicadores derivados preliminares
# Script 42: Consolidar indicadores preliminares da Etapa 3
# Arquivo: 42_consolidar_indicadores_preliminares.R
# ============================================================
# Objetivo:
# - Carregar a configuração da Etapa 3.
# - Localizar e carregar os produtos gerados pelos scripts 33 a 41.
# - Consolidar indicadores-chave em uma única tabela longa.
# - Consolidar as principais tabelas de indicadores nacionais, regionais e por DR,
#   quando disponíveis.
# - Gerar diagnóstico de completude dos produtos da Etapa 3.
# - Gerar inventário dos arquivos produzidos na pasta de indicadores preliminares.
# - Gerar um relatório HTML geral para sala de veille e coordenação técnica.
#
# Scripts esperados na consolidação:
# - 33: Indicadores demográficos.
# - 34: Indicadores de educação.
# - 35: Indicadores de trabalho.
# - 35b: Indicadores complementares de trabalho e rendimento.
# - 36: Indicadores de nupcialidade e fecundidade.
# - 36b: Indicadores de migração interna e imigração internacional.
# - 37: Indicadores de mortalidade.
# - 38: Indicadores de emigração internacional.
# - 39: Indicadores de agregado familiar.
# - 40: Indicadores de alojamento.
# - 41: Indicadores de edifício.
#
# Observação metodológica:
# Este script não recalcula indicadores temáticos. Ele apenas consolida produtos
# já gerados pelos scripts anteriores. Produtos ausentes são registrados no
# diagnóstico, mas não interrompem a execução.
# ============================================================

options(stringsAsFactors = FALSE, scipen = 999, encoding = "UTF-8", warn = 1)

inicio_script_42 <- Sys.time()

cat("============================================================\n")
cat("RGPH4 - Etapa 3: Script 42 - Consolidação geral\n")
cat("Início:", format(inicio_script_42, "%Y-%m-%d %H:%M:%S"), "\n")
cat("============================================================\n\n")

# ============================================================
# 1. Carregar configuração do script 31, se necessário
# ============================================================

normalizar_caminho_local <- function(path) {
  normalizePath(path, winslash = "/", mustWork = FALSE)
}

localizar_script_31 <- function() {
  candidato_padrao <- "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/Scripts/scripts_indicadores_preliminares_rgph4/31_configuracao_indicadores_preliminares.R"

  candidatos <- unique(normalizar_caminho_local(c(
    file.path(getwd(), "31_configuracao_indicadores_preliminares.R"),
    file.path(dirname(getwd()), "31_configuracao_indicadores_preliminares.R"),
    candidato_padrao,
    file.path("C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/Scripts/scripts_validacao_rgph4", "31_configuracao_indicadores_preliminares.R")
  )))

  candidatos[file.exists(candidatos)][1]
}

if (!exists("config_indicadores", inherits = TRUE)) {
  script_31 <- localizar_script_31()

  if (is.na(script_31) || length(script_31) == 0) {
    stop(
      "O objeto 'config_indicadores' não existe e o script 31 não foi encontrado. ",
      "Execute primeiro o script 31_configuracao_indicadores_preliminares.R.",
      call. = FALSE
    )
  }

  cat("Carregando configuração pelo script 31:\n", script_31, "\n\n")
  source(script_31, encoding = "UTF-8")
}

pasta_scripts_indicadores_recomendada <- criar_pasta(
  file.path(pasta_raiz, "Scripts", "scripts_indicadores_preliminares_rgph4")
)

if (!exists("pasta_scripts", inherits = TRUE) || basename(pasta_scripts) != "scripts_indicadores_preliminares_rgph4") {
  pasta_scripts <- pasta_scripts_indicadores_recomendada
}

# ============================================================
# 2. Pacotes necessários
# ============================================================

pacotes_obrigatorios_42 <- c("dplyr", "readr", "stringr", "tidyr")
pacotes_ausentes_42 <- pacotes_obrigatorios_42[
  !vapply(pacotes_obrigatorios_42, requireNamespace, logical(1), quietly = TRUE)
]

if (length(pacotes_ausentes_42) > 0) {
  stop(
    "Pacotes obrigatórios ausentes para o script 42: ",
    paste(pacotes_ausentes_42, collapse = ", "),
    ". Instale com install.packages(c(",
    paste(sprintf('"%s"', pacotes_ausentes_42), collapse = ", "),
    ")).",
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(tidyr)
})

usar_ggplot2 <- requireNamespace("ggplot2", quietly = TRUE)
if (usar_ggplot2) suppressPackageStartupMessages(library(ggplot2))

# ============================================================
# 3. Fallbacks de funções da configuração, se necessário
# ============================================================

if (!exists("criar_pasta", inherits = TRUE)) {
  criar_pasta <- function(path) {
    if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
    normalizePath(path, winslash = "/", mustWork = FALSE)
  }
}

if (!exists("salvar_rds_seguro", inherits = TRUE)) {
  salvar_rds_seguro <- function(obj, arquivo) {
    criar_pasta(dirname(arquivo))
    saveRDS(obj, arquivo)
    invisible(arquivo)
  }
}

if (!exists("salvar_csv_seguro", inherits = TRUE)) {
  salvar_csv_seguro <- function(df, arquivo) {
    criar_pasta(dirname(arquivo))
    readr::write_csv2(df, arquivo, na = "")
    invisible(arquivo)
  }
}

if (!exists("esc_html", inherits = TRUE)) {
  esc_html <- function(x) {
    x <- as.character(x)
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    x <- gsub('"', "&quot;", x, fixed = TRUE)
    x
  }
}

if (!exists("normalizar_caminho", inherits = TRUE)) {
  normalizar_caminho <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)
}

if (!exists("criar_tabela_html", inherits = TRUE)) {
  criar_tabela_html <- function(df, max_linhas = 200) {
    if (is.null(df) || nrow(df) == 0) return("<p><em>Sem registros.</em></p>")
    df <- as.data.frame(df, stringsAsFactors = FALSE)
    if (nrow(df) > max_linhas) df <- utils::head(df, max_linhas)
    cab <- paste0("<th>", esc_html(names(df)), "</th>", collapse = "")
    linhas <- apply(df, 1, function(r) paste0("<tr>", paste0("<td>", esc_html(r), "</td>", collapse = ""), "</tr>"))
    paste0("<table><thead><tr>", cab, "</tr></thead><tbody>", paste(linhas, collapse = "\n"), "</tbody></table>")
  }
}

if (!exists("gerar_html_simples", inherits = TRUE)) {
  gerar_html_simples <- function(titulo, corpo, arquivo) {
    criar_pasta(dirname(arquivo))
    html <- paste0(
      "<!doctype html><html><head><meta charset='UTF-8'><title>", esc_html(titulo), "</title>",
      "<style>body{font-family:Arial,sans-serif;margin:24px;}table{border-collapse:collapse;width:100%;font-size:12px;}th,td{border:1px solid #ddd;padding:5px;vertical-align:top;}th{background:#f2f2f2;} .nota{background:#fff8dc;border-left:4px solid #c9a227;padding:10px;margin:12px 0;} .mono{font-family:Consolas,monospace;} .ok{color:#087f23;font-weight:bold;} .erro{color:#b00020;font-weight:bold;} .rodape{font-size:11px;color:#666;margin-top:24px;border-top:1px solid #ddd;padding-top:8px;}</style>",
      "</head><body>", corpo, "</body></html>"
    )
    writeLines(html, arquivo, useBytes = TRUE)
    invisible(arquivo)
  }
}

# ============================================================
# 4. Funções auxiliares da consolidação
# ============================================================

valor_vazio_42 <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

como_numero_42 <- function(x) {
  if (is.numeric(x)) return(x)
  x <- as.character(x)
  x <- trimws(x)
  x <- gsub("[[:space:]]+", "", x)
  x <- gsub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

safe_div <- function(num, den, mult = 1) {
  num <- as.numeric(num)
  den <- as.numeric(den)
  ifelse(!is.na(den) & den > 0, (num / den) * mult, NA_real_)
}

corrigir_inf_nan_42 <- function(df) {
  df[] <- lapply(df, function(x) {
    if (is.numeric(x)) x[is.nan(x) | is.infinite(x)] <- NA_real_
    x
  })
  df
}

mais_recente <- function(arquivos) {
  arquivos <- arquivos[!is.na(arquivos) & file.exists(arquivos)]
  if (length(arquivos) == 0) return(NA_character_)
  arquivos[order(file.info(arquivos)$mtime, decreasing = TRUE)][1]
}

obter_pasta_saida_indicadores <- function() {
  candidatos <- c(
    if (exists("pasta_saida_indicadores", inherits = TRUE)) get("pasta_saida_indicadores", inherits = TRUE) else NA_character_,
    if (exists("pasta_output_indicadores", inherits = TRUE)) get("pasta_output_indicadores", inherits = TRUE) else NA_character_,
    if (exists("pastas_indicadores", inherits = TRUE) && "raiz" %in% names(pastas_indicadores)) pastas_indicadores$raiz else NA_character_,
    if (exists("pastas_indicadores", inherits = TRUE) && "output" %in% names(pastas_indicadores)) pastas_indicadores$output else NA_character_,
    file.path(pasta_raiz, "output_indicadores_preliminares_rgph4")
  )

  candidatos <- candidatos[!is.na(candidatos) & nzchar(candidatos)]
  candidatos <- normalizar_caminho_local(candidatos)
  candidatos[1]
}

pasta_saida_indicadores_42 <- criar_pasta(obter_pasta_saida_indicadores())
pasta_consolidacao_42 <- if (exists("pastas_indicadores", inherits = TRUE) && "consolidacao" %in% names(pastas_indicadores)) {
  criar_pasta(pastas_indicadores$consolidacao)
} else {
  criar_pasta(file.path(pasta_saida_indicadores_42, "consolidacao_geral"))
}
pasta_graficos_42 <- if (exists("pastas_indicadores", inherits = TRUE) && "graficos" %in% names(pastas_indicadores)) {
  criar_pasta(pastas_indicadores$graficos)
} else {
  criar_pasta(file.path(pasta_saida_indicadores_42, "graficos"))
}
pasta_relatorios_42 <- if (exists("pastas_indicadores", inherits = TRUE) && "relatorios" %in% names(pastas_indicadores)) {
  criar_pasta(pastas_indicadores$relatorios)
} else {
  criar_pasta(file.path(pasta_saida_indicadores_42, "relatorios"))
}

if (!exists("id_execucao_indicadores", inherits = TRUE) || is.na(id_execucao_indicadores) || !nzchar(id_execucao_indicadores)) {
  id_execucao_indicadores <- format(Sys.time(), "%Y%m%d_%H%M%S")
}

listar_arquivos_saida <- function(pasta_raiz_saida) {
  if (!dir.exists(pasta_raiz_saida)) {
    return(data.frame(arquivo = character(), nome = character(), extensao = character(), tamanho_bytes = numeric(), modificado_em = character(), stringsAsFactors = FALSE))
  }

  arquivos <- list.files(pasta_raiz_saida, full.names = TRUE, recursive = TRUE, include.dirs = FALSE)
  if (length(arquivos) == 0) {
    return(data.frame(arquivo = character(), nome = character(), extensao = character(), tamanho_bytes = numeric(), modificado_em = character(), stringsAsFactors = FALSE))
  }

  info <- file.info(arquivos)
  data.frame(
    arquivo = normalizar_caminho_local(arquivos),
    nome = basename(arquivos),
    extensao = tools::file_ext(arquivos),
    tamanho_bytes = as.numeric(info$size),
    modificado_em = format(info$mtime, "%Y-%m-%d %H:%M:%S"),
    stringsAsFactors = FALSE
  ) |>
    dplyr::arrange(.data$extensao, .data$nome)
}

localizar_produto <- function(candidatos_nome, padroes_nome = character()) {
  todos_rds <- list.files(pasta_saida_indicadores_42, pattern = "[.]rds$", full.names = TRUE, recursive = TRUE)
  if (length(todos_rds) == 0) return(NA_character_)

  candidatos_exatos <- todos_rds[basename(todos_rds) %in% candidatos_nome]
  if (length(candidatos_exatos) > 0) return(mais_recente(candidatos_exatos))

  candidatos_padrao <- character()
  for (p in padroes_nome) {
    candidatos_padrao <- c(candidatos_padrao, todos_rds[grepl(p, basename(todos_rds), ignore.case = TRUE)])
  }

  if (length(candidatos_padrao) == 0) return(NA_character_)

  candidatos_atual <- candidatos_padrao[grepl("_atual[.]rds$", basename(candidatos_padrao), ignore.case = TRUE)]
  if (length(candidatos_atual) > 0) return(mais_recente(candidatos_atual))

  mais_recente(candidatos_padrao)
}

ler_produto_seguro <- function(arquivo) {
  if (is.na(arquivo) || !file.exists(arquivo)) return(list(status = "ausente", objeto = NULL, erro = NA_character_))
  tryCatch(
    list(status = "carregado", objeto = readRDS(arquivo), erro = NA_character_),
    error = function(e) list(status = "erro", objeto = NULL, erro = conditionMessage(e))
  )
}

extrair_tabela <- function(obj, candidatos) {
  if (is.null(obj)) return(NULL)
  if (is.data.frame(obj)) return(obj)
  if (!is.list(obj)) return(NULL)

  candidatos <- candidatos[candidatos %in% names(obj)]
  if (length(candidatos) == 0) return(NULL)

  tab <- obj[[candidatos[1]]]
  if (!is.data.frame(tab)) return(NULL)
  as.data.frame(tab, stringsAsFactors = FALSE)
}

extrair_tabela_por_padrao <- function(obj, padrao) {
  if (is.null(obj) || !is.list(obj)) return(NULL)
  nomes <- names(obj)
  nomes <- nomes[grepl(padrao, nomes, ignore.case = TRUE)]
  nomes <- nomes[vapply(obj[nomes], is.data.frame, logical(1))]
  if (length(nomes) == 0) return(NULL)
  as.data.frame(obj[[nomes[1]]], stringsAsFactors = FALSE)
}

obter_valor_coluna <- function(df, candidatos) {
  if (is.null(df) || nrow(df) == 0) return(NA_real_)
  col <- candidatos[candidatos %in% names(df)][1]
  if (is.na(col) || length(col) == 0) return(NA_real_)
  como_numero_42(df[[col]][1])
}

# ============================================================
# 5. Catálogo dos produtos esperados
# ============================================================

catalogo_produtos_esperados <- data.frame(
  ordem = c(33, 34, 35, 35.1, 36, 36.1, 37, 38, 39, 40, 41),
  script = c(
    "33_calcular_indicadores_demograficos.R",
    "34_calcular_indicadores_educacao.R",
    "35_calcular_indicadores_trabalho.R",
    "35b_calcular_indicadores_trabalho_complementares.R",
    "36_calcular_indicadores_nupcialidade_fecundidade.R",
    "36b_calcular_indicadores_migracao_interna_imigracao.R",
    "37_calcular_indicadores_mortalidade.R",
    "38_calcular_indicadores_emigracao_internacional.R",
    "39_calcular_indicadores_agregado_familiar.R",
    "40_calcular_indicadores_alojamento.R",
    "41_calcular_indicadores_edificio.R"
  ),
  tema = c(
    "Demografia",
    "Educação",
    "Trabalho",
    "Trabalho complementar e rendimento",
    "Nupcialidade e fecundidade",
    "Migração interna e imigração internacional",
    "Mortalidade",
    "Emigração internacional",
    "Agregado familiar",
    "Alojamento",
    "Edifício"
  ),
  nome_curto = c(
    "demograficos", "educacao", "trabalho", "trabalho_complementares", "nupcialidade_fecundidade", "migracao",
    "mortalidade", "emigracao", "agregado", "alojamento", "edificio"
  ),
  arquivo_atual_preferencial = c(
    "produtos_indicadores_demograficos_atual.rds",
    "produtos_indicadores_educacao_atual.rds",
    "produtos_indicadores_trabalho_atual.rds",
    "produtos_indicadores_trabalho_complementares_atual.rds",
    "produtos_indicadores_nupcialidade_fecundidade_atual.rds",
    "produtos_indicadores_migracao_atual.rds",
    "produtos_indicadores_mortalidade_atual.rds",
    "produtos_indicadores_emigracao_atual.rds",
    "produtos_indicadores_agregado_atual.rds",
    "produtos_indicadores_alojamento_atual.rds",
    "produtos_indicadores_edificio_atual.rds"
  ),
  padrao_arquivo = c(
    "produtos_indicadores_demograficos.*[.]rds$",
    "produtos_indicadores_educacao.*[.]rds$",
    "produtos_indicadores_trabalho.*[.]rds$",
    "produtos_indicadores_trabalho_complement.*[.]rds$|produtos_trabalho_complement.*[.]rds$|produtos_indicadores_rendimento.*[.]rds$",
    "produtos_indicadores_nupcialidade.*[.]rds$|produtos_indicadores_fecundidade.*[.]rds$",
    "produtos_indicadores_migracao.*[.]rds$",
    "produtos_indicadores_mortalidade.*[.]rds$",
    "produtos_indicadores_emigracao.*[.]rds$",
    "produtos_indicadores_agregado.*[.]rds$",
    "produtos_indicadores_alojamento.*[.]rds$",
    "produtos_indicadores_edificio.*[.]rds$"
  ),
  tabela_pais_preferencial = c(
    "indicadores_demograficos_pais",
    "indicadores_educacao_pais",
    "indicadores_trabalho_pais",
    "indicadores_trabalho_complementares_pais",
    "indicadores_nupcialidade_fecundidade_pais",
    "indicadores_migracao_pais",
    "indicadores_mortalidade_pais",
    "indicadores_emigracao_pais",
    "indicadores_agregado_pais",
    "indicadores_alojamento_pais",
    "indicadores_edificio_pais"
  ),
  stringsAsFactors = FALSE
)

# ============================================================
# 6. Localizar, carregar e indexar produtos
# ============================================================

produtos_carregados <- list()
diagnostico_produtos <- list()
tabelas_pais <- list()
tabelas_regionais <- list()
tabelas_dr <- list()

for (i in seq_len(nrow(catalogo_produtos_esperados))) {
  item <- catalogo_produtos_esperados[i, ]

  arquivo <- localizar_produto(
    candidatos_nome = item$arquivo_atual_preferencial,
    padroes_nome = item$padrao_arquivo
  )

  leitura <- ler_produto_seguro(arquivo)
  produtos_carregados[[item$nome_curto]] <- leitura$objeto

  tabela_pais <- extrair_tabela(leitura$objeto, c(
    item$tabela_pais_preferencial,
    paste0("indicadores_", item$nome_curto, "_pais"),
    paste0("indicadores_", item$nome_curto, "_nacional"),
    paste0("indicadores_", item$nome_curto, "_pais_consolidado")
  ))

  if (is.null(tabela_pais)) tabela_pais <- extrair_tabela_por_padrao(leitura$objeto, "pais$|_pais$|nacional")

  tabela_regiao <- extrair_tabela(leitura$objeto, c(
    paste0("indicadores_", item$nome_curto, "_regiao"),
    paste0("indicadores_", item$nome_curto, "_região"),
    paste0("indicadores_", item$nome_curto, "_regional")
  ))
  if (is.null(tabela_regiao)) tabela_regiao <- extrair_tabela_por_padrao(leitura$objeto, "regiao|região|regional")

  tabela_dr <- extrair_tabela(leitura$objeto, c(
    paste0("indicadores_", item$nome_curto, "_dr"),
    paste0("indicadores_", item$nome_curto, "_DR")
  ))
  if (is.null(tabela_dr)) tabela_dr <- extrair_tabela_por_padrao(leitura$objeto, "_dr$|DR$")

  tabelas_pais[[item$nome_curto]] <- tabela_pais
  tabelas_regionais[[item$nome_curto]] <- tabela_regiao
  tabelas_dr[[item$nome_curto]] <- tabela_dr

  info <- if (!is.na(arquivo) && file.exists(arquivo)) file.info(arquivo) else NULL
  diagnostico_produtos[[item$nome_curto]] <- data.frame(
    ordem = item$ordem,
    script = item$script,
    tema = item$tema,
    nome_curto = item$nome_curto,
    status_produto = leitura$status,
    erro_leitura = leitura$erro,
    arquivo_produto = ifelse(is.na(arquivo), NA_character_, normalizar_caminho_local(arquivo)),
    tamanho_bytes = if (is.null(info)) NA_real_ else as.numeric(info$size),
    modificado_em = if (is.null(info)) NA_character_ else format(info$mtime, "%Y-%m-%d %H:%M:%S"),
    objetos_no_produto = if (is.list(leitura$objeto)) length(leitura$objeto) else NA_integer_,
    tabela_pais_encontrada = !is.null(tabela_pais),
    tabela_pais_linhas = if (is.null(tabela_pais)) NA_integer_ else nrow(tabela_pais),
    tabela_pais_colunas = if (is.null(tabela_pais)) NA_integer_ else ncol(tabela_pais),
    tabela_regiao_encontrada = !is.null(tabela_regiao),
    tabela_regiao_linhas = if (is.null(tabela_regiao)) NA_integer_ else nrow(tabela_regiao),
    tabela_dr_encontrada = !is.null(tabela_dr),
    tabela_dr_linhas = if (is.null(tabela_dr)) NA_integer_ else nrow(tabela_dr),
    stringsAsFactors = FALSE
  )
}

diagnostico_produtos <- dplyr::bind_rows(diagnostico_produtos) |>
  dplyr::mutate(
    produto_disponivel = .data$status_produto == "carregado",
    tabela_pais_ok = .data$produto_disponivel & .data$tabela_pais_encontrada,
    situacao = dplyr::case_when(
      .data$status_produto == "carregado" & .data$tabela_pais_encontrada ~ "OK - produto e tabela país encontrados",
      .data$status_produto == "carregado" & !.data$tabela_pais_encontrada ~ "Atenção - produto carregado sem tabela país",
      .data$status_produto == "erro" ~ "Erro ao ler produto",
      TRUE ~ "Ausente"
    )
  )

# ============================================================
# 7. Consolidar indicadores-chave em formato longo
# ============================================================

rotular_indicador <- function(nome_coluna) {
  nome_coluna |>
    gsub("_", " ", x = _) |>
    stringr::str_to_sentence()
}

extrair_indicadores_chave_longo <- function(df, item) {
  if (is.null(df) || nrow(df) == 0) {
    return(data.frame(
      script = character(), tema = character(), nome_curto = character(), indicador = character(),
      variavel = character(), valor = numeric(), unidade = character(), fonte_tabela = character(),
      stringsAsFactors = FALSE
    ))
  }

  df <- as.data.frame(df, stringsAsFactors = FALSE)

  colunas_excluir <- c(
    "nivel_agregacao", "tipo_resultado", "COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR", "COD_DR_INDICADOR",
    "MEIO_INDICADOR", "SEXO_INDICADOR", "SEXO_FALECIDO_INDICADOR", "GRUPO_IDADE_OBITO",
    "GRUPO_IDADE_MIGRACAO", "GRUPO_IDADE_PARTIDA", "ANO_PARTIDA_INDICADOR"
  )

  colunas_numericas <- names(df)[vapply(df, function(x) is.numeric(x) || all(is.na(como_numero_42(x))), logical(1))]
  colunas_numericas <- setdiff(colunas_numericas, colunas_excluir)

  if (length(colunas_numericas) == 0) return(data.frame())

  colunas_numericas <- utils::head(colunas_numericas, 80)

  out <- lapply(colunas_numericas, function(col) {
    valor <- como_numero_42(df[[col]][1])
    unidade <- dplyr::case_when(
      grepl("prop_|percentual|taxa|razao|razão", col, ignore.case = TRUE) ~ "percentual/taxa",
      grepl("media|média|mediana", col, ignore.case = TRUE) ~ "média/mediana",
      TRUE ~ "contagem/valor"
    )
    data.frame(
      script = item$script,
      tema = item$tema,
      nome_curto = item$nome_curto,
      indicador = rotular_indicador(col),
      variavel = col,
      valor = valor,
      unidade = unidade,
      fonte_tabela = item$tabela_pais_preferencial,
      stringsAsFactors = FALSE
    )
  }) |>
    dplyr::bind_rows()

  out |>
    dplyr::filter(!is.na(.data$valor)) |>
    corrigir_inf_nan_42()
}

indicadores_chave_longo <- list()
for (i in seq_len(nrow(catalogo_produtos_esperados))) {
  item <- catalogo_produtos_esperados[i, ]
  indicadores_chave_longo[[item$nome_curto]] <- extrair_indicadores_chave_longo(tabelas_pais[[item$nome_curto]], item)
}

indicadores_chave_longo <- dplyr::bind_rows(indicadores_chave_longo)

indicadores_pais_consolidados <- lapply(seq_len(nrow(catalogo_produtos_esperados)), function(i) {
  item <- catalogo_produtos_esperados[i, ]
  df <- tabelas_pais[[item$nome_curto]]
  if (is.null(df) || nrow(df) == 0) return(NULL)
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  df$script_origem <- item$script
  df$tema <- item$tema
  df$nome_curto <- item$nome_curto
  df
}) |>
  dplyr::bind_rows()

indicadores_regionais_consolidados <- lapply(seq_len(nrow(catalogo_produtos_esperados)), function(i) {
  item <- catalogo_produtos_esperados[i, ]
  df <- tabelas_regionais[[item$nome_curto]]
  if (is.null(df) || nrow(df) == 0) return(NULL)
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  df$script_origem <- item$script
  df$tema <- item$tema
  df$nome_curto <- item$nome_curto
  df
}) |>
  dplyr::bind_rows()

# Tabelas por DR podem ser muito grandes; o consolidado completo é mantido em RDS,
# mas o CSV de amostra será limitado no bloco de gravação.
indicadores_dr_consolidados <- lapply(seq_len(nrow(catalogo_produtos_esperados)), function(i) {
  item <- catalogo_produtos_esperados[i, ]
  df <- tabelas_dr[[item$nome_curto]]
  if (is.null(df) || nrow(df) == 0) return(NULL)
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  df$script_origem <- item$script
  df$tema <- item$tema
  df$nome_curto <- item$nome_curto
  df
}) |>
  dplyr::bind_rows()

# ============================================================
# 8. Coerência geral preliminar entre produtos
# ============================================================

pais <- tabelas_pais

pop_residente_33 <- obter_valor_coluna(pais$demograficos, c("populacao_residente", "pop_residente", "residentes", "total_residentes"))
pop_residente_34 <- obter_valor_coluna(pais$educacao, c("populacao_residente", "pop_residente", "residentes"))
pop_residente_35 <- obter_valor_coluna(pais$trabalho, c("populacao_residente", "pop_residente", "residentes"))
pop_residente_36b <- obter_valor_coluna(pais$migracao, c("populacao_residente", "pop_residente", "residentes"))
pop_residente_37 <- obter_valor_coluna(pais$mortalidade, c("populacao_residente", "pop_residente", "residentes"))
pop_residente_38 <- obter_valor_coluna(pais$emigracao, c("populacao_residente", "pop_residente", "residentes"))

agregado_total_pessoas <- obter_valor_coluna(pais$agregado, c("total_pessoas_declaradas", "pessoas_declaradas", "populacao_declarada"))
agregados_39 <- obter_valor_coluna(pais$agregado, c("agregados", "agregados_familiares"))
habitacoes_40 <- obter_valor_coluna(pais$alojamento, c("habitacoes", "habitações"))
habitacoes_ocupadas_40 <- obter_valor_coluna(pais$alojamento, c("habitacoes_ocupadas", "habitações_ocupadas"))
alojamentos_40 <- obter_valor_coluna(pais$alojamento, c("unidades_alojamento", "alojamentos"))
edificios_41 <- obter_valor_coluna(pais$edificio, c("edificios", "edifícios"))
alojamentos_vinculados_41 <- obter_valor_coluna(pais$edificio, c("alojamentos_vinculados_total", "alojamentos_vinculados"))
obitos_37 <- obter_valor_coluna(pais$mortalidade, c("obitos_declarados", "óbitos_declarados"))
emigrantes_38 <- obter_valor_coluna(pais$emigracao, c("emigrantes_declarados"))
imigrantes_36b <- obter_valor_coluna(pais$migracao, c("imigrantes_estoque", "imigrantes_internacionais_estoque"))

coerencia_geral <- data.frame(
  verificacao = c(
    "População residente 33 x educação 34",
    "População residente 33 x trabalho 35",
    "População residente 33 x migração 36b",
    "População residente 33 x denominador mortalidade 37",
    "População residente 33 x denominador emigração 38",
    "População residente 33 x total de pessoas declaradas no agregado 39",
    "Agregados familiares 39 x habitações ocupadas 40",
    "Alojamentos 40 x alojamentos vinculados em edifícios 41",
    "Edifícios 41 x alojamentos 40",
    "Óbitos declarados 37 por mil residentes 33",
    "Emigrantes declarados 38 por mil residentes 33",
    "Imigrantes de estoque 36b por mil residentes 33"
  ),
  valor_referencia = c(
    pop_residente_33, pop_residente_33, pop_residente_33, pop_residente_33, pop_residente_33, pop_residente_33,
    agregados_39, alojamentos_40, edificios_41, pop_residente_33, pop_residente_33, pop_residente_33
  ),
  valor_comparado = c(
    pop_residente_34, pop_residente_35, pop_residente_36b, pop_residente_37, pop_residente_38, agregado_total_pessoas,
    habitacoes_ocupadas_40, alojamentos_vinculados_41, alojamentos_40, obitos_37, emigrantes_38, imigrantes_36b
  ),
  stringsAsFactors = FALSE
) |>
  dplyr::mutate(
    diferenca_absoluta = .data$valor_comparado - .data$valor_referencia,
    diferenca_percentual = safe_div(.data$diferenca_absoluta, .data$valor_referencia, 100),
    indicador_derivado = dplyr::case_when(
      grepl("por mil", .data$verificacao) ~ safe_div(.data$valor_comparado, .data$valor_referencia, 1000),
      TRUE ~ NA_real_
    ),
    situacao = dplyr::case_when(
      is.na(.data$valor_referencia) | is.na(.data$valor_comparado) ~ "Não avaliado - informação ausente",
      grepl("por mil", .data$verificacao) ~ "Informativo",
      abs(.data$diferenca_percentual) <= 0.1 ~ "OK - diferença até 0,1%",
      abs(.data$diferenca_percentual) <= 1 ~ "Atenção - diferença até 1%",
      TRUE ~ "Verificar - diferença superior a 1%"
    )
  ) |>
  corrigir_inf_nan_42()

# ============================================================
# 9. Inventário geral de arquivos produzidos
# ============================================================

inventario_arquivos_gerados <- listar_arquivos_saida(pasta_saida_indicadores_42) |>
  dplyr::mutate(
    grupo_arquivo = dplyr::case_when(
      .data$extensao == "rds" ~ "RDS",
      .data$extensao == "csv" ~ "CSV",
      .data$extensao == "html" ~ "HTML",
      .data$extensao %in% c("png", "jpg", "jpeg") ~ "Imagem/gráfico",
      TRUE ~ "Outro"
    )
  )

resumo_inventario_arquivos <- inventario_arquivos_gerados |>
  dplyr::count(.data$grupo_arquivo, .data$extensao, name = "quantidade") |>
  dplyr::arrange(.data$grupo_arquivo, .data$extensao)

resumo_completude_etapa3 <- data.frame(
  indicador = c(
    "Produtos esperados",
    "Produtos carregados",
    "Produtos ausentes",
    "Produtos com erro de leitura",
    "Produtos carregados com tabela país",
    "Tabelas regionais encontradas",
    "Tabelas por DR encontradas",
    "Indicadores-chave consolidados",
    "Linhas no consolidado país",
    "Linhas no consolidado regional",
    "Linhas no consolidado DR",
    "Arquivos inventariados"
  ),
  valor = c(
    nrow(catalogo_produtos_esperados),
    sum(diagnostico_produtos$status_produto == "carregado", na.rm = TRUE),
    sum(diagnostico_produtos$status_produto == "ausente", na.rm = TRUE),
    sum(diagnostico_produtos$status_produto == "erro", na.rm = TRUE),
    sum(diagnostico_produtos$tabela_pais_encontrada, na.rm = TRUE),
    sum(diagnostico_produtos$tabela_regiao_encontrada, na.rm = TRUE),
    sum(diagnostico_produtos$tabela_dr_encontrada, na.rm = TRUE),
    nrow(indicadores_chave_longo),
    nrow(indicadores_pais_consolidados),
    nrow(indicadores_regionais_consolidados),
    nrow(indicadores_dr_consolidados),
    nrow(inventario_arquivos_gerados)
  ),
  stringsAsFactors = FALSE
)

# ============================================================
# 10. Salvar produtos consolidados
# ============================================================

produtos_consolidacao_etapa3 <- list(
  catalogo_produtos_esperados = catalogo_produtos_esperados,
  diagnostico_produtos = diagnostico_produtos,
  resumo_completude_etapa3 = resumo_completude_etapa3,
  indicadores_chave_longo = indicadores_chave_longo,
  indicadores_pais_consolidados = indicadores_pais_consolidados,
  indicadores_regionais_consolidados = indicadores_regionais_consolidados,
  indicadores_dr_consolidados = indicadores_dr_consolidados,
  coerencia_geral = coerencia_geral,
  inventario_arquivos_gerados = inventario_arquivos_gerados,
  resumo_inventario_arquivos = resumo_inventario_arquivos,
  produtos_carregados = produtos_carregados
)

arquivo_produtos_42_rds <- file.path(pasta_consolidacao_42, paste0("produtos_consolidacao_indicadores_etapa3_", id_execucao_indicadores, ".rds"))
arquivo_produtos_42_atual_rds <- file.path(pasta_consolidacao_42, "produtos_consolidacao_indicadores_etapa3_atual.rds")

salvar_rds_seguro(produtos_consolidacao_etapa3, arquivo_produtos_42_rds)
salvar_rds_seguro(produtos_consolidacao_etapa3, arquivo_produtos_42_atual_rds)

tabelas_csv <- list(
  catalogo_produtos_esperados = catalogo_produtos_esperados,
  diagnostico_produtos = diagnostico_produtos,
  resumo_completude_etapa3 = resumo_completude_etapa3,
  indicadores_chave_longo = indicadores_chave_longo,
  indicadores_pais_consolidados = indicadores_pais_consolidados,
  indicadores_regionais_consolidados = indicadores_regionais_consolidados,
  coerencia_geral = coerencia_geral,
  inventario_arquivos_gerados = inventario_arquivos_gerados,
  resumo_inventario_arquivos = resumo_inventario_arquivos
)

# O consolidado por DR pode ser muito grande. Salva-se amostra em CSV e completo em RDS.
indicadores_dr_amostra <- utils::head(indicadores_dr_consolidados, 5000)
tabelas_csv$indicadores_dr_consolidados_amostra_5000 <- indicadores_dr_amostra
salvar_rds_seguro(indicadores_dr_consolidados, file.path(pasta_consolidacao_42, paste0("indicadores_dr_consolidados_completo_", id_execucao_indicadores, ".rds")))
salvar_rds_seguro(indicadores_dr_consolidados, file.path(pasta_consolidacao_42, "indicadores_dr_consolidados_completo_atual.rds"))

arquivos_csv_gerados <- list()
for (nm in names(tabelas_csv)) {
  arq <- file.path(pasta_consolidacao_42, paste0(nm, "_", id_execucao_indicadores, ".csv"))
  salvar_csv_seguro(tabelas_csv[[nm]], arq)
  arquivos_csv_gerados[[nm]] <- data.frame(
    produto = nm,
    tipo = "csv",
    arquivo = arq,
    linhas = nrow(tabelas_csv[[nm]]),
    colunas = ncol(tabelas_csv[[nm]]),
    stringsAsFactors = FALSE
  )
}

arquivos_csv_gerados <- dplyr::bind_rows(arquivos_csv_gerados)

# ============================================================
# 11. Gráficos básicos da consolidação
# ============================================================

arquivos_graficos <- data.frame(grafico = character(), arquivo = character(), status = character(), stringsAsFactors = FALSE)

registrar_grafico <- function(nome_grafico, arquivo, status) {
  data.frame(grafico = nome_grafico, arquivo = arquivo, status = status, stringsAsFactors = FALSE)
}

if (usar_ggplot2) {
  grafico_completude_produtos <- file.path(pasta_graficos_42, paste0("grafico_completude_produtos_etapa3_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- diagnostico_produtos |>
      dplyr::mutate(
        tema_plot = factor(.data$tema, levels = .data$tema),
        produto_ok = ifelse(.data$status_produto == "carregado" & .data$tabela_pais_encontrada, "OK", "Verificar")
      )

    p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$tema_plot, y = 1, fill = .data$produto_ok)) +
      ggplot2::geom_col() +
      ggplot2::coord_flip() +
      ggplot2::labs(title = "Completude dos produtos da Etapa 3", x = NULL, y = NULL, fill = "Situação") +
      ggplot2::theme_minimal()
    ggplot2::ggsave(grafico_completude_produtos, p, width = 10, height = 6, dpi = 120)
    arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Completude dos produtos", grafico_completude_produtos, "gerado"))
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Completude dos produtos", grafico_completude_produtos, paste("erro:", conditionMessage(e))))
  })

  grafico_indicadores_por_tema <- file.path(pasta_graficos_42, paste0("grafico_indicadores_chave_por_tema_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- indicadores_chave_longo |>
      dplyr::count(.data$tema, name = "quantidade") |>
      dplyr::mutate(tema_plot = stats::reorder(as.character(.data$tema), .data$quantidade))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$tema_plot, y = .data$quantidade)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Indicadores-chave extraídos por tema", x = NULL, y = "Indicadores") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_indicadores_por_tema, p, width = 10, height = 6, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Indicadores-chave por tema", grafico_indicadores_por_tema, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Indicadores-chave por tema", grafico_indicadores_por_tema, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Indicadores-chave por tema", grafico_indicadores_por_tema, paste("erro:", conditionMessage(e))))
  })
} else {
  arquivos_graficos <- data.frame(
    grafico = c("Completude dos produtos", "Indicadores-chave por tema"),
    arquivo = NA_character_,
    status = "não gerado: pacote ggplot2 ausente",
    stringsAsFactors = FALSE
  )
}

salvar_csv_seguro(
  arquivos_graficos,
  file.path(pasta_consolidacao_42, paste0("graficos_consolidacao_etapa3_", id_execucao_indicadores, ".csv"))
)

# ============================================================
# 12. Relatório HTML geral
# ============================================================

img_html <- function(arquivo, titulo) {
  if (is.na(arquivo) || !file.exists(arquivo)) return("")
  paste0("<h3>", esc_html(titulo), "</h3><p><img src='", esc_html(normalizar_caminho(arquivo)), "' style='max-width:100%;height:auto;border:1px solid #ddd;'></p>")
}

html_graficos <- paste0(vapply(seq_len(nrow(arquivos_graficos)), function(i) {
  if (arquivos_graficos$status[i] == "gerado") {
    img_html(arquivos_graficos$arquivo[i], arquivos_graficos$grafico[i])
  } else {
    paste0("<p><em>", esc_html(arquivos_graficos$grafico[i]), ": ", esc_html(arquivos_graficos$status[i]), "</em></p>")
  }
}, character(1)), collapse = "\n")

indicadores_prioritarios_html <- indicadores_chave_longo |>
  dplyr::filter(
    grepl("populacao|população|residente|agregados|habitacoes|habitações|edificios|edifícios|obitos|óbitos|emigrantes|imigrantes|taxa|prop_|percentual", .data$variavel, ignore.case = TRUE)
  ) |>
  dplyr::group_by(.data$tema) |>
  dplyr::slice_head(n = 20) |>
  dplyr::ungroup()

arquivos_gerados_html <- dplyr::bind_rows(
  data.frame(produto = "produtos_consolidacao_indicadores_etapa3_rds", tipo = "rds", arquivo = arquivo_produtos_42_rds, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE),
  arquivos_csv_gerados,
  data.frame(produto = arquivos_graficos$grafico, tipo = "png", arquivo = arquivos_graficos$arquivo, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE)
)

corpo_relatorio_42 <- paste0(
  "<h1>RGPH4 - Consolidação geral dos indicadores preliminares da Etapa 3</h1>",
  "<p><strong>ID da execução:</strong> <span class='mono'>", esc_html(id_execucao_indicadores), "</span></p>",
  "<p><strong>Data/hora:</strong> ", esc_html(format(Sys.time(), "%Y-%m-%d %H:%M:%S")), "</p>",
  "<p><strong>Pasta de saída analisada:</strong> <span class='mono'>", esc_html(pasta_saida_indicadores_42), "</span></p>",
  "<div class='nota'><strong>Aviso metodológico:</strong> Este relatório consolida produtos preliminares e internos dos scripts 33 a 41. Ele não recalcula indicadores temáticos e não substitui os resultados finais editados, imputados e validados oficialmente.</div>",
  "<h2>1. Resumo de completude da Etapa 3</h2>", criar_tabela_html(resumo_completude_etapa3),
  "<h2>2. Diagnóstico dos produtos esperados</h2>", criar_tabela_html(diagnostico_produtos),
  "<h2>3. Indicadores prioritários consolidados</h2>", criar_tabela_html(indicadores_prioritarios_html, max_linhas = 300),
  "<h2>4. Coerência geral preliminar entre produtos</h2>", criar_tabela_html(coerencia_geral),
  "<h2>5. Inventário resumido de arquivos da Etapa 3</h2>", criar_tabela_html(resumo_inventario_arquivos),
  "<h2>6. Indicadores nacionais consolidados</h2>", criar_tabela_html(indicadores_pais_consolidados, max_linhas = 200),
  "<h2>7. Indicadores regionais consolidados</h2>", criar_tabela_html(indicadores_regionais_consolidados, max_linhas = 300),
  "<h2>8. Indicadores por DR - amostra</h2>", criar_tabela_html(indicadores_dr_amostra, max_linhas = 200),
  "<h2>9. Gráficos da consolidação</h2>", html_graficos,
  "<h2>10. Arquivos gerados pelo script 42</h2>", criar_tabela_html(arquivos_gerados_html),
  "<h2>11. Inventário geral de arquivos - amostra</h2>", criar_tabela_html(utils::head(inventario_arquivos_gerados, 300)),
  "<div class='rodape'>Relatório gerado automaticamente pelo script 42_consolidar_indicadores_preliminares.R.</div>"
)

arquivo_relatorio_42 <- file.path(pasta_consolidacao_42, paste0("relatorio_consolidacao_indicadores_etapa3_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Consolidação geral dos indicadores preliminares", corpo_relatorio_42, arquivo_relatorio_42)

arquivo_relatorio_42_relatorios <- file.path(pasta_relatorios_42, paste0("relatorio_consolidacao_indicadores_etapa3_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Consolidação geral dos indicadores preliminares", corpo_relatorio_42, arquivo_relatorio_42_relatorios)

# ============================================================
# 13. Resumo final
# ============================================================

fim_script_42 <- Sys.time()
duracao_script_42 <- difftime(fim_script_42, inicio_script_42, units = "secs")

resumo_execucao_script_42 <- data.frame(
  id_execucao_indicadores = id_execucao_indicadores,
  script = "42_consolidar_indicadores_preliminares.R",
  inicio = format(inicio_script_42, "%Y-%m-%d %H:%M:%S"),
  fim = format(fim_script_42, "%Y-%m-%d %H:%M:%S"),
  duracao_segundos = as.numeric(duracao_script_42),
  produtos_esperados = nrow(catalogo_produtos_esperados),
  produtos_carregados = sum(diagnostico_produtos$status_produto == "carregado", na.rm = TRUE),
  produtos_ausentes = sum(diagnostico_produtos$status_produto == "ausente", na.rm = TRUE),
  produtos_com_erro = sum(diagnostico_produtos$status_produto == "erro", na.rm = TRUE),
  tabelas_pais_encontradas = sum(diagnostico_produtos$tabela_pais_encontrada, na.rm = TRUE),
  indicadores_chave_consolidados = nrow(indicadores_chave_longo),
  linhas_consolidado_pais = nrow(indicadores_pais_consolidados),
  linhas_consolidado_regional = nrow(indicadores_regionais_consolidados),
  linhas_consolidado_dr = nrow(indicadores_dr_consolidados),
  arquivos_inventariados = nrow(inventario_arquivos_gerados),
  arquivo_produtos_rds = arquivo_produtos_42_rds,
  relatorio_html = arquivo_relatorio_42,
  stringsAsFactors = FALSE
)

salvar_csv_seguro(resumo_execucao_script_42, file.path(pasta_consolidacao_42, paste0("resumo_execucao_script_42_", id_execucao_indicadores, ".csv")))
salvar_rds_seguro(resumo_execucao_script_42, file.path(pasta_consolidacao_42, paste0("resumo_execucao_script_42_", id_execucao_indicadores, ".rds")))

cat("\nConsolidação geral dos indicadores preliminares concluída.\n")
cat("Produtos esperados:", nrow(catalogo_produtos_esperados), "\n")
cat("Produtos carregados:", sum(diagnostico_produtos$status_produto == "carregado", na.rm = TRUE), "\n")
cat("Produtos ausentes:", sum(diagnostico_produtos$status_produto == "ausente", na.rm = TRUE), "\n")
cat("Produtos com erro:", sum(diagnostico_produtos$status_produto == "erro", na.rm = TRUE), "\n")
cat("Tabelas país encontradas:", sum(diagnostico_produtos$tabela_pais_encontrada, na.rm = TRUE), "\n")
cat("Indicadores-chave consolidados:", nrow(indicadores_chave_longo), "\n")
cat("Linhas no consolidado país:", nrow(indicadores_pais_consolidados), "\n")
cat("Linhas no consolidado regional:", nrow(indicadores_regionais_consolidados), "\n")
cat("Linhas no consolidado DR:", nrow(indicadores_dr_consolidados), "\n")
cat("Produtos RDS:", arquivo_produtos_42_rds, "\n")
cat("Relatório HTML:", arquivo_relatorio_42, "\n")
cat("Duração:", round(as.numeric(duracao_script_42), 2), "segundos\n")
cat("============================================================\n")
