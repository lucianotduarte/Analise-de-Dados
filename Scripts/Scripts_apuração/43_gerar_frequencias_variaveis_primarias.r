# -*- coding: UTF-8 -*-
# ============================================================
# RGPH4 - Etapa 3: Indicadores derivados preliminares
# Script 43: Gerar frequências das variáveis primárias
# Arquivo: 43_gerar_frequencias_variaveis_primarias.R
# ============================================================
# Objetivo:
# - Carregar a configuração da Etapa 3.
# - Reaproveitar as bases analíticas preparadas pelo script 32.
# - Localizar e ler o dicionário SAR RGPH.xlsx, quando disponível.
# - Identificar variáveis primárias dos módulos a partir do dicionário.
# - Gerar frequências absolutas e relativas de todas as variáveis primárias
#   encontradas nas bases analíticas.
# - Incorporar descrição da variável e rótulo das categorias, quando existirem
#   no dicionário.
# - Gerar diagnóstico de cobertura do dicionário, variáveis ausentes, variáveis
#   fora do dicionário, valores não previstos e variáveis com alta ausência.
# - Gerar saídas em RDS, CSV, HTML e gráficos básicos.
#
# Observação metodológica:
# As frequências produzidas neste script são preliminares, internas e não oficiais.
# Elas servem para controle exploratório, avaliação da coleta, auditoria de
# preenchimento, sala de veille e coordenação técnica. Não substituem tabulações
# finais editadas, imputadas e validadas oficialmente.
# ============================================================

options(stringsAsFactors = FALSE, scipen = 999, encoding = "UTF-8", warn = 1)

inicio_script_43 <- Sys.time()

cat("============================================================\n")
cat("RGPH4 - Etapa 3: Script 43 - Frequências das variáveis primárias\n")
cat("Início:", format(inicio_script_43, "%Y-%m-%d %H:%M:%S"), "\n")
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

pacotes_obrigatorios_43 <- c("dplyr", "readr", "stringr", "tidyr")
pacotes_ausentes_43 <- pacotes_obrigatorios_43[
  !vapply(pacotes_obrigatorios_43, requireNamespace, logical(1), quietly = TRUE)
]

if (length(pacotes_ausentes_43) > 0) {
  stop(
    "Pacotes obrigatórios ausentes para o script 43: ",
    paste(pacotes_ausentes_43, collapse = ", "),
    ". Instale com install.packages(c(",
    paste(sprintf('"%s"', pacotes_ausentes_43), collapse = ", "),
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

usar_readxl <- requireNamespace("readxl", quietly = TRUE)
if (usar_readxl) suppressPackageStartupMessages(library(readxl))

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
# 4. Parâmetros do script 43
# ============================================================

# Se TRUE, o script também analisa colunas não encontradas no dicionário, desde
# que não pareçam variáveis derivadas ou auxiliares. O padrão é FALSE para manter
# o foco nas variáveis primárias do SAR.
incluir_variaveis_fora_dicionario <- FALSE

# Variáveis com muitos valores distintos podem gerar CSV enorme. Quando o número
# de categorias excede este limite, o script salva apenas as principais categorias
# e agrupa o restante em "Demais valores".
limite_categorias_completo <- 5000
top_n_alta_cardinalidade <- 200

# Número máximo de linhas da tabela de frequências longa em CSV. O objeto RDS
# guarda a frequência completa/topada conforme regra acima.
limite_linhas_csv_frequencias <- 1000000

# ============================================================
# 5. Funções auxiliares do script 43
# ============================================================

remover_acentos_43 <- function(x) {
  x <- as.character(x)
  y <- suppressWarnings(iconv(x, from = "", to = "ASCII//TRANSLIT"))
  y[is.na(y)] <- x[is.na(y)]
  y
}

normalizar_nome_43 <- function(x) {
  x <- as.character(x)
  x <- remover_acentos_43(x)
  x <- tolower(trimws(x))
  x <- gsub("[[:space:]]+", "_", x)
  x <- gsub("[^a-z0-9_]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x
}

valor_vazio_43 <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

como_texto_valor_43 <- function(x) {
  x <- as.character(x)
  x <- trimws(x)
  x[x == "" | is.na(x)] <- NA_character_
  x
}

como_numero_43 <- function(x) {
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

corrigir_inf_nan_43 <- function(df) {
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

localizar_arquivo_mais_recente <- function(pasta, padrao) {
  if (!dir.exists(pasta)) return(NA_character_)
  mais_recente(list.files(pasta, pattern = padrao, full.names = TRUE, recursive = FALSE))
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

extrair_base_lista <- function(obj, candidatos) {
  if (!is.list(obj)) return(NULL)
  nomes <- names(obj)
  nome <- candidatos[candidatos %in% nomes][1]
  if (!is.na(nome) && length(nome) > 0) return(as.data.frame(obj[[nome]], stringsAsFactors = FALSE))
  NULL
}

# ============================================================
# 6. Carregar bases analíticas do script 32
# ============================================================

carregar_bases_analiticas_32 <- function() {
  if (exists("bases_indicadores", inherits = TRUE)) return(get("bases_indicadores", inherits = TRUE))
  if (exists("bases_analiticas_indicadores", inherits = TRUE)) return(get("bases_analiticas_indicadores", inherits = TRUE))

  arquivo_bases_32 <- mais_recente(c(
    file.path(pastas_indicadores$bases_analiticas, "bases_indicadores_atual.rds"),
    file.path(pastas_indicadores$bases_analiticas, "bases_analiticas_indicadores_atual.rds"),
    localizar_arquivo_mais_recente(
      pastas_indicadores$bases_analiticas,
      "^(bases_indicadores|bases_analiticas_indicadores).*[.]rds$"
    )
  ))

  if (!is.na(arquivo_bases_32) && file.exists(arquivo_bases_32)) {
    cat("Carregando bases analíticas do script 32:\n", arquivo_bases_32, "\n\n")
    return(readRDS(arquivo_bases_32))
  }

  stop(
    "Não foi possível localizar as bases analíticas do script 32. ",
    "Execute antes o script 32_preparar_bases_indicadores_preliminares.R.",
    call. = FALSE
  )
}

bases_32 <- carregar_bases_analiticas_32()

if (!is.list(bases_32)) {
  stop("O objeto de bases analíticas carregado não é uma lista de data frames.", call. = FALSE)
}

bases_modulos <- bases_32[vapply(bases_32, is.data.frame, logical(1))]

if (length(bases_modulos) == 0) {
  stop("Nenhum data frame foi encontrado nas bases analíticas do script 32.", call. = FALSE)
}

# Remove objetos auxiliares que eventualmente estejam na lista.
nomes_excluir_bases <- c("dicionario", "dic", "metadata", "metadados", "resumo", "log", "logs")
bases_modulos <- bases_modulos[!tolower(names(bases_modulos)) %in% nomes_excluir_bases]

# ============================================================
# 7. Localizar e ler dicionário SAR RGPH.xlsx
# ============================================================

localizar_dicionario_sar <- function() {
  candidatos <- c(
    if (exists("ARQ_DICIONARIO_SAR", inherits = TRUE)) get("ARQ_DICIONARIO_SAR", inherits = TRUE) else NA_character_,
    if (exists("arquivo_dicionario_sar", inherits = TRUE)) get("arquivo_dicionario_sar", inherits = TRUE) else NA_character_,
    if (exists("caminho_dicionario_sar", inherits = TRUE)) get("caminho_dicionario_sar", inherits = TRUE) else NA_character_,
    file.path(pasta_raiz, "Dicionários", "SAR RGPH.xlsx"),
    file.path(pasta_raiz, "Dicionarios", "SAR RGPH.xlsx"),
    file.path(pasta_raiz, "SAR RGPH.xlsx"),
    "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/Dicionários/SAR RGPH.xlsx",
    "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/Dicionarios/SAR RGPH.xlsx",
    "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/SAR RGPH.xlsx"
  )

  candidatos <- candidatos[!is.na(candidatos) & nzchar(candidatos)]
  candidatos <- unique(normalizar_caminho_local(candidatos))
  candidatos[file.exists(candidatos)][1]
}

padronizar_dicionario_sar <- function(df, aba = NA_character_) {
  if (is.null(df) || nrow(df) == 0) return(data.frame())

  nomes_originais <- names(df)
  names(df) <- normalizar_nome_43(names(df))

  obter_coluna <- function(candidatos, padrao = NA_character_) {
    candidatos <- normalizar_nome_43(candidatos)
    col <- candidatos[candidatos %in% names(df)][1]
    if (is.na(col) || length(col) == 0) return(rep(padrao, nrow(df)))
    as.character(df[[col]])
  }

  out <- data.frame(
    aba = aba,
    id = obter_coluna(c("id")),
    modulo = obter_coluna(c("modulo", "módulo", "module")),
    variavel = obter_coluna(c("variavel", "variável", "variable", "nome_variavel")),
    descricao = obter_coluna(c("descricao", "descrição", "pergunta", "question_text", "label")),
    tamanho = obter_coluna(c("tamanho", "size", "length")),
    tipo = obter_coluna(c("tipo", "type")),
    question = obter_coluna(c("question", "alias", "nome_questionario", "questionario")),
    valor = obter_coluna(c("valor", "codigo", "código", "code", "categoria")),
    designacao = obter_coluna(c("designacao", "designação", "rotulo", "rótulo", "label_categoria", "descricao_categoria", "descrição_categoria")),
    stringsAsFactors = FALSE
  )

  out$variavel <- trimws(out$variavel)
  out$variavel[out$variavel == "" | is.na(out$variavel)] <- NA_character_
  out <- out[!is.na(out$variavel), , drop = FALSE]
  out$valor <- como_texto_valor_43(out$valor)
  out$designacao <- como_texto_valor_43(out$designacao)
  out$descricao <- como_texto_valor_43(out$descricao)
  out$modulo <- como_texto_valor_43(out$modulo)
  out$question <- como_texto_valor_43(out$question)
  out$tipo <- como_texto_valor_43(out$tipo)
  out$tamanho <- como_texto_valor_43(out$tamanho)

  out
}

ler_dicionario_sar <- function(arquivo) {
  if (is.na(arquivo) || !file.exists(arquivo) || !usar_readxl) return(data.frame())

  abas <- tryCatch(readxl::excel_sheets(arquivo), error = function(e) character())
  if (length(abas) == 0) return(data.frame())

  lista <- lapply(abas, function(aba) {
    df <- tryCatch(
      suppressMessages(readxl::read_excel(arquivo, sheet = aba, col_types = "text")),
      error = function(e) NULL
    )
    padronizar_dicionario_sar(df, aba = aba)
  })

  dplyr::bind_rows(lista) |>
    dplyr::filter(!is.na(.data$variavel), .data$variavel != "") |>
    dplyr::distinct(.data$aba, .data$modulo, .data$variavel, .data$descricao, .data$tamanho, .data$tipo, .data$question, .data$valor, .data$designacao, .keep_all = TRUE)
}

arquivo_dicionario_sar_43 <- localizar_dicionario_sar()
dicionario_sar_43 <- ler_dicionario_sar(arquivo_dicionario_sar_43)

if (nrow(dicionario_sar_43) == 0) {
  warning(
    "Dicionário SAR não encontrado ou não pôde ser lido. ",
    "As frequências serão geradas com regra heurística de variáveis primárias.",
    call. = FALSE
  )
}

variaveis_dicionario_unicas <- unique(dicionario_sar_43$variavel)

# Tabela de rótulos de variáveis: uma linha por variável, priorizando descrição não vazia.
dicionario_variaveis_43 <- dicionario_sar_43 |>
  dplyr::arrange(.data$variavel, is.na(.data$descricao), is.na(.data$modulo)) |>
  dplyr::group_by(.data$variavel) |>
  dplyr::summarise(
    modulo_dicionario = dplyr::first(stats::na.omit(.data$modulo)),
    descricao = dplyr::first(stats::na.omit(.data$descricao)),
    tipo_dicionario = dplyr::first(stats::na.omit(.data$tipo)),
    tamanho_dicionario = dplyr::first(stats::na.omit(.data$tamanho)),
    question = dplyr::first(stats::na.omit(.data$question)),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    modulo_dicionario = ifelse(length(.data$modulo_dicionario) == 0, NA_character_, .data$modulo_dicionario),
    descricao = ifelse(length(.data$descricao) == 0, NA_character_, .data$descricao),
    tipo_dicionario = ifelse(length(.data$tipo_dicionario) == 0, NA_character_, .data$tipo_dicionario),
    tamanho_dicionario = ifelse(length(.data$tamanho_dicionario) == 0, NA_character_, .data$tamanho_dicionario),
    question = ifelse(length(.data$question) == 0, NA_character_, .data$question)
  )

# Tabela de rótulos de valores.
dicionario_valores_43 <- dicionario_sar_43 |>
  dplyr::filter(!is.na(.data$valor), .data$valor != "", !is.na(.data$designacao), .data$designacao != "") |>
  dplyr::distinct(.data$variavel, .data$valor, .data$designacao, .keep_all = FALSE)

# ============================================================
# 8. Identificar variáveis primárias por módulo
# ============================================================

parece_variavel_derivada <- function(nome) {
  nome_upper <- toupper(nome)
  grepl("_INDICADOR$|^FLAG_|^GRUPO_|^PROP_|^TAXA_|^RAZAO_|^RAZÃO_|^MEDIA_|^MÉDIA_|^MEDIANA_", nome_upper) |
    grepl("_PAD$|_DERIVADO$|_VALIDO$|_VÁLIDO$|_CONSOLIDADO$|_TOTAL$", nome_upper) |
    nome_upper %in% c("ROWID", "OBJECTID", "GEOMETRY", "WKT", "LONGITUDE", "LATITUDE")
}

identificar_variaveis_primarias_base <- function(df, nome_base) {
  nomes <- names(df)

  if (nrow(dicionario_sar_43) > 0) {
    vars_dic <- nomes[nomes %in% variaveis_dicionario_unicas]
    if (incluir_variaveis_fora_dicionario) {
      vars_fora <- nomes[!nomes %in% variaveis_dicionario_unicas & !parece_variavel_derivada(nomes)]
      return(unique(c(vars_dic, vars_fora)))
    }
    return(vars_dic)
  }

  nomes[!parece_variavel_derivada(nomes)]
}

mapa_bases_variaveis <- lapply(names(bases_modulos), function(nome_base) {
  df <- bases_modulos[[nome_base]]
  vars <- identificar_variaveis_primarias_base(df, nome_base)
  data.frame(
    modulo_base = nome_base,
    linhas_base = nrow(df),
    colunas_base = ncol(df),
    variavel = vars,
    esta_no_dicionario = vars %in% variaveis_dicionario_unicas,
    stringsAsFactors = FALSE
  )
}) |>
  dplyr::bind_rows()

mapa_bases_variaveis <- mapa_bases_variaveis |>
  dplyr::left_join(dicionario_variaveis_43, by = "variavel")

# Variáveis do dicionário não encontradas em nenhuma base.
variaveis_dicionario_ausentes_bases <- if (nrow(dicionario_variaveis_43) > 0) {
  dicionario_variaveis_43 |>
    dplyr::filter(!.data$variavel %in% unique(mapa_bases_variaveis$variavel)) |>
    dplyr::arrange(.data$modulo_dicionario, .data$variavel)
} else {
  data.frame()
}

variaveis_bases_fora_dicionario <- mapa_bases_variaveis |>
  dplyr::filter(!.data$esta_no_dicionario) |>
  dplyr::arrange(.data$modulo_base, .data$variavel)

# ============================================================
# 9. Gerar frequências e resumos por variável
# ============================================================

inferir_tipo_coluna <- function(x) {
  if (is.logical(x)) return("logical")
  if (is.numeric(x)) return("numeric")
  if (inherits(x, "Date")) return("date")
  if (inherits(x, "POSIXct") || inherits(x, "POSIXlt")) return("datetime")
  "character"
}

resumir_numerico <- function(x) {
  xn <- como_numero_43(x)
  data.frame(
    minimo = suppressWarnings(min(xn, na.rm = TRUE)),
    p25 = suppressWarnings(as.numeric(stats::quantile(xn, 0.25, na.rm = TRUE, names = FALSE))),
    media = suppressWarnings(mean(xn, na.rm = TRUE)),
    mediana = suppressWarnings(stats::median(xn, na.rm = TRUE)),
    p75 = suppressWarnings(as.numeric(stats::quantile(xn, 0.75, na.rm = TRUE, names = FALSE))),
    maximo = suppressWarnings(max(xn, na.rm = TRUE)),
    stringsAsFactors = FALSE
  ) |>
    corrigir_inf_nan_43()
}

obter_rotulo_valor <- function(variavel, valor) {
  if (is.na(valor) || valor == "") return(NA_character_)
  if (nrow(dicionario_valores_43) == 0) return(NA_character_)
  idx <- dicionario_valores_43$variavel == variavel & dicionario_valores_43$valor == valor
  if (!any(idx, na.rm = TRUE)) return(NA_character_)
  dicionario_valores_43$designacao[which(idx)[1]]
}

gerar_frequencia_variavel <- function(df, modulo_base, variavel, meta) {
  x <- df[[variavel]]
  n_total <- length(x)
  x_txt <- como_texto_valor_43(x)
  flag_ausente <- is.na(x_txt)
  n_ausente <- sum(flag_ausente)
  n_valido <- n_total - n_ausente
  n_distintos_validos <- length(unique(x_txt[!flag_ausente]))
  alta_cardinalidade <- n_distintos_validos > limite_categorias_completo

  valores_para_freq <- x_txt
  valores_para_freq[is.na(valores_para_freq)] <- "<VAZIO/NA>"

  freq <- data.frame(valor = valores_para_freq, stringsAsFactors = FALSE) |>
    dplyr::count(.data$valor, name = "frequencia") |>
    dplyr::arrange(dplyr::desc(.data$frequencia), .data$valor)

  status_frequencia <- "completa"

  if (alta_cardinalidade) {
    freq_top <- freq |>
      dplyr::slice_head(n = top_n_alta_cardinalidade)

    freq_demais <- freq |>
      dplyr::slice(-(seq_len(min(top_n_alta_cardinalidade, nrow(freq)))))

    if (nrow(freq_demais) > 0) {
      freq_demais_linha <- data.frame(
        valor = "<DEMAIS_VALORES_AGRUPADOS>",
        frequencia = sum(freq_demais$frequencia, na.rm = TRUE),
        stringsAsFactors = FALSE
      )
      freq <- dplyr::bind_rows(freq_top, freq_demais_linha)
    } else {
      freq <- freq_top
    }
    status_frequencia <- paste0("top_", top_n_alta_cardinalidade, "_mais_demais")
  }

  freq <- freq |>
    dplyr::mutate(
      modulo_base = modulo_base,
      variavel = variavel,
      descricao = meta$descricao[1],
      modulo_dicionario = meta$modulo_dicionario[1],
      tipo_dicionario = meta$tipo_dicionario[1],
      tamanho_dicionario = meta$tamanho_dicionario[1],
      question = meta$question[1],
      esta_no_dicionario = meta$esta_no_dicionario[1],
      linhas_base = n_total,
      validos = n_valido,
      ausentes = n_ausente,
      distintos_validos = n_distintos_validos,
      alta_cardinalidade = alta_cardinalidade,
      status_frequencia = status_frequencia,
      percentual_total = safe_div(.data$frequencia, n_total, 100),
      percentual_validos = dplyr::if_else(.data$valor == "<VAZIO/NA>", NA_real_, safe_div(.data$frequencia, n_valido, 100)),
      valor_ausente = .data$valor == "<VAZIO/NA>",
      valor_previsto_dicionario = dplyr::if_else(
        .data$valor %in% c("<VAZIO/NA>", "<DEMAIS_VALORES_AGRUPADOS>") | nrow(dicionario_valores_43) == 0,
        NA,
        .data$valor %in% dicionario_valores_43$valor[dicionario_valores_43$variavel == variavel]
      ),
      rotulo_valor = vapply(.data$valor, function(v) obter_rotulo_valor(variavel, v), character(1)),
      categoria = dplyr::case_when(
        .data$valor == "<VAZIO/NA>" ~ "Vazio/NA",
        .data$valor == "<DEMAIS_VALORES_AGRUPADOS>" ~ "Demais valores agrupados",
        !is.na(.data$rotulo_valor) & .data$rotulo_valor != "" ~ paste0(.data$valor, " - ", .data$rotulo_valor),
        TRUE ~ .data$valor
      ),
      tipo_resultado = "Frequência preliminar - não oficial"
    ) |>
    dplyr::select(
      .data$modulo_base, .data$variavel, .data$descricao, .data$modulo_dicionario,
      .data$tipo_dicionario, .data$tamanho_dicionario, .data$question,
      .data$esta_no_dicionario, .data$valor, .data$rotulo_valor, .data$categoria,
      .data$frequencia, .data$percentual_total, .data$percentual_validos,
      .data$linhas_base, .data$validos, .data$ausentes, .data$distintos_validos,
      .data$alta_cardinalidade, .data$status_frequencia, .data$valor_ausente,
      .data$valor_previsto_dicionario, .data$tipo_resultado
    ) |>
    corrigir_inf_nan_43()

  resumo_num <- resumir_numerico(x)
  tipo_inferido <- inferir_tipo_coluna(x)
  prop_ausentes <- safe_div(n_ausente, n_total, 100)
  prop_distintos_validos <- safe_div(n_distintos_validos, n_valido, 100)

  resumo <- data.frame(
    modulo_base = modulo_base,
    variavel = variavel,
    descricao = meta$descricao[1],
    modulo_dicionario = meta$modulo_dicionario[1],
    tipo_dicionario = meta$tipo_dicionario[1],
    tamanho_dicionario = meta$tamanho_dicionario[1],
    question = meta$question[1],
    esta_no_dicionario = meta$esta_no_dicionario[1],
    tipo_inferido = tipo_inferido,
    linhas_base = n_total,
    validos = n_valido,
    ausentes = n_ausente,
    percentual_ausentes = prop_ausentes,
    distintos_validos = n_distintos_validos,
    percentual_distintos_validos = prop_distintos_validos,
    alta_cardinalidade = alta_cardinalidade,
    status_frequencia = status_frequencia,
    minimo = resumo_num$minimo[1],
    p25 = resumo_num$p25[1],
    media = resumo_num$media[1],
    mediana = resumo_num$mediana[1],
    p75 = resumo_num$p75[1],
    maximo = resumo_num$maximo[1],
    stringsAsFactors = FALSE
  ) |>
    corrigir_inf_nan_43()

  valores_nao_previstos <- freq |>
    dplyr::filter(
      .data$esta_no_dicionario,
      !is.na(.data$valor_previsto_dicionario),
      !.data$valor_previsto_dicionario,
      !.data$valor_ausente,
      .data$valor != "<DEMAIS_VALORES_AGRUPADOS>"
    ) |>
    dplyr::select(
      .data$modulo_base, .data$variavel, .data$descricao, .data$valor, .data$frequencia,
      .data$percentual_total, .data$tipo_dicionario, .data$question
    )

  list(frequencia = freq, resumo = resumo, valores_nao_previstos = valores_nao_previstos)
}

frequencias_lista <- list()
resumos_lista <- list()
valores_nao_previstos_lista <- list()

contador <- 0
for (nome_base in names(bases_modulos)) {
  df <- as.data.frame(bases_modulos[[nome_base]], stringsAsFactors = FALSE)
  vars <- mapa_bases_variaveis |>
    dplyr::filter(.data$modulo_base == nome_base) |>
    dplyr::pull(.data$variavel)

  if (length(vars) == 0) next

  cat("Gerando frequências para módulo/base:", nome_base, "-", length(vars), "variáveis\n")

  for (var in vars) {
    contador <- contador + 1
    meta <- mapa_bases_variaveis |>
      dplyr::filter(.data$modulo_base == nome_base, .data$variavel == var) |>
      dplyr::slice_head(n = 1)

    resultado <- gerar_frequencia_variavel(df, nome_base, var, meta)
    chave <- paste(nome_base, var, sep = "__")
    frequencias_lista[[chave]] <- resultado$frequencia
    resumos_lista[[chave]] <- resultado$resumo
    valores_nao_previstos_lista[[chave]] <- resultado$valores_nao_previstos
  }
}

frequencias_variaveis_primarias <- dplyr::bind_rows(frequencias_lista)
resumo_variaveis_primarias <- dplyr::bind_rows(resumos_lista)
valores_nao_previstos_dicionario <- dplyr::bind_rows(valores_nao_previstos_lista)

# ============================================================
# 10. Diagnósticos consolidados
# ============================================================

resumo_modulos_frequencias <- resumo_variaveis_primarias |>
  dplyr::group_by(.data$modulo_base) |>
  dplyr::summarise(
    variaveis_primarias = dplyr::n(),
    variaveis_no_dicionario = sum(.data$esta_no_dicionario, na.rm = TRUE),
    variaveis_fora_dicionario = sum(!.data$esta_no_dicionario, na.rm = TRUE),
    variaveis_alta_cardinalidade = sum(.data$alta_cardinalidade, na.rm = TRUE),
    media_percentual_ausentes = mean(.data$percentual_ausentes, na.rm = TRUE),
    variaveis_com_mais_20pct_ausentes = sum(.data$percentual_ausentes > 20, na.rm = TRUE),
    variaveis_com_mais_50pct_ausentes = sum(.data$percentual_ausentes > 50, na.rm = TRUE),
    .groups = "drop"
  ) |>
  corrigir_inf_nan_43()

variaveis_alta_ausencia <- resumo_variaveis_primarias |>
  dplyr::filter(.data$percentual_ausentes >= 20) |>
  dplyr::arrange(dplyr::desc(.data$percentual_ausentes), .data$modulo_base, .data$variavel)

variaveis_alta_cardinalidade <- resumo_variaveis_primarias |>
  dplyr::filter(.data$alta_cardinalidade) |>
  dplyr::arrange(dplyr::desc(.data$distintos_validos), .data$modulo_base, .data$variavel)

resumo_valores_nao_previstos <- valores_nao_previstos_dicionario |>
  dplyr::group_by(.data$modulo_base, .data$variavel, .data$descricao) |>
  dplyr::summarise(
    valores_nao_previstos_distintos = dplyr::n_distinct(.data$valor),
    frequencia_total_valores_nao_previstos = sum(.data$frequencia, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::arrange(dplyr::desc(.data$frequencia_total_valores_nao_previstos), .data$modulo_base, .data$variavel)

resumo_completude_script_43 <- data.frame(
  indicador = c(
    "Bases analisadas",
    "Variáveis primárias analisadas",
    "Linhas na tabela longa de frequências",
    "Variáveis encontradas no dicionário",
    "Variáveis fora do dicionário analisadas",
    "Variáveis do dicionário ausentes nas bases",
    "Variáveis com alta cardinalidade",
    "Variáveis com 20% ou mais de ausência",
    "Variáveis com 50% ou mais de ausência",
    "Valores não previstos no dicionário",
    "Dicionário SAR encontrado",
    "Pacote readxl disponível"
  ),
  valor = c(
    length(bases_modulos),
    nrow(resumo_variaveis_primarias),
    nrow(frequencias_variaveis_primarias),
    sum(resumo_variaveis_primarias$esta_no_dicionario, na.rm = TRUE),
    sum(!resumo_variaveis_primarias$esta_no_dicionario, na.rm = TRUE),
    nrow(variaveis_dicionario_ausentes_bases),
    nrow(variaveis_alta_cardinalidade),
    nrow(variaveis_alta_ausencia),
    sum(resumo_variaveis_primarias$percentual_ausentes >= 50, na.rm = TRUE),
    nrow(valores_nao_previstos_dicionario),
    ifelse(!is.na(arquivo_dicionario_sar_43) && file.exists(arquivo_dicionario_sar_43), 1, 0),
    ifelse(usar_readxl, 1, 0)
  ),
  stringsAsFactors = FALSE
)

# ============================================================
# 11. Salvar produtos
# ============================================================

pasta_saida_indicadores_43 <- criar_pasta(obter_pasta_saida_indicadores())
pasta_frequencias_43 <- if (exists("pastas_indicadores", inherits = TRUE) && "frequencias_variaveis_primarias" %in% names(pastas_indicadores)) {
  criar_pasta(pastas_indicadores$frequencias_variaveis_primarias)
} else {
  criar_pasta(file.path(pasta_saida_indicadores_43, "frequencias_variaveis_primarias"))
}
pasta_graficos_43 <- if (exists("pastas_indicadores", inherits = TRUE) && "graficos" %in% names(pastas_indicadores)) {
  criar_pasta(pastas_indicadores$graficos)
} else {
  criar_pasta(file.path(pasta_saida_indicadores_43, "graficos"))
}
pasta_relatorios_43 <- if (exists("pastas_indicadores", inherits = TRUE) && "relatorios" %in% names(pastas_indicadores)) {
  criar_pasta(pastas_indicadores$relatorios)
} else {
  criar_pasta(file.path(pasta_saida_indicadores_43, "relatorios"))
}

produtos_frequencias_variaveis_primarias <- list(
  bases_analisadas = names(bases_modulos),
  arquivo_dicionario_sar = arquivo_dicionario_sar_43,
  dicionario_variaveis = dicionario_variaveis_43,
  dicionario_valores = dicionario_valores_43,
  mapa_bases_variaveis = mapa_bases_variaveis,
  frequencias_variaveis_primarias = frequencias_variaveis_primarias,
  resumo_variaveis_primarias = resumo_variaveis_primarias,
  resumo_modulos_frequencias = resumo_modulos_frequencias,
  variaveis_dicionario_ausentes_bases = variaveis_dicionario_ausentes_bases,
  variaveis_bases_fora_dicionario = variaveis_bases_fora_dicionario,
  variaveis_alta_ausencia = variaveis_alta_ausencia,
  variaveis_alta_cardinalidade = variaveis_alta_cardinalidade,
  valores_nao_previstos_dicionario = valores_nao_previstos_dicionario,
  resumo_valores_nao_previstos = resumo_valores_nao_previstos,
  resumo_completude_script_43 = resumo_completude_script_43,
  parametros = list(
    incluir_variaveis_fora_dicionario = incluir_variaveis_fora_dicionario,
    limite_categorias_completo = limite_categorias_completo,
    top_n_alta_cardinalidade = top_n_alta_cardinalidade,
    limite_linhas_csv_frequencias = limite_linhas_csv_frequencias
  )
)

arquivo_produtos_43_rds <- file.path(pasta_frequencias_43, paste0("produtos_frequencias_variaveis_primarias_", id_execucao_indicadores, ".rds"))
arquivo_produtos_43_atual_rds <- file.path(pasta_frequencias_43, "produtos_frequencias_variaveis_primarias_atual.rds")

salvar_rds_seguro(produtos_frequencias_variaveis_primarias, arquivo_produtos_43_rds)
salvar_rds_seguro(produtos_frequencias_variaveis_primarias, arquivo_produtos_43_atual_rds)

tabelas_csv <- list(
  resumo_completude_script_43 = resumo_completude_script_43,
  resumo_modulos_frequencias = resumo_modulos_frequencias,
  resumo_variaveis_primarias = resumo_variaveis_primarias,
  mapa_bases_variaveis = mapa_bases_variaveis,
  variaveis_dicionario_ausentes_bases = variaveis_dicionario_ausentes_bases,
  variaveis_bases_fora_dicionario = variaveis_bases_fora_dicionario,
  variaveis_alta_ausencia = variaveis_alta_ausencia,
  variaveis_alta_cardinalidade = variaveis_alta_cardinalidade,
  valores_nao_previstos_dicionario = valores_nao_previstos_dicionario,
  resumo_valores_nao_previstos = resumo_valores_nao_previstos
)

# Frequência longa em CSV pode ser muito grande. Salva-se completa ou amostra,
# conforme limite definido; o RDS sempre guarda o objeto completo/topado.
frequencias_csv <- if (nrow(frequencias_variaveis_primarias) > limite_linhas_csv_frequencias) {
  utils::head(frequencias_variaveis_primarias, limite_linhas_csv_frequencias)
} else {
  frequencias_variaveis_primarias
}

tabelas_csv$frequencias_variaveis_primarias <- frequencias_csv

arquivos_csv_gerados <- list()
for (nm in names(tabelas_csv)) {
  arq <- file.path(pasta_frequencias_43, paste0(nm, "_", id_execucao_indicadores, ".csv"))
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

# Salvar também um CSV separado por módulo para facilitar a consulta.
arquivos_csv_modulos <- list()
for (mod in unique(frequencias_variaveis_primarias$modulo_base)) {
  df_mod <- frequencias_variaveis_primarias |>
    dplyr::filter(.data$modulo_base == mod)
  nome_limpo <- normalizar_nome_43(mod)
  arq_mod <- file.path(pasta_frequencias_43, paste0("frequencias_", nome_limpo, "_", id_execucao_indicadores, ".csv"))
  salvar_csv_seguro(df_mod, arq_mod)
  arquivos_csv_modulos[[mod]] <- data.frame(
    produto = paste0("frequencias_", mod),
    tipo = "csv",
    arquivo = arq_mod,
    linhas = nrow(df_mod),
    colunas = ncol(df_mod),
    stringsAsFactors = FALSE
  )
}

arquivos_csv_gerados <- dplyr::bind_rows(arquivos_csv_gerados, dplyr::bind_rows(arquivos_csv_modulos))

# ============================================================
# 12. Gráficos básicos
# ============================================================

arquivos_graficos <- data.frame(grafico = character(), arquivo = character(), status = character(), stringsAsFactors = FALSE)

registrar_grafico <- function(nome_grafico, arquivo, status) {
  data.frame(grafico = nome_grafico, arquivo = arquivo, status = status, stringsAsFactors = FALSE)
}

if (usar_ggplot2) {
  grafico_variaveis_modulo <- file.path(pasta_graficos_43, paste0("grafico_variaveis_primarias_por_modulo_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- resumo_modulos_frequencias |>
      dplyr::mutate(modulo_plot = stats::reorder(as.character(.data$modulo_base), .data$variaveis_primarias))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$modulo_plot, y = .data$variaveis_primarias)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Variáveis primárias analisadas por módulo/base", x = NULL, y = "Variáveis") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_variaveis_modulo, p, width = 10, height = 6, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Variáveis primárias por módulo", grafico_variaveis_modulo, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Variáveis primárias por módulo", grafico_variaveis_modulo, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Variáveis primárias por módulo", grafico_variaveis_modulo, paste("erro:", conditionMessage(e))))
  })

  grafico_ausencia <- file.path(pasta_graficos_43, paste0("grafico_top_variaveis_ausentes_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- resumo_variaveis_primarias |>
      dplyr::arrange(dplyr::desc(.data$percentual_ausentes)) |>
      dplyr::slice_head(n = 30) |>
      dplyr::mutate(var_plot = stats::reorder(paste(.data$modulo_base, .data$variavel, sep = " - "), .data$percentual_ausentes))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$var_plot, y = .data$percentual_ausentes)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Top 30 variáveis primárias por percentual de ausência", x = NULL, y = "Ausentes (%)") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_ausencia, p, width = 11, height = 8, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Top variáveis ausentes", grafico_ausencia, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Top variáveis ausentes", grafico_ausencia, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Top variáveis ausentes", grafico_ausencia, paste("erro:", conditionMessage(e))))
  })

  grafico_valores_nao_previstos <- file.path(pasta_graficos_43, paste0("grafico_valores_nao_previstos_dicionario_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- resumo_valores_nao_previstos |>
      dplyr::arrange(dplyr::desc(.data$frequencia_total_valores_nao_previstos)) |>
      dplyr::slice_head(n = 30) |>
      dplyr::mutate(var_plot = stats::reorder(paste(.data$modulo_base, .data$variavel, sep = " - "), .data$frequencia_total_valores_nao_previstos))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$var_plot, y = .data$frequencia_total_valores_nao_previstos)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Top variáveis com valores não previstos no dicionário", x = NULL, y = "Frequência") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_valores_nao_previstos, p, width = 11, height = 8, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Valores não previstos no dicionário", grafico_valores_nao_previstos, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Valores não previstos no dicionário", grafico_valores_nao_previstos, "não gerado: sem valores não previstos"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Valores não previstos no dicionário", grafico_valores_nao_previstos, paste("erro:", conditionMessage(e))))
  })
} else {
  arquivos_graficos <- data.frame(
    grafico = c("Variáveis primárias por módulo", "Top variáveis ausentes", "Valores não previstos no dicionário"),
    arquivo = NA_character_,
    status = "não gerado: pacote ggplot2 ausente",
    stringsAsFactors = FALSE
  )
}

salvar_csv_seguro(
  arquivos_graficos,
  file.path(pasta_frequencias_43, paste0("graficos_frequencias_variaveis_primarias_", id_execucao_indicadores, ".csv"))
)

# ============================================================
# 13. Relatório HTML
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

frequencias_amostra_html <- frequencias_variaveis_primarias |>
  dplyr::group_by(.data$modulo_base, .data$variavel) |>
  dplyr::slice_head(n = 10) |>
  dplyr::ungroup() |>
  dplyr::select(
    .data$modulo_base, .data$variavel, .data$descricao, .data$categoria,
    .data$frequencia, .data$percentual_total, .data$percentual_validos,
    .data$status_frequencia
  )

arquivos_gerados_html <- dplyr::bind_rows(
  data.frame(produto = "produtos_frequencias_variaveis_primarias_rds", tipo = "rds", arquivo = arquivo_produtos_43_rds, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE),
  arquivos_csv_gerados,
  data.frame(produto = arquivos_graficos$grafico, tipo = "png", arquivo = arquivos_graficos$arquivo, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE)
)

corpo_relatorio_43 <- paste0(
  "<h1>RGPH4 - Frequências das variáveis primárias</h1>",
  "<p><strong>ID da execução:</strong> <span class='mono'>", esc_html(id_execucao_indicadores), "</span></p>",
  "<p><strong>Data/hora:</strong> ", esc_html(format(Sys.time(), "%Y-%m-%d %H:%M:%S")), "</p>",
  "<p><strong>Dicionário SAR:</strong> <span class='mono'>", esc_html(ifelse(is.na(arquivo_dicionario_sar_43), "Não localizado", arquivo_dicionario_sar_43)), "</span></p>",
  "<div class='nota'><strong>Aviso metodológico:</strong> Frequências preliminares e internas. Variáveis de alta cardinalidade são truncadas para as principais categorias e o restante é agrupado como demais valores. O objeto RDS preserva todos os produtos consolidados gerados pelo script.</div>",
  "<h2>1. Resumo de completude do script 43</h2>", criar_tabela_html(resumo_completude_script_43),
  "<h2>2. Resumo por módulo/base</h2>", criar_tabela_html(resumo_modulos_frequencias),
  "<h2>3. Resumo das variáveis primárias</h2>", criar_tabela_html(resumo_variaveis_primarias, max_linhas = 300),
  "<h2>4. Amostra das frequências geradas</h2>", criar_tabela_html(frequencias_amostra_html, max_linhas = 500),
  "<h2>5. Variáveis com alta ausência</h2>", criar_tabela_html(variaveis_alta_ausencia, max_linhas = 300),
  "<h2>6. Variáveis com alta cardinalidade</h2>", criar_tabela_html(variaveis_alta_cardinalidade, max_linhas = 300),
  "<h2>7. Valores não previstos no dicionário</h2>", criar_tabela_html(resumo_valores_nao_previstos, max_linhas = 300),
  "<h2>8. Variáveis do dicionário ausentes nas bases</h2>", criar_tabela_html(variaveis_dicionario_ausentes_bases, max_linhas = 300),
  "<h2>9. Variáveis analisadas fora do dicionário</h2>", criar_tabela_html(variaveis_bases_fora_dicionario, max_linhas = 300),
  "<h2>10. Gráficos exploratórios</h2>", html_graficos,
  "<h2>11. Arquivos gerados</h2>", criar_tabela_html(arquivos_gerados_html, max_linhas = 500),
  "<div class='rodape'>Relatório gerado automaticamente pelo script 43_gerar_frequencias_variaveis_primarias.R.</div>"
)

arquivo_relatorio_43 <- file.path(pasta_frequencias_43, paste0("relatorio_frequencias_variaveis_primarias_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Frequências das variáveis primárias", corpo_relatorio_43, arquivo_relatorio_43)

arquivo_relatorio_43_relatorios <- file.path(pasta_relatorios_43, paste0("relatorio_frequencias_variaveis_primarias_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Frequências das variáveis primárias", corpo_relatorio_43, arquivo_relatorio_43_relatorios)

# ============================================================
# 14. Resumo final
# ============================================================

fim_script_43 <- Sys.time()
duracao_script_43 <- difftime(fim_script_43, inicio_script_43, units = "secs")

resumo_execucao_script_43 <- data.frame(
  id_execucao_indicadores = id_execucao_indicadores,
  script = "43_gerar_frequencias_variaveis_primarias.R",
  inicio = format(inicio_script_43, "%Y-%m-%d %H:%M:%S"),
  fim = format(fim_script_43, "%Y-%m-%d %H:%M:%S"),
  duracao_segundos = as.numeric(duracao_script_43),
  bases_analisadas = length(bases_modulos),
  variaveis_primarias_analisadas = nrow(resumo_variaveis_primarias),
  linhas_frequencias = nrow(frequencias_variaveis_primarias),
  variaveis_alta_cardinalidade = nrow(variaveis_alta_cardinalidade),
  variaveis_alta_ausencia = nrow(variaveis_alta_ausencia),
  valores_nao_previstos = nrow(valores_nao_previstos_dicionario),
  dicionario_sar_encontrado = ifelse(!is.na(arquivo_dicionario_sar_43) && file.exists(arquivo_dicionario_sar_43), 1, 0),
  arquivo_produtos_rds = arquivo_produtos_43_rds,
  relatorio_html = arquivo_relatorio_43,
  stringsAsFactors = FALSE
)

salvar_csv_seguro(resumo_execucao_script_43, file.path(pasta_frequencias_43, paste0("resumo_execucao_script_43_", id_execucao_indicadores, ".csv")))
salvar_rds_seguro(resumo_execucao_script_43, file.path(pasta_frequencias_43, paste0("resumo_execucao_script_43_", id_execucao_indicadores, ".rds")))

cat("\nFrequências das variáveis primárias geradas.\n")
cat("Bases analisadas:", length(bases_modulos), "\n")
cat("Variáveis primárias analisadas:", nrow(resumo_variaveis_primarias), "\n")
cat("Linhas na tabela de frequências:", nrow(frequencias_variaveis_primarias), "\n")
cat("Variáveis com alta cardinalidade:", nrow(variaveis_alta_cardinalidade), "\n")
cat("Variáveis com alta ausência:", nrow(variaveis_alta_ausencia), "\n")
cat("Valores não previstos no dicionário:", nrow(valores_nao_previstos_dicionario), "\n")
cat("Produtos RDS:", arquivo_produtos_43_rds, "\n")
cat("Relatório HTML:", arquivo_relatorio_43, "\n")
cat("Duração:", round(as.numeric(duracao_script_43), 2), "segundos\n")
cat("============================================================\n")
