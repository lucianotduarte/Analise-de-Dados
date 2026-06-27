# -*- coding: UTF-8 -*-
# ============================================================
# RGPH4 - Etapa 3: Indicadores derivados preliminares
# Script 39: Calcular indicadores preliminares do agregado familiar
# Arquivo: 39_calcular_indicadores_agregado_familiar.R
# ============================================================
# Objetivo:
# - Carregar a configuração da Etapa 3.
# - Reaproveitar a base de agregado preparada pelo script 32.
# - Padronizar variáveis do módulo de agregado familiar.
# - Calcular indicadores preliminares sobre acesso/uso de Internet,
#   atividades agropecuárias/pesca/caça, tamanho do agregado e completude da
#   listagem de pessoas.
# - Gerar saídas em RDS, CSV, HTML e gráficos básicos.
#
# Variáveis principais tratadas no dicionário SAR RGPH.xlsx:
# - AFA000: id do agregado.
# - AFA001: o agregado possui conexão fixa à Internet.
# - AFA002: algum membro usou Internet no telemóvel/computador nos últimos 3 meses.
# - AFB001: agricultura de sequeiro.
# - AFB002: agricultura de regadio.
# - AFB003: horticultura.
# - AFB004: pecuária/criação de animais.
# - AFB005: apicultura/produção de mel.
# - AFB006: cultura de caju.
# - AFB007: outra arboricultura.
# - AFB008: silvicultura e colheita.
# - AFB009: pesca e aquacultura.
# - AFB010: caça.
# - AFC001: total de pessoas do agregado que praticaram agricultura.
# - AFC002: total masculino que praticou agricultura.
# - AFC003: total feminino que praticou agricultura.
# - AFH001: quantidade de pessoas que vivem habitualmente no agregado e pessoas que passaram a noite.
# - AFI001: todas as pessoas residentes e visitas já foram listadas.
#
# Observação metodológica:
# Os indicadores produzidos neste script são preliminares, internos e não oficiais.
# Eles servem para controle de qualidade, avaliação da coleta, sala de veille e
# coordenação técnica. Não substituem os resultados finais editados e imputados.
# ============================================================

options(stringsAsFactors = FALSE, scipen = 999, encoding = "UTF-8", warn = 1)

inicio_script_39 <- Sys.time()

cat("============================================================\n")
cat("RGPH4 - Etapa 3: Script 39 - Indicadores do agregado familiar\n")
cat("Início:", format(inicio_script_39, "%Y-%m-%d %H:%M:%S"), "\n")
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

pacotes_obrigatorios_39 <- c("dplyr", "readr", "stringr", "tidyr")
pacotes_ausentes_39 <- pacotes_obrigatorios_39[
  !vapply(pacotes_obrigatorios_39, requireNamespace, logical(1), quietly = TRUE)
]

if (length(pacotes_ausentes_39) > 0) {
  stop(
    "Pacotes obrigatórios ausentes para o script 39: ",
    paste(pacotes_ausentes_39, collapse = ", "),
    ". Instale com install.packages(c(",
    paste(sprintf('"%s"', pacotes_ausentes_39), collapse = ", "),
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
# 3. Funções auxiliares
# ============================================================

remover_acentos_39 <- function(x) {
  x <- as.character(x)
  y <- suppressWarnings(iconv(x, from = "", to = "ASCII//TRANSLIT"))
  y[is.na(y)] <- x[is.na(y)]
  y
}

normalizar_categoria_39 <- function(x) {
  x <- as.character(x)
  x <- remover_acentos_39(x)
  x <- toupper(trimws(x))
  x <- gsub("[[:space:]]+", "_", x)
  x <- gsub("[^A-Z0-9_]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x[x == "" | is.na(x)] <- NA_character_
  x
}

valor_vazio_39 <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

como_numero_39 <- function(x) {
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

coalesce_colunas_39 <- function(df, candidatas, padrao = NA_character_) {
  candidatas <- candidatas[candidatas %in% names(df)]
  if (length(candidatas) == 0) return(rep(padrao, nrow(df)))

  x <- as.character(df[[candidatas[1]]])

  if (length(candidatas) > 1) {
    for (col in candidatas[-1]) {
      vazio <- valor_vazio_39(x)
      x[vazio] <- as.character(df[[col]][vazio])
    }
  }

  x[valor_vazio_39(x)] <- NA_character_
  x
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

corrigir_inf_nan_39 <- function(df) {
  df[] <- lapply(df, function(x) {
    if (is.numeric(x)) x[is.nan(x) | is.infinite(x)] <- NA_real_
    x
  })
  df
}

# ============================================================
# 4. Carregar base de agregado
# ============================================================

extrair_base_lista <- function(obj, candidatos) {
  if (!is.list(obj)) return(NULL)
  nomes <- names(obj)
  nome <- candidatos[candidatos %in% nomes][1]
  if (!is.na(nome) && length(nome) > 0) return(as.data.frame(obj[[nome]], stringsAsFactors = FALSE))
  NULL
}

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

  NULL
}

bases_32 <- carregar_bases_analiticas_32()

base_agregado <- extrair_base_lista(
  bases_32,
  c("agregado", "agregados", "base_agregado_indicadores", "base_agregados_indicadores", "agregado_familiar")
)

if (is.null(base_agregado)) {
  stop(
    "Não foi possível localizar a base do módulo agregado. ",
    "Execute antes o script 32 e confirme se a lista contém a base 'agregado'.",
    call. = FALSE
  )
}

if (nrow(base_agregado) == 0) stop("A base de agregado carregada está vazia.", call. = FALSE)

# ============================================================
# 5. Variáveis candidatas e recodificações
# ============================================================

candidatas_agregado <- list(
  cod_regiao = c("COD_REGIAO_INDICADOR", "COD_REGIAO_PAD", "COD_REGIAO", "REGIAO"),
  cod_setor = c("COD_SETOR_INDICADOR", "COD_SETOR_PAD", "COD_SETOR", "SETOR"),
  cod_dr = c("COD_DR_INDICADOR", "COD_DR_PAD", "COD_DR", "DR"),
  cod_loc = c("COD_LOC_INDICADOR", "COD_LOC_PAD", "COD_LOC", "LOCALIDADE"),
  meio = c("MEIO_INDICADOR", "MEIO_PAD", "MILIEU", "URBANO_RURAL", "MEIO"),
  id_agregado = c("ID_AGREGADO_INDICADOR", "AFA000"),
  internet_fixa = c("INTERNET_FIXA_INDICADOR", "ACESSO_INTERNET_FIXA_INDICADOR", "AFA001"),
  uso_internet_3m = c("USO_INTERNET_3M_INDICADOR", "USO_INTERNET_INDICADOR", "AFA002"),
  agricultura_sequeiro = c("AGRICULTURA_SEQUEIRO_INDICADOR", "AFB001"),
  agricultura_regadio = c("AGRICULTURA_REGADIO_INDICADOR", "AFB002"),
  horticultura = c("HORTICULTURA_INDICADOR", "AFB003"),
  pecuaria = c("PECUARIA_INDICADOR", "CRIACAO_ANIMAIS_INDICADOR", "AFB004"),
  apicultura = c("APICULTURA_INDICADOR", "AFB005"),
  cultura_caju = c("CULTURA_CAJU_INDICADOR", "AFB006"),
  outra_arboricultura = c("OUTRA_ARBORIZACAO_INDICADOR", "OUTRA_ARBORICULTURA_INDICADOR", "AFB007"),
  silvicultura_colheita = c("SILVICULTURA_COLHEITA_INDICADOR", "SILVICULTURA_INDICADOR", "AFB008"),
  pesca_aquacultura = c("PESCA_AQUACULTURA_INDICADOR", "PESCA_INDICADOR", "AFB009"),
  caca = c("CACA_INDICADOR", "CAÇA_INDICADOR", "AFB010"),
  total_pessoas_agricultura = c("TOTAL_PESSOAS_AGRICULTURA_INDICADOR", "AFC001"),
  total_masculino_agricultura = c("TOTAL_MASCULINO_AGRICULTURA_INDICADOR", "AFC002"),
  total_feminino_agricultura = c("TOTAL_FEMININO_AGRICULTURA_INDICADOR", "AFC003"),
  total_pessoas_agregado = c("TOTAL_PESSOAS_AGREGADO_INDICADOR", "PESSOAS_AGREGADO_INDICADOR", "AFH001"),
  status_listagem_pessoas = c("STATUS_LISTAGEM_PESSOAS_INDICADOR", "AFH003"),
  todas_pessoas_listadas = c("TODAS_PESSOAS_LISTADAS_INDICADOR", "TODAS_PESSOAS_RESIDENTES_VISITAS_LISTADAS_INDICADOR", "AFI001")
)

recodificar_sim_nao_39 <- function(x) {
  y <- normalizar_categoria_39(x)
  dplyr::case_when(
    y %in% c("1", "SIM", "S", "YES", "Y") ~ "Sim",
    y %in% c("2", "NAO", "N", "NO") ~ "Não",
    y %in% c("8", "9", "88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO", "SEM_INFORMACAO") ~ "Não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ "Outro/ignorado"
  )
}

# ============================================================
# 6. Preparar base de agregado familiar
# ============================================================

base_agregado$COD_REGIAO_INDICADOR <- coalesce_colunas_39(base_agregado, candidatas_agregado$cod_regiao, "Não informado")
base_agregado$COD_SETOR_INDICADOR <- coalesce_colunas_39(base_agregado, candidatas_agregado$cod_setor, "Não informado")
base_agregado$COD_DR_INDICADOR <- coalesce_colunas_39(base_agregado, candidatas_agregado$cod_dr, "Não informado")
base_agregado$COD_LOC_INDICADOR <- coalesce_colunas_39(base_agregado, candidatas_agregado$cod_loc, "Não informado")
base_agregado$MEIO_INDICADOR <- coalesce_colunas_39(base_agregado, candidatas_agregado$meio, "Não informado")
base_agregado$ID_AGREGADO_INDICADOR <- coalesce_colunas_39(base_agregado, candidatas_agregado$id_agregado)

base_agregado$INTERNET_FIXA_INDICADOR <- recodificar_sim_nao_39(coalesce_colunas_39(base_agregado, candidatas_agregado$internet_fixa))
base_agregado$USO_INTERNET_3M_INDICADOR <- recodificar_sim_nao_39(coalesce_colunas_39(base_agregado, candidatas_agregado$uso_internet_3m))

base_agregado$AGRICULTURA_SEQUEIRO_INDICADOR <- recodificar_sim_nao_39(coalesce_colunas_39(base_agregado, candidatas_agregado$agricultura_sequeiro))
base_agregado$AGRICULTURA_REGADIO_INDICADOR <- recodificar_sim_nao_39(coalesce_colunas_39(base_agregado, candidatas_agregado$agricultura_regadio))
base_agregado$HORTICULTURA_INDICADOR <- recodificar_sim_nao_39(coalesce_colunas_39(base_agregado, candidatas_agregado$horticultura))
base_agregado$PECUARIA_INDICADOR <- recodificar_sim_nao_39(coalesce_colunas_39(base_agregado, candidatas_agregado$pecuaria))
base_agregado$APICULTURA_INDICADOR <- recodificar_sim_nao_39(coalesce_colunas_39(base_agregado, candidatas_agregado$apicultura))
base_agregado$CULTURA_CAJU_INDICADOR <- recodificar_sim_nao_39(coalesce_colunas_39(base_agregado, candidatas_agregado$cultura_caju))
base_agregado$OUTRA_ARBORICULTURA_INDICADOR <- recodificar_sim_nao_39(coalesce_colunas_39(base_agregado, candidatas_agregado$outra_arboricultura))
base_agregado$SILVICULTURA_COLHEITA_INDICADOR <- recodificar_sim_nao_39(coalesce_colunas_39(base_agregado, candidatas_agregado$silvicultura_colheita))
base_agregado$PESCA_AQUACULTURA_INDICADOR <- recodificar_sim_nao_39(coalesce_colunas_39(base_agregado, candidatas_agregado$pesca_aquacultura))
base_agregado$CACA_INDICADOR <- recodificar_sim_nao_39(coalesce_colunas_39(base_agregado, candidatas_agregado$caca))

base_agregado$TOTAL_PESSOAS_AGRICULTURA_INDICADOR <- como_numero_39(coalesce_colunas_39(base_agregado, candidatas_agregado$total_pessoas_agricultura))
base_agregado$TOTAL_MASCULINO_AGRICULTURA_INDICADOR <- como_numero_39(coalesce_colunas_39(base_agregado, candidatas_agregado$total_masculino_agricultura))
base_agregado$TOTAL_FEMININO_AGRICULTURA_INDICADOR <- como_numero_39(coalesce_colunas_39(base_agregado, candidatas_agregado$total_feminino_agricultura))
base_agregado$TOTAL_PESSOAS_AGREGADO_INDICADOR <- como_numero_39(coalesce_colunas_39(base_agregado, candidatas_agregado$total_pessoas_agregado))
base_agregado$STATUS_LISTAGEM_PESSOAS_INDICADOR <- como_numero_39(coalesce_colunas_39(base_agregado, candidatas_agregado$status_listagem_pessoas))
base_agregado$TODAS_PESSOAS_LISTADAS_INDICADOR <- recodificar_sim_nao_39(coalesce_colunas_39(base_agregado, candidatas_agregado$todas_pessoas_listadas))

cols_atividades_agro <- c(
  "AGRICULTURA_SEQUEIRO_INDICADOR",
  "AGRICULTURA_REGADIO_INDICADOR",
  "HORTICULTURA_INDICADOR",
  "PECUARIA_INDICADOR",
  "APICULTURA_INDICADOR",
  "CULTURA_CAJU_INDICADOR",
  "OUTRA_ARBORICULTURA_INDICADOR",
  "SILVICULTURA_COLHEITA_INDICADOR",
  "PESCA_AQUACULTURA_INDICADOR",
  "CACA_INDICADOR"
)

base_agregado$FLAG_INTERNET_FIXA <- base_agregado$INTERNET_FIXA_INDICADOR == "Sim"
base_agregado$FLAG_USO_INTERNET_3M <- base_agregado$USO_INTERNET_3M_INDICADOR == "Sim"
base_agregado$FLAG_ATIVIDADE_AGROPECUARIA_PESCA_CACA <- apply(
  base_agregado[, cols_atividades_agro, drop = FALSE],
  1,
  function(x) any(x == "Sim", na.rm = TRUE)
)
base_agregado$FLAG_TODAS_PESSOAS_LISTADAS <- base_agregado$TODAS_PESSOAS_LISTADAS_INDICADOR == "Sim"
base_agregado$FLAG_LISTAGEM_INCOMPLETA <- base_agregado$TODAS_PESSOAS_LISTADAS_INDICADOR == "Não"
base_agregado$FLAG_TOTAL_PESSOAS_AGREGADO_VALIDO <- !is.na(base_agregado$TOTAL_PESSOAS_AGREGADO_INDICADOR) &
  base_agregado$TOTAL_PESSOAS_AGREGADO_INDICADOR >= 0 &
  base_agregado$TOTAL_PESSOAS_AGREGADO_INDICADOR <= 99
base_agregado$FLAG_TOTAL_PESSOAS_AGRICULTURA_VALIDO <- !is.na(base_agregado$TOTAL_PESSOAS_AGRICULTURA_INDICADOR) &
  base_agregado$TOTAL_PESSOAS_AGRICULTURA_INDICADOR >= 0 &
  base_agregado$TOTAL_PESSOAS_AGRICULTURA_INDICADOR <= 99

base_agregado$TOTAL_AGRICULTURA_SEXO_SOMA <- rowSums(
  cbind(
    base_agregado$TOTAL_MASCULINO_AGRICULTURA_INDICADOR,
    base_agregado$TOTAL_FEMININO_AGRICULTURA_INDICADOR
  ),
  na.rm = TRUE
)
base_agregado$TOTAL_AGRICULTURA_SEXO_SOMA[
  is.na(base_agregado$TOTAL_MASCULINO_AGRICULTURA_INDICADOR) & is.na(base_agregado$TOTAL_FEMININO_AGRICULTURA_INDICADOR)
] <- NA_real_

base_agregado$FLAG_TOTAL_AGRICULTURA_SEXO_CONSISTENTE <- !is.na(base_agregado$TOTAL_PESSOAS_AGRICULTURA_INDICADOR) &
  !is.na(base_agregado$TOTAL_AGRICULTURA_SEXO_SOMA) &
  base_agregado$TOTAL_PESSOAS_AGRICULTURA_INDICADOR == base_agregado$TOTAL_AGRICULTURA_SEXO_SOMA

base_agregado$FLAG_TOTAL_AGRICULTURA_MAIOR_QUE_AGREGADO <- !is.na(base_agregado$TOTAL_PESSOAS_AGRICULTURA_INDICADOR) &
  !is.na(base_agregado$TOTAL_PESSOAS_AGREGADO_INDICADOR) &
  base_agregado$TOTAL_PESSOAS_AGRICULTURA_INDICADOR > base_agregado$TOTAL_PESSOAS_AGREGADO_INDICADOR

base_agregado$GRUPO_TAMANHO_AGREGADO <- dplyr::case_when(
  base_agregado$FLAG_TOTAL_PESSOAS_AGREGADO_VALIDO & base_agregado$TOTAL_PESSOAS_AGREGADO_INDICADOR == 1 ~ "1 pessoa",
  base_agregado$FLAG_TOTAL_PESSOAS_AGREGADO_VALIDO & base_agregado$TOTAL_PESSOAS_AGREGADO_INDICADOR >= 2 & base_agregado$TOTAL_PESSOAS_AGREGADO_INDICADOR <= 3 ~ "2-3 pessoas",
  base_agregado$FLAG_TOTAL_PESSOAS_AGREGADO_VALIDO & base_agregado$TOTAL_PESSOAS_AGREGADO_INDICADOR >= 4 & base_agregado$TOTAL_PESSOAS_AGREGADO_INDICADOR <= 5 ~ "4-5 pessoas",
  base_agregado$FLAG_TOTAL_PESSOAS_AGREGADO_VALIDO & base_agregado$TOTAL_PESSOAS_AGREGADO_INDICADOR >= 6 & base_agregado$TOTAL_PESSOAS_AGREGADO_INDICADOR <= 9 ~ "6-9 pessoas",
  base_agregado$FLAG_TOTAL_PESSOAS_AGREGADO_VALIDO & base_agregado$TOTAL_PESSOAS_AGREGADO_INDICADOR >= 10 ~ "10 pessoas ou mais",
  TRUE ~ "Não informado/inválido"
)

# ============================================================
# 7. Diagnóstico de variáveis detectadas
# ============================================================

variaveis_agregado_detectadas <- data.frame(
  bloco = names(candidatas_agregado),
  variaveis_encontradas = vapply(candidatas_agregado, function(v) {
    enc <- v[v %in% names(base_agregado)]
    if (length(enc) == 0) "Nenhuma" else paste(enc, collapse = "; ")
  }, character(1)),
  primeira_usada = vapply(candidatas_agregado, function(v) {
    enc <- v[v %in% names(base_agregado)]
    if (length(enc) == 0) NA_character_ else enc[1]
  }, character(1)),
  stringsAsFactors = FALSE
)

# ============================================================
# 8. Funções de cálculo dos indicadores do agregado
# ============================================================

calcular_metricas_agregado <- function(df, grupo_cols = NULL, nivel = "País") {
  grupo_cols <- if (is.null(grupo_cols)) character() else grupo_cols[grupo_cols %in% names(df)]

  resumir <- function(data) {
    data |>
      dplyr::summarise(
        agregados = dplyr::n(),
        agregados_com_internet_fixa = sum(.data$FLAG_INTERNET_FIXA, na.rm = TRUE),
        agregados_com_uso_internet_3m = sum(.data$FLAG_USO_INTERNET_3M, na.rm = TRUE),
        agregados_com_atividade_agro_pesca_caca = sum(.data$FLAG_ATIVIDADE_AGROPECUARIA_PESCA_CACA, na.rm = TRUE),
        agregados_com_total_pessoas_valido = sum(.data$FLAG_TOTAL_PESSOAS_AGREGADO_VALIDO, na.rm = TRUE),
        total_pessoas_declaradas = sum(.data$TOTAL_PESSOAS_AGREGADO_INDICADOR[.data$FLAG_TOTAL_PESSOAS_AGREGADO_VALIDO], na.rm = TRUE),
        tamanho_medio_agregado = mean(.data$TOTAL_PESSOAS_AGREGADO_INDICADOR[.data$FLAG_TOTAL_PESSOAS_AGREGADO_VALIDO], na.rm = TRUE),
        tamanho_mediano_agregado = stats::median(.data$TOTAL_PESSOAS_AGREGADO_INDICADOR[.data$FLAG_TOTAL_PESSOAS_AGREGADO_VALIDO], na.rm = TRUE),
        agregados_com_todas_pessoas_listadas = sum(.data$FLAG_TODAS_PESSOAS_LISTADAS, na.rm = TRUE),
        agregados_com_listagem_incompleta = sum(.data$FLAG_LISTAGEM_INCOMPLETA, na.rm = TRUE),
        agregados_com_total_agricultura_valido = sum(.data$FLAG_TOTAL_PESSOAS_AGRICULTURA_VALIDO, na.rm = TRUE),
        pessoas_agricultura_total = sum(.data$TOTAL_PESSOAS_AGRICULTURA_INDICADOR[.data$FLAG_TOTAL_PESSOAS_AGRICULTURA_VALIDO], na.rm = TRUE),
        pessoas_agricultura_masculino = sum(.data$TOTAL_MASCULINO_AGRICULTURA_INDICADOR, na.rm = TRUE),
        pessoas_agricultura_feminino = sum(.data$TOTAL_FEMININO_AGRICULTURA_INDICADOR, na.rm = TRUE),
        agregados_com_total_agricultura_sexo_consistente = sum(.data$FLAG_TOTAL_AGRICULTURA_SEXO_CONSISTENTE, na.rm = TRUE),
        agregados_com_total_agricultura_maior_que_agregado = sum(.data$FLAG_TOTAL_AGRICULTURA_MAIOR_QUE_AGREGADO, na.rm = TRUE),
        .groups = "drop"
      )
  }

  if (length(grupo_cols) == 0) {
    out <- resumir(df) |> dplyr::mutate(nivel_agregacao = nivel, .before = 1)
  } else {
    out <- df |>
      dplyr::group_by(dplyr::across(dplyr::all_of(grupo_cols))) |>
      resumir() |>
      dplyr::mutate(nivel_agregacao = nivel, .before = 1)
  }

  out |>
    dplyr::mutate(
      prop_agregados_com_internet_fixa = safe_div(.data$agregados_com_internet_fixa, .data$agregados, 100),
      prop_agregados_com_uso_internet_3m = safe_div(.data$agregados_com_uso_internet_3m, .data$agregados, 100),
      prop_agregados_com_atividade_agro_pesca_caca = safe_div(.data$agregados_com_atividade_agro_pesca_caca, .data$agregados, 100),
      prop_agregados_com_total_pessoas_valido = safe_div(.data$agregados_com_total_pessoas_valido, .data$agregados, 100),
      prop_agregados_com_todas_pessoas_listadas = safe_div(.data$agregados_com_todas_pessoas_listadas, .data$agregados, 100),
      prop_agregados_com_listagem_incompleta = safe_div(.data$agregados_com_listagem_incompleta, .data$agregados, 100),
      media_pessoas_agricultura_por_agregado_agro = safe_div(.data$pessoas_agricultura_total, .data$agregados_com_atividade_agro_pesca_caca, 1),
      prop_mulheres_entre_pessoas_agricultura = safe_div(.data$pessoas_agricultura_feminino, .data$pessoas_agricultura_total, 100),
      prop_consistencia_total_agricultura_sexo = safe_div(.data$agregados_com_total_agricultura_sexo_consistente, .data$agregados_com_total_agricultura_valido, 100),
      prop_total_agricultura_maior_que_agregado = safe_div(.data$agregados_com_total_agricultura_maior_que_agregado, .data$agregados_com_total_agricultura_valido, 100),
      tipo_resultado = "Preliminar - não oficial"
    ) |>
    corrigir_inf_nan_39()
}

calcular_distribuicao_agregado <- function(df, grupo_cols = NULL, var, nivel, filtro_logico = NULL) {
  if (!var %in% names(df)) return(data.frame())

  df_res <- df
  if (!is.null(filtro_logico)) df_res <- df_res[filtro_logico(df_res), , drop = FALSE]

  df_res <- df_res |> dplyr::mutate(CATEGORIA = as.character(.data[[var]]))
  df_res$CATEGORIA[is.na(df_res$CATEGORIA) | trimws(df_res$CATEGORIA) == ""] <- "Não informado"

  grupo_cols <- if (is.null(grupo_cols)) character() else grupo_cols[grupo_cols %in% names(df_res)]

  if (length(grupo_cols) == 0) {
    out <- df_res |>
      dplyr::count(.data$CATEGORIA, name = "frequencia") |>
      dplyr::mutate(total = sum(.data$frequencia), percentual = safe_div(.data$frequencia, .data$total, 100)) |>
      dplyr::mutate(nivel_agregacao = nivel, variavel = var, .before = 1)
  } else {
    out <- df_res |>
      dplyr::group_by(dplyr::across(dplyr::all_of(grupo_cols)), .data$CATEGORIA) |>
      dplyr::summarise(frequencia = dplyr::n(), .groups = "drop_last") |>
      dplyr::mutate(total = sum(.data$frequencia), percentual = safe_div(.data$frequencia, .data$total, 100)) |>
      dplyr::ungroup() |>
      dplyr::mutate(nivel_agregacao = nivel, variavel = var, .before = 1)
  }

  out |> dplyr::mutate(tipo_resultado = "Preliminar - não oficial")
}

calcular_atividades_agro <- function(df, grupo_cols = NULL, nivel = "País") {
  mapa <- data.frame(
    variavel = cols_atividades_agro,
    atividade = c(
      "Agricultura de sequeiro",
      "Agricultura de regadio",
      "Horticultura",
      "Pecuária/criação de animais",
      "Apicultura/produção de mel",
      "Cultura de caju",
      "Outra arboricultura",
      "Silvicultura e colheita",
      "Pesca e aquacultura",
      "Caça"
    ),
    stringsAsFactors = FALSE
  )

  grupo_cols <- if (is.null(grupo_cols)) character() else grupo_cols[grupo_cols %in% names(df)]

  if (length(grupo_cols) == 0) {
    out <- lapply(seq_len(nrow(mapa)), function(i) {
      data.frame(
        nivel_agregacao = nivel,
        atividade = mapa$atividade[i],
        agregados = nrow(df),
        agregados_com_atividade = sum(df[[mapa$variavel[i]]] == "Sim", na.rm = TRUE),
        stringsAsFactors = FALSE
      )
    }) |>
      dplyr::bind_rows()
  } else {
    out <- lapply(seq_len(nrow(mapa)), function(i) {
      df |>
        dplyr::group_by(dplyr::across(dplyr::all_of(grupo_cols))) |>
        dplyr::summarise(
          agregados = dplyr::n(),
          agregados_com_atividade = sum(.data[[mapa$variavel[i]]] == "Sim", na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::mutate(
          nivel_agregacao = nivel,
          atividade = mapa$atividade[i],
          .before = 1
        )
    }) |>
      dplyr::bind_rows()
  }

  out |>
    dplyr::mutate(
      percentual = safe_div(.data$agregados_com_atividade, .data$agregados, 100),
      tipo_resultado = "Preliminar - não oficial"
    ) |>
    corrigir_inf_nan_39()
}

# ============================================================
# 9. Calcular produtos
# ============================================================

indicadores_agregado_pais <- calcular_metricas_agregado(base_agregado, NULL, "País")
indicadores_agregado_regiao <- calcular_metricas_agregado(base_agregado, c("COD_REGIAO_INDICADOR"), "Região")
indicadores_agregado_setor <- calcular_metricas_agregado(base_agregado, c("COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR"), "Setor")
indicadores_agregado_dr <- calcular_metricas_agregado(base_agregado, c("COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR", "COD_DR_INDICADOR"), "DR")
indicadores_agregado_meio <- calcular_metricas_agregado(base_agregado, c("MEIO_INDICADOR"), "Meio urbano/rural")
indicadores_agregado_regiao_meio <- calcular_metricas_agregado(base_agregado, c("COD_REGIAO_INDICADOR", "MEIO_INDICADOR"), "Região x meio")

indicadores_agregado_consolidados <- dplyr::bind_rows(
  indicadores_agregado_pais,
  indicadores_agregado_regiao,
  indicadores_agregado_setor,
  indicadores_agregado_dr,
  indicadores_agregado_meio,
  indicadores_agregado_regiao_meio
)

dist_internet_fixa_pais <- calcular_distribuicao_agregado(base_agregado, NULL, "INTERNET_FIXA_INDICADOR", "País")
dist_uso_internet_3m_pais <- calcular_distribuicao_agregado(base_agregado, NULL, "USO_INTERNET_3M_INDICADOR", "País")
dist_tamanho_agregado_pais <- calcular_distribuicao_agregado(base_agregado, NULL, "GRUPO_TAMANHO_AGREGADO", "País")
dist_listagem_pessoas_pais <- calcular_distribuicao_agregado(base_agregado, NULL, "TODAS_PESSOAS_LISTADAS_INDICADOR", "País")
dist_tamanho_agregado_regiao <- calcular_distribuicao_agregado(base_agregado, c("COD_REGIAO_INDICADOR"), "GRUPO_TAMANHO_AGREGADO", "Região")

atividades_agro_pais <- calcular_atividades_agro(base_agregado, NULL, "País")
atividades_agro_regiao <- calcular_atividades_agro(base_agregado, c("COD_REGIAO_INDICADOR"), "Região")
atividades_agro_meio <- calcular_atividades_agro(base_agregado, c("MEIO_INDICADOR"), "Meio urbano/rural")

anomalias_agregado <- base_agregado |>
  dplyr::filter(
    .data$FLAG_TOTAL_AGRICULTURA_MAIOR_QUE_AGREGADO |
      (.data$FLAG_ATIVIDADE_AGROPECUARIA_PESCA_CACA & !.data$FLAG_TOTAL_PESSOAS_AGRICULTURA_VALIDO) |
      .data$FLAG_LISTAGEM_INCOMPLETA
  ) |>
  dplyr::select(
    dplyr::any_of(c(
      "COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR", "COD_DR_INDICADOR", "ID_AGREGADO_INDICADOR",
      "TOTAL_PESSOAS_AGREGADO_INDICADOR", "TOTAL_PESSOAS_AGRICULTURA_INDICADOR",
      "TOTAL_MASCULINO_AGRICULTURA_INDICADOR", "TOTAL_FEMININO_AGRICULTURA_INDICADOR",
      "TODAS_PESSOAS_LISTADAS_INDICADOR", "FLAG_TOTAL_AGRICULTURA_MAIOR_QUE_AGREGADO",
      "FLAG_TOTAL_AGRICULTURA_SEXO_CONSISTENTE"
    ))
  )

diagnostico_base_agregado <- data.frame(
  indicador = c(
    "Registros na base de agregado",
    "Agregados com identificador informado",
    "Agregados com conexão fixa à Internet",
    "Agregados com uso de Internet nos últimos 3 meses",
    "Agregados com alguma atividade agropecuária/pesca/caça",
    "Agregados com total de pessoas do agregado válido",
    "Total de pessoas declaradas em AFH001",
    "Agregados com todas as pessoas listadas",
    "Agregados com listagem incompleta",
    "Agregados com total de pessoas na agricultura válido",
    "Agregados com total agricultura por sexo consistente",
    "Agregados com total agricultura maior que total do agregado",
    "Registros em lista de anomalias"
  ),
  valor = c(
    nrow(base_agregado),
    sum(!valor_vazio_39(base_agregado$ID_AGREGADO_INDICADOR), na.rm = TRUE),
    sum(base_agregado$FLAG_INTERNET_FIXA, na.rm = TRUE),
    sum(base_agregado$FLAG_USO_INTERNET_3M, na.rm = TRUE),
    sum(base_agregado$FLAG_ATIVIDADE_AGROPECUARIA_PESCA_CACA, na.rm = TRUE),
    sum(base_agregado$FLAG_TOTAL_PESSOAS_AGREGADO_VALIDO, na.rm = TRUE),
    sum(base_agregado$TOTAL_PESSOAS_AGREGADO_INDICADOR[base_agregado$FLAG_TOTAL_PESSOAS_AGREGADO_VALIDO], na.rm = TRUE),
    sum(base_agregado$FLAG_TODAS_PESSOAS_LISTADAS, na.rm = TRUE),
    sum(base_agregado$FLAG_LISTAGEM_INCOMPLETA, na.rm = TRUE),
    sum(base_agregado$FLAG_TOTAL_PESSOAS_AGRICULTURA_VALIDO, na.rm = TRUE),
    sum(base_agregado$FLAG_TOTAL_AGRICULTURA_SEXO_CONSISTENTE, na.rm = TRUE),
    sum(base_agregado$FLAG_TOTAL_AGRICULTURA_MAIOR_QUE_AGREGADO, na.rm = TRUE),
    nrow(anomalias_agregado)
  ),
  stringsAsFactors = FALSE
) |>
  dplyr::mutate(
    percentual_sobre_base = safe_div(.data$valor, nrow(base_agregado), 100),
    tipo_resultado = "Diagnóstico preliminar"
  ) |>
  corrigir_inf_nan_39()

# ============================================================
# 10. Salvar produtos
# ============================================================

pasta_ind_agregado <- if (exists("pastas_indicadores", inherits = TRUE) && "indicadores_agregado" %in% names(pastas_indicadores)) {
  criar_pasta(pastas_indicadores$indicadores_agregado)
} else {
  criar_pasta(file.path(pasta_raiz, "output_indicadores_preliminares_rgph4", "indicadores_agregado"))
}

pasta_graficos <- criar_pasta(pastas_indicadores$graficos)

produtos_agregado <- list(
  base_agregado = base_agregado,
  variaveis_agregado_detectadas = variaveis_agregado_detectadas,
  diagnostico_base_agregado = diagnostico_base_agregado,
  indicadores_agregado_pais = indicadores_agregado_pais,
  indicadores_agregado_regiao = indicadores_agregado_regiao,
  indicadores_agregado_setor = indicadores_agregado_setor,
  indicadores_agregado_dr = indicadores_agregado_dr,
  indicadores_agregado_meio = indicadores_agregado_meio,
  indicadores_agregado_regiao_meio = indicadores_agregado_regiao_meio,
  indicadores_agregado_consolidados = indicadores_agregado_consolidados,
  dist_internet_fixa_pais = dist_internet_fixa_pais,
  dist_uso_internet_3m_pais = dist_uso_internet_3m_pais,
  dist_tamanho_agregado_pais = dist_tamanho_agregado_pais,
  dist_tamanho_agregado_regiao = dist_tamanho_agregado_regiao,
  dist_listagem_pessoas_pais = dist_listagem_pessoas_pais,
  atividades_agro_pais = atividades_agro_pais,
  atividades_agro_regiao = atividades_agro_regiao,
  atividades_agro_meio = atividades_agro_meio,
  anomalias_agregado = anomalias_agregado
)

arquivo_produtos_39_rds <- file.path(pasta_ind_agregado, paste0("produtos_indicadores_agregado_", id_execucao_indicadores, ".rds"))
arquivo_produtos_39_atual_rds <- file.path(pasta_ind_agregado, "produtos_indicadores_agregado_atual.rds")
arquivo_base_39_rds <- file.path(pasta_ind_agregado, paste0("base_agregado_", id_execucao_indicadores, ".rds"))
arquivo_base_39_atual_rds <- file.path(pasta_ind_agregado, "base_agregado_atual.rds")

salvar_rds_seguro(produtos_agregado, arquivo_produtos_39_rds)
salvar_rds_seguro(produtos_agregado, arquivo_produtos_39_atual_rds)
salvar_rds_seguro(base_agregado, arquivo_base_39_rds)
salvar_rds_seguro(base_agregado, arquivo_base_39_atual_rds)

tabelas_csv <- list(
  variaveis_agregado_detectadas = variaveis_agregado_detectadas,
  diagnostico_base_agregado = diagnostico_base_agregado,
  indicadores_agregado_pais = indicadores_agregado_pais,
  indicadores_agregado_regiao = indicadores_agregado_regiao,
  indicadores_agregado_setor = indicadores_agregado_setor,
  indicadores_agregado_dr = indicadores_agregado_dr,
  indicadores_agregado_meio = indicadores_agregado_meio,
  indicadores_agregado_regiao_meio = indicadores_agregado_regiao_meio,
  indicadores_agregado_consolidados = indicadores_agregado_consolidados,
  dist_internet_fixa_pais = dist_internet_fixa_pais,
  dist_uso_internet_3m_pais = dist_uso_internet_3m_pais,
  dist_tamanho_agregado_pais = dist_tamanho_agregado_pais,
  dist_tamanho_agregado_regiao = dist_tamanho_agregado_regiao,
  dist_listagem_pessoas_pais = dist_listagem_pessoas_pais,
  atividades_agro_pais = atividades_agro_pais,
  atividades_agro_regiao = atividades_agro_regiao,
  atividades_agro_meio = atividades_agro_meio,
  anomalias_agregado = anomalias_agregado
)

arquivos_csv_gerados <- list()
for (nm in names(tabelas_csv)) {
  arq <- file.path(pasta_ind_agregado, paste0(nm, "_", id_execucao_indicadores, ".csv"))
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
# 11. Gráficos básicos
# ============================================================

arquivos_graficos <- data.frame(grafico = character(), arquivo = character(), status = character(), stringsAsFactors = FALSE)

registrar_grafico <- function(nome_grafico, arquivo, status) {
  data.frame(grafico = nome_grafico, arquivo = arquivo, status = status, stringsAsFactors = FALSE)
}

if (usar_ggplot2) {
  grafico_internet_regiao <- file.path(pasta_graficos, paste0("grafico_uso_internet_3m_regiao_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- indicadores_agregado_regiao |>
      dplyr::filter(!is.na(.data$prop_agregados_com_uso_internet_3m)) |>
      dplyr::mutate(COD_REGIAO_PLOT = stats::reorder(as.character(.data$COD_REGIAO_INDICADOR), .data$prop_agregados_com_uso_internet_3m))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$COD_REGIAO_PLOT, y = .data$prop_agregados_com_uso_internet_3m)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Agregados com uso de Internet nos últimos 3 meses por região - preliminar", x = "Região", y = "Percentual (%)") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_internet_regiao, p, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Uso de Internet 3 meses por região", grafico_internet_regiao, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Uso de Internet 3 meses por região", grafico_internet_regiao, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Uso de Internet 3 meses por região", grafico_internet_regiao, paste("erro:", conditionMessage(e))))
  })

  grafico_atividades_agro <- file.path(pasta_graficos, paste0("grafico_atividades_agro_pais_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- atividades_agro_pais |>
      dplyr::filter(!is.na(.data$percentual)) |>
      dplyr::mutate(ATIVIDADE_PLOT = stats::reorder(as.character(.data$atividade), .data$percentual))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$ATIVIDADE_PLOT, y = .data$percentual)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Atividades agropecuárias/pesca/caça declaradas pelos agregados - preliminar", x = NULL, y = "Percentual de agregados (%)") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_atividades_agro, p, width = 9, height = 6, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Atividades agropecuárias/pesca/caça", grafico_atividades_agro, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Atividades agropecuárias/pesca/caça", grafico_atividades_agro, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Atividades agropecuárias/pesca/caça", grafico_atividades_agro, paste("erro:", conditionMessage(e))))
  })

  grafico_tamanho_agregado <- file.path(pasta_graficos, paste0("grafico_tamanho_agregado_pais_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- dist_tamanho_agregado_pais |>
      dplyr::filter(!is.na(.data$CATEGORIA)) |>
      dplyr::mutate(CATEGORIA_PLOT = factor(
        .data$CATEGORIA,
        levels = c("1 pessoa", "2-3 pessoas", "4-5 pessoas", "6-9 pessoas", "10 pessoas ou mais", "Não informado/inválido")
      ))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$CATEGORIA_PLOT, y = .data$frequencia)) +
        ggplot2::geom_col() +
        ggplot2::labs(title = "Distribuição dos agregados por tamanho - preliminar", x = "Tamanho do agregado", y = "Agregados") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_tamanho_agregado, p, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Tamanho do agregado", grafico_tamanho_agregado, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Tamanho do agregado", grafico_tamanho_agregado, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Tamanho do agregado", grafico_tamanho_agregado, paste("erro:", conditionMessage(e))))
  })

  grafico_listagem <- file.path(pasta_graficos, paste0("grafico_listagem_pessoas_agregado_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- dist_listagem_pessoas_pais |>
      dplyr::filter(!is.na(.data$CATEGORIA)) |>
      dplyr::mutate(CATEGORIA_PLOT = stats::reorder(as.character(.data$CATEGORIA), .data$frequencia))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$CATEGORIA_PLOT, y = .data$frequencia)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Completude da listagem de pessoas no agregado - preliminar", x = NULL, y = "Agregados") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_listagem, p, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Completude da listagem de pessoas", grafico_listagem, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Completude da listagem de pessoas", grafico_listagem, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Completude da listagem de pessoas", grafico_listagem, paste("erro:", conditionMessage(e))))
  })
} else {
  arquivos_graficos <- data.frame(
    grafico = c(
      "Uso de Internet 3 meses por região",
      "Atividades agropecuárias/pesca/caça",
      "Tamanho do agregado",
      "Completude da listagem de pessoas"
    ),
    arquivo = NA_character_,
    status = "não gerado: pacote ggplot2 ausente",
    stringsAsFactors = FALSE
  )
}

salvar_csv_seguro(
  arquivos_graficos,
  file.path(pasta_ind_agregado, paste0("graficos_indicadores_agregado_", id_execucao_indicadores, ".csv"))
)

# ============================================================
# 12. Relatório HTML
# ============================================================

formatar_indicadores_chave_39 <- function(df_pais) {
  campos <- c(
    "agregados",
    "agregados_com_internet_fixa",
    "prop_agregados_com_internet_fixa",
    "agregados_com_uso_internet_3m",
    "prop_agregados_com_uso_internet_3m",
    "agregados_com_atividade_agro_pesca_caca",
    "prop_agregados_com_atividade_agro_pesca_caca",
    "total_pessoas_declaradas",
    "tamanho_medio_agregado",
    "tamanho_mediano_agregado",
    "agregados_com_todas_pessoas_listadas",
    "prop_agregados_com_todas_pessoas_listadas",
    "agregados_com_listagem_incompleta",
    "prop_agregados_com_listagem_incompleta",
    "pessoas_agricultura_total",
    "prop_mulheres_entre_pessoas_agricultura"
  )

  rotulos <- c(
    "Agregados familiares",
    "Agregados com conexão fixa à Internet",
    "Agregados com conexão fixa à Internet (%)",
    "Agregados com uso de Internet nos últimos 3 meses",
    "Agregados com uso de Internet nos últimos 3 meses (%)",
    "Agregados com atividade agropecuária/pesca/caça",
    "Agregados com atividade agropecuária/pesca/caça (%)",
    "Total de pessoas declaradas em AFH001",
    "Tamanho médio do agregado",
    "Tamanho mediano do agregado",
    "Agregados com todas as pessoas listadas",
    "Agregados com todas as pessoas listadas (%)",
    "Agregados com listagem incompleta",
    "Agregados com listagem incompleta (%)",
    "Pessoas declaradas na agricultura",
    "Mulheres entre pessoas declaradas na agricultura (%)"
  )

  valores <- vapply(campos, function(campo) {
    if (campo %in% names(df_pais)) as.numeric(df_pais[[campo]][1]) else NA_real_
  }, numeric(1))

  data.frame(indicador = rotulos, valor = round(valores, 3), stringsAsFactors = FALSE)
}

indicadores_chave_39 <- formatar_indicadores_chave_39(indicadores_agregado_pais)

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

corpo_relatorio_39 <- paste0(
  "<h1>RGPH4 - Indicadores preliminares do agregado familiar</h1>",
  "<p><strong>ID da execução:</strong> <span class='mono'>", esc_html(id_execucao_indicadores), "</span></p>",
  "<p><strong>Data/hora:</strong> ", esc_html(format(Sys.time(), "%Y-%m-%d %H:%M:%S")), "</p>",
  "<div class='nota'><strong>Aviso metodológico:</strong> Indicadores preliminares, internos e não oficiais. Este relatório trata apenas o módulo de agregado familiar. Emigração internacional e mortalidade são tratados separadamente nos scripts 38 e 37.</div>",
  "<h2>1. Indicadores-chave - país</h2>", criar_tabela_html(indicadores_chave_39),
  "<h2>2. Diagnóstico da base de agregado</h2>", criar_tabela_html(diagnostico_base_agregado),
  "<h2>3. Variáveis de agregado detectadas</h2>", criar_tabela_html(variaveis_agregado_detectadas),
  "<h2>4. Indicadores por região</h2>", criar_tabela_html(indicadores_agregado_regiao),
  "<h2>5. Indicadores por meio urbano/rural</h2>", criar_tabela_html(indicadores_agregado_meio),
  "<h2>6. Uso de Internet no agregado</h2>", criar_tabela_html(dplyr::bind_rows(dist_internet_fixa_pais, dist_uso_internet_3m_pais)),
  "<h2>7. Distribuição por tamanho do agregado</h2>", criar_tabela_html(dist_tamanho_agregado_pais),
  "<h2>8. Completude da listagem de pessoas</h2>", criar_tabela_html(dist_listagem_pessoas_pais),
  "<h2>9. Atividades agropecuárias, pesca e caça</h2>", criar_tabela_html(atividades_agro_pais),
  "<h2>10. Lista preliminar de anomalias</h2>", criar_tabela_html(utils::head(anomalias_agregado, 200)),
  "<h2>11. Gráficos exploratórios</h2>", html_graficos,
  "<h2>12. Arquivos gerados</h2>", criar_tabela_html(dplyr::bind_rows(
    data.frame(produto = "produtos_indicadores_agregado_rds", tipo = "rds", arquivo = arquivo_produtos_39_rds, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE),
    arquivos_csv_gerados,
    data.frame(produto = arquivos_graficos$grafico, tipo = "png", arquivo = arquivos_graficos$arquivo, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE)
  )),
  "<div class='rodape'>Relatório gerado automaticamente pelo script 39_calcular_indicadores_agregado_familiar.R.</div>"
)

arquivo_relatorio_39 <- file.path(pasta_ind_agregado, paste0("relatorio_indicadores_agregado_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Indicadores preliminares do agregado familiar", corpo_relatorio_39, arquivo_relatorio_39)

arquivo_relatorio_39_relatorios <- file.path(pastas_indicadores$relatorios, paste0("relatorio_indicadores_agregado_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Indicadores preliminares do agregado familiar", corpo_relatorio_39, arquivo_relatorio_39_relatorios)

# ============================================================
# 13. Resumo final
# ============================================================

fim_script_39 <- Sys.time()
duracao_script_39 <- difftime(fim_script_39, inicio_script_39, units = "secs")

resumo_execucao_script_39 <- data.frame(
  id_execucao_indicadores = id_execucao_indicadores,
  script = "39_calcular_indicadores_agregado_familiar.R",
  inicio = format(inicio_script_39, "%Y-%m-%d %H:%M:%S"),
  fim = format(fim_script_39, "%Y-%m-%d %H:%M:%S"),
  duracao_segundos = as.numeric(duracao_script_39),
  registros_agregado = nrow(base_agregado),
  agregados = indicadores_agregado_pais$agregados[1],
  agregados_com_internet_fixa = indicadores_agregado_pais$agregados_com_internet_fixa[1],
  agregados_com_uso_internet_3m = indicadores_agregado_pais$agregados_com_uso_internet_3m[1],
  agregados_com_atividade_agro_pesca_caca = indicadores_agregado_pais$agregados_com_atividade_agro_pesca_caca[1],
  total_pessoas_declaradas = indicadores_agregado_pais$total_pessoas_declaradas[1],
  tamanho_medio_agregado = indicadores_agregado_pais$tamanho_medio_agregado[1],
  agregados_com_listagem_incompleta = indicadores_agregado_pais$agregados_com_listagem_incompleta[1],
  arquivo_produtos_rds = arquivo_produtos_39_rds,
  relatorio_html = arquivo_relatorio_39,
  stringsAsFactors = FALSE
)

salvar_csv_seguro(resumo_execucao_script_39, file.path(pasta_ind_agregado, paste0("resumo_execucao_script_39_", id_execucao_indicadores, ".csv")))
salvar_rds_seguro(resumo_execucao_script_39, file.path(pasta_ind_agregado, paste0("resumo_execucao_script_39_", id_execucao_indicadores, ".rds")))

cat("\nIndicadores preliminares do agregado familiar calculados.\n")
cat("Registros na base de agregado:", nrow(base_agregado), "\n")
cat("Agregados familiares:", indicadores_agregado_pais$agregados[1], "\n")
cat("Agregados com conexão fixa à Internet:", indicadores_agregado_pais$agregados_com_internet_fixa[1], "\n")
cat("Agregados com uso de Internet nos últimos 3 meses:", indicadores_agregado_pais$agregados_com_uso_internet_3m[1], "\n")
cat("Agregados com atividade agropecuária/pesca/caça:", indicadores_agregado_pais$agregados_com_atividade_agro_pesca_caca[1], "\n")
cat("Total de pessoas declaradas em AFH001:", indicadores_agregado_pais$total_pessoas_declaradas[1], "\n")
cat("Tamanho médio do agregado:", round(indicadores_agregado_pais$tamanho_medio_agregado[1], 2), "\n")
cat("Agregados com listagem incompleta:", indicadores_agregado_pais$agregados_com_listagem_incompleta[1], "\n")
cat("Produtos RDS:", arquivo_produtos_39_rds, "\n")
cat("Relatório HTML:", arquivo_relatorio_39, "\n")
cat("Duração:", round(as.numeric(duracao_script_39), 2), "segundos\n")
cat("============================================================\n")
