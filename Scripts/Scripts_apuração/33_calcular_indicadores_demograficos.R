# -*- coding: UTF-8 -*-
# ============================================================
# RGPH4 - Etapa 3: Indicadores derivados preliminares
# Script 33: Calcular indicadores demográficos preliminares
# Arquivo: 33_calcular_indicadores_demograficos.R
# Versão revisada
# ============================================================
# Objetivo:
# - Carregar a configuração da Etapa 3.
# - Carregar a base individual preparada para indicadores.
# - Padronizar sexo, idade, condição de população e território.
# - Calcular indicadores demográficos preliminares.
# - Gerar RDS, CSV, HTML e gráficos básicos.
# ============================================================

options(stringsAsFactors = FALSE, scipen = 999, encoding = "UTF-8", warn = 1)

inicio_script_33 <- Sys.time()

cat("============================================================\n")
cat("RGPH4 - Etapa 3: Script 33 - Indicadores demográficos\n")
cat("Início:", format(inicio_script_33, "%Y-%m-%d %H:%M:%S"), "\n")
cat("============================================================\n\n")

# ============================================================
# 1. Carregar configuração do script 31
# ============================================================

normalizar_caminho_local <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)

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
    stop("O script 31_configuracao_indicadores_preliminares.R não foi encontrado. Execute primeiro o script 31.", call. = FALSE)
  }
  cat("Carregando configuração pelo script 31:\n", script_31, "\n\n")
  source(script_31, encoding = "UTF-8")
}

pasta_scripts_indicadores_recomendada <- criar_pasta(file.path(pasta_raiz, "Scripts", "scripts_indicadores_preliminares_rgph4"))
if (!exists("pasta_scripts", inherits = TRUE) || basename(pasta_scripts) != "scripts_indicadores_preliminares_rgph4") {
  pasta_scripts <- pasta_scripts_indicadores_recomendada
}

# ============================================================
# 2. Pacotes necessários
# ============================================================

pacotes_obrigatorios_33 <- c("dplyr", "readr", "stringr", "tidyr")
pacotes_ausentes_33 <- pacotes_obrigatorios_33[!vapply(pacotes_obrigatorios_33, requireNamespace, logical(1), quietly = TRUE)]

if (length(pacotes_ausentes_33) > 0) {
  stop(
    "Pacotes obrigatórios ausentes para o script 33: ", paste(pacotes_ausentes_33, collapse = ", "),
    ". Instale com install.packages(c(", paste(sprintf('"%s"', pacotes_ausentes_33), collapse = ", "), ")).",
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

remover_acentos_33 <- function(x) {
  x <- as.character(x)
  y <- suppressWarnings(iconv(x, from = "", to = "ASCII//TRANSLIT"))
  y[is.na(y)] <- x[is.na(y)]
  y
}

normalizar_categoria_33 <- function(x) {
  x <- as.character(x)
  x <- remover_acentos_33(x)
  x <- toupper(trimws(x))
  x <- gsub("\\s+", "_", x)
  x <- gsub("[^A-Z0-9_]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x[x == "" | is.na(x)] <- NA_character_
  x
}

valor_vazio_33 <- function(x) is.na(x) | trimws(as.character(x)) == ""

como_numero_33 <- function(x) {
  if (is.numeric(x)) return(x)
  x <- as.character(x)
  x <- gsub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

safe_div <- function(num, den, mult = 1) {
  num <- as.numeric(num)
  den <- as.numeric(den)
  ifelse(!is.na(den) & den > 0, (num / den) * mult, NA_real_)
}

coalesce_colunas_33 <- function(df, candidatas, padrao = NA_character_) {
  candidatas <- candidatas[candidatas %in% names(df)]
  if (length(candidatas) == 0) return(rep(padrao, nrow(df)))
  
  x <- as.character(df[[candidatas[1]]])
  if (length(candidatas) > 1) {
    for (col in candidatas[-1]) {
      vazio <- valor_vazio_33(x)
      x[vazio] <- as.character(df[[col]][vazio])
    }
  }
  x[valor_vazio_33(x)] <- NA_character_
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

# ============================================================
# 4. Carregar bases analíticas e extrair indivíduos
# ============================================================

carregar_bases_indicadores <- function() {
  if (exists("bases_indicadores", inherits = TRUE)) {
    obj <- get("bases_indicadores", inherits = TRUE)
    if (is.list(obj)) return(obj)
  }
  
  if (exists("bases_analiticas_indicadores", inherits = TRUE)) {
    obj <- get("bases_analiticas_indicadores", inherits = TRUE)
    if (is.list(obj)) return(obj)
  }
  
  candidatos <- c(
    file.path(pastas_indicadores$bases_analiticas, "bases_indicadores_atual.rds"),
    file.path(pastas_indicadores$bases_analiticas, "bases_analiticas_indicadores_atual.rds"),
    localizar_arquivo_mais_recente(pastas_indicadores$bases_analiticas, "^(bases_indicadores|bases_analiticas_indicadores).*\\.rds$")
  )
  
  arquivo <- mais_recente(candidatos)
  if (is.na(arquivo) || !file.exists(arquivo)) {
    stop(
      "Não foi possível localizar as bases analíticas para indicadores. ",
      "Execute antes o script 32_preparar_bases_analiticas_indicadores.R.",
      call. = FALSE
    )
  }
  
  cat("Carregando bases analíticas de indicadores:\n", arquivo, "\n\n")
  obj <- readRDS(arquivo)
  if (!is.list(obj)) stop("O arquivo de bases analíticas não contém uma lista de bases: ", arquivo, call. = FALSE)
  obj
}

extrair_base_individuos <- function(bases) {
  candidatos <- c("individuo", "individuos", "base_individuos_indicadores", "base_individuo_indicadores", "pessoas", "pessoa")
  nome <- candidatos[candidatos %in% names(bases)][1]
  
  if (!is.na(nome) && length(nome) > 0) {
    return(as.data.frame(bases[[nome]], stringsAsFactors = FALSE))
  }
  
  for (nm in names(bases)) {
    obj <- bases[[nm]]
    if (is.data.frame(obj)) {
      cols <- names(obj)
      if (any(c("INA000", "ID_INDIVIDUO_PAD", "ID_INDIVIDUO", "ID_PRINCIPAL_MODULO_PAD") %in% cols)) {
        return(as.data.frame(obj, stringsAsFactors = FALSE))
      }
    }
  }
  
  data.frame()
}

bases_indicadores_demograficos <- carregar_bases_indicadores()
individuo <- extrair_base_individuos(bases_indicadores_demograficos)

if (nrow(individuo) == 0) {
  stop("A base de indivíduos não foi encontrada ou está vazia. O script 33 precisa da base de indivíduos preparada no script 32.", call. = FALSE)
}

# ============================================================
# 5. Padronização demográfica
# ============================================================

candidatas_id_individuo <- c("ID_INDIVIDUO_INDICADOR", "ID_INDIVIDUO_PAD", "INA000", "ID_INDIVIDUO", "ID_PRINCIPAL_MODULO_PAD")
candidatas_id_agregado <- c("ID_AGREGADO_INDICADOR", "ID_AGREGADO_PAD", "AFA000", "ID_AGREGADO")
candidatas_sexo <- c("SEXO_INDICADOR", "SEXO_PAD", "IND003", "SEXO", "P02_SEXO")
candidatas_idade <- c("IDADE_INDICADOR", "IDADE_INDICADORES", "IDADE_BASE_PAD", "IDADE_CALCULADA", "IDADE_POR_DATA_PLAUSIBILIDADE", "IDADE_PLAUSIBILIDADE", "IDADE", "IND0082", "IND0081")
candidatas_condicao_pop <- c("CONDICAO_POPULACAO_INDICADOR", "CONDICAO_RESIDENCIA_INDICADOR", "CLASSIFICACAO_RESIDENCIA_INDICADOR", "ESTATUTO_RESIDENCIA_INDICADOR", "TIPO_POPULACAO", "TIPO_RESIDENTE", "SITUACAO_RESIDENCIA")
candidatas_residencia <- c("RESIDENCIA_INDICADOR", "RESIDENCIA_PAD", "ESTATUTO_RESIDENCIA", "IND005", "RESIDENCIA")
candidatas_presenca <- c("PRESENCA_NOITE_INDICADOR", "PRESENCA_NOITE_PAD", "PRESENCA_NOITE", "IND006")

candidatas_geo <- list(
  COD_REGIAO_INDICADOR = c("COD_REGIAO_INDICADOR", "COD_REGIAO_PAD", "COD_REGIAO", "COD_REGIAO_1", "REGIAO"),
  COD_SETOR_INDICADOR = c("COD_SETOR_INDICADOR", "COD_SETOR_PAD", "COD_SETOR", "COD_SETOR_1", "SETOR"),
  COD_DR_INDICADOR = c("COD_DR_INDICADOR", "COD_DR_PAD", "COD_DR", "COD_DR_1", "DR"),
  MEIO_INDICADOR = c("MEIO_INDICADOR", "MEIO_PAD", "URBANO_RURAL", "MEIO", "MILIEU")
)

recodificar_sexo <- function(x) {
  y <- normalizar_categoria_33(x)
  dplyr::case_when(
    y %in% c("1", "M", "MASC", "MASCULINO", "HOMEM", "H") ~ "Masculino",
    y %in% c("2", "F", "FEM", "FEMININO", "MULHER") ~ "Feminino",
    is.na(y) ~ "Não informado",
    TRUE ~ "Outro/ignorado"
  )
}

recodificar_condicao_existente <- function(x) {
  y <- normalizar_categoria_33(x)
  dplyr::case_when(
    y %in% c("RESIDENTE_PRESENTE", "PRESENTE", "RP", "1_RESIDENTE_PRESENTE", "1") ~ "Residente presente",
    y %in% c("RESIDENTE_AUSENTE", "AUSENTE", "RA", "2_RESIDENTE_AUSENTE", "2") ~ "Residente ausente",
    y %in% c("VISITANTE", "NAO_RESIDENTE", "NAO_RESIDENTE_VISITANTE", "V", "3_VISITANTE", "3") ~ "Visitante",
    y %in% c("RESIDENTE", "RESIDENTE_HABITUAL", "HABITUAL", "RESIDENTE_PRESENCA_NAO_INFORMADA") ~ "Residente - presença não informada",
    is.na(y) ~ NA_character_,
    TRUE ~ NA_character_
  )
}

recodificar_condicao_populacao <- function(cond_existente, residencia, presenca) {
  cond <- recodificar_condicao_existente(cond_existente)
  resid <- normalizar_categoria_33(residencia)
  pres <- normalizar_categoria_33(presenca)
  
  residente_habitual <- resid %in% c("1", "SIM", "S", "RESIDENTE", "RESIDENTE_HABITUAL", "HABITUAL", "MORA_HABITUALMENTE", "VIVE_HABITUALMENTE")
  visitante <- resid %in% c("2", "3", "NAO", "N", "VISITANTE", "NAO_RESIDENTE", "NAO_MORA_HABITUALMENTE", "PRESENTE_NAO_RESIDENTE")
  passou_noite <- pres %in% c("1", "SIM", "S", "PRESENTE", "PASSOU", "PASSOU_A_NOITE", "DORMIU")
  nao_passou_noite <- pres %in% c("2", "NAO", "N", "AUSENTE", "NAO_PASSOU", "NAO_DORMIU")
  
  derivada <- dplyr::case_when(
    residente_habitual & passou_noite ~ "Residente presente",
    residente_habitual & nao_passou_noite ~ "Residente ausente",
    residente_habitual ~ "Residente - presença não informada",
    visitante ~ "Visitante",
    TRUE ~ NA_character_
  )
  
  dplyr::coalesce(cond, derivada, "Não classificado")
}

criar_grupos_etarios_33 <- function(idade) {
  idade <- como_numero_33(idade)
  rotulos_quinquenais <- c(paste0(sprintf("%02d", seq(0, 95, by = 5)), "-", sprintf("%02d", seq(4, 99, by = 5))), "100+")
  rotulos_decenais <- c(paste0(sprintf("%02d", seq(0, 90, by = 10)), "-", sprintf("%02d", seq(9, 99, by = 10))), "100+")
  
  data.frame(
    GRUPO_IDADE_QUINQUENAL = cut(idade, breaks = c(seq(0, 100, by = 5), Inf), labels = rotulos_quinquenais, right = FALSE, include.lowest = TRUE),
    GRUPO_IDADE_DECENAL = cut(idade, breaks = c(seq(0, 100, by = 10), Inf), labels = rotulos_decenais, right = FALSE, include.lowest = TRUE),
    GRUPO_IDADE_SINTETICO = cut(idade, breaks = c(0, 5, 15, 25, 60, 65, Inf), labels = c("0-4", "5-14", "15-24", "25-59", "60-64", "65+"), right = FALSE, include.lowest = TRUE)
  )
}

base_individuos_demografia <- individuo
base_individuos_demografia$ID_INDIVIDUO_INDICADOR <- coalesce_colunas_33(base_individuos_demografia, candidatas_id_individuo)
base_individuos_demografia$ID_AGREGADO_INDICADOR <- coalesce_colunas_33(base_individuos_demografia, candidatas_id_agregado)
base_individuos_demografia$SEXO_INDICADOR <- recodificar_sexo(coalesce_colunas_33(base_individuos_demografia, candidatas_sexo))
base_individuos_demografia$IDADE_INDICADOR <- como_numero_33(coalesce_colunas_33(base_individuos_demografia, candidatas_idade))
base_individuos_demografia$CONDICAO_POPULACAO_INDICADOR <- recodificar_condicao_populacao(
  cond_existente = coalesce_colunas_33(base_individuos_demografia, candidatas_condicao_pop),
  residencia = coalesce_colunas_33(base_individuos_demografia, candidatas_residencia),
  presenca = coalesce_colunas_33(base_individuos_demografia, candidatas_presenca)
)

for (nova_col in names(candidatas_geo)) {
  base_individuos_demografia[[nova_col]] <- coalesce_colunas_33(base_individuos_demografia, candidatas_geo[[nova_col]], "Não informado")
  base_individuos_demografia[[nova_col]][valor_vazio_33(base_individuos_demografia[[nova_col]])] <- "Não informado"
}

grupos <- criar_grupos_etarios_33(base_individuos_demografia$IDADE_INDICADOR)
base_individuos_demografia$GRUPO_IDADE_QUINQUENAL <- grupos$GRUPO_IDADE_QUINQUENAL
base_individuos_demografia$GRUPO_IDADE_DECENAL <- grupos$GRUPO_IDADE_DECENAL
base_individuos_demografia$GRUPO_IDADE_SINTETICO <- grupos$GRUPO_IDADE_SINTETICO

idade <- base_individuos_demografia$IDADE_INDICADOR
base_individuos_demografia$FLAG_IDADE_VALIDA <- !is.na(idade) & idade >= 0 & idade <= 130
base_individuos_demografia$FLAG_IDADE_AUSENTE_OU_INVALIDA <- !base_individuos_demografia$FLAG_IDADE_VALIDA
base_individuos_demografia$FLAG_0_4 <- !is.na(idade) & idade >= 0 & idade <= 4
base_individuos_demografia$FLAG_0_14 <- !is.na(idade) & idade >= 0 & idade <= 14
base_individuos_demografia$FLAG_5_14 <- !is.na(idade) & idade >= 5 & idade <= 14
base_individuos_demografia$FLAG_15_24 <- !is.na(idade) & idade >= 15 & idade <= 24
base_individuos_demografia$FLAG_15_64 <- !is.na(idade) & idade >= 15 & idade <= 64
base_individuos_demografia$FLAG_25_59 <- !is.na(idade) & idade >= 25 & idade <= 59
base_individuos_demografia$FLAG_60_MAIS <- !is.na(idade) & idade >= 60
base_individuos_demografia$FLAG_65_MAIS <- !is.na(idade) & idade >= 65
base_individuos_demografia$FLAG_RESIDENTE <- base_individuos_demografia$CONDICAO_POPULACAO_INDICADOR %in% c("Residente presente", "Residente ausente", "Residente - presença não informada")
base_individuos_demografia$FLAG_RESIDENTE_PRESENTE <- base_individuos_demografia$CONDICAO_POPULACAO_INDICADOR == "Residente presente"
base_individuos_demografia$FLAG_RESIDENTE_AUSENTE <- base_individuos_demografia$CONDICAO_POPULACAO_INDICADOR == "Residente ausente"
base_individuos_demografia$FLAG_VISITANTE <- base_individuos_demografia$CONDICAO_POPULACAO_INDICADOR == "Visitante"

# ============================================================
# 6. Indicadores demográficos
# ============================================================

calcular_metricas_demograficas <- function(df, grupo_cols = NULL, nivel = "País") {
  grupo_cols <- grupo_cols[grupo_cols %in% names(df)]
  
  expr_summarise <- function(data) {
    data |>
      dplyr::summarise(
        pessoas_total_base = dplyr::n(),
        populacao_residente_total = sum(.data$FLAG_RESIDENTE, na.rm = TRUE),
        populacao_residente_presente = sum(.data$FLAG_RESIDENTE_PRESENTE, na.rm = TRUE),
        populacao_residente_ausente = sum(.data$FLAG_RESIDENTE_AUSENTE, na.rm = TRUE),
        visitantes = sum(.data$FLAG_VISITANTE, na.rm = TRUE),
        nao_classificados = sum(.data$CONDICAO_POPULACAO_INDICADOR == "Não classificado", na.rm = TRUE),
        homens_residentes = sum(.data$FLAG_RESIDENTE & .data$SEXO_INDICADOR == "Masculino", na.rm = TRUE),
        mulheres_residentes = sum(.data$FLAG_RESIDENTE & .data$SEXO_INDICADOR == "Feminino", na.rm = TRUE),
        sexo_nao_informado_residentes = sum(.data$FLAG_RESIDENTE & .data$SEXO_INDICADOR %in% c("Não informado", "Outro/ignorado"), na.rm = TRUE),
        idade_valida_residentes = sum(.data$FLAG_RESIDENTE & .data$FLAG_IDADE_VALIDA, na.rm = TRUE),
        idade_ausente_ou_invalida_residentes = sum(.data$FLAG_RESIDENTE & .data$FLAG_IDADE_AUSENTE_OU_INVALIDA, na.rm = TRUE),
        pop_0_4 = sum(.data$FLAG_RESIDENTE & .data$FLAG_0_4, na.rm = TRUE),
        pop_0_14 = sum(.data$FLAG_RESIDENTE & .data$FLAG_0_14, na.rm = TRUE),
        pop_5_14 = sum(.data$FLAG_RESIDENTE & .data$FLAG_5_14, na.rm = TRUE),
        pop_15_24 = sum(.data$FLAG_RESIDENTE & .data$FLAG_15_24, na.rm = TRUE),
        pop_15_64 = sum(.data$FLAG_RESIDENTE & .data$FLAG_15_64, na.rm = TRUE),
        pop_25_59 = sum(.data$FLAG_RESIDENTE & .data$FLAG_25_59, na.rm = TRUE),
        pop_60_mais = sum(.data$FLAG_RESIDENTE & .data$FLAG_60_MAIS, na.rm = TRUE),
        pop_65_mais = sum(.data$FLAG_RESIDENTE & .data$FLAG_65_MAIS, na.rm = TRUE),
        idade_media_residentes = mean(.data$IDADE_INDICADOR[.data$FLAG_RESIDENTE & .data$FLAG_IDADE_VALIDA], na.rm = TRUE),
        idade_mediana_residentes = stats::median(.data$IDADE_INDICADOR[.data$FLAG_RESIDENTE & .data$FLAG_IDADE_VALIDA], na.rm = TRUE),
        .groups = "drop"
      )
  }
  
  if (length(grupo_cols) == 0) {
    out <- expr_summarise(df) |> dplyr::mutate(nivel_agregacao = nivel, .before = 1)
  } else {
    out <- df |>
      dplyr::group_by(dplyr::across(dplyr::all_of(grupo_cols))) |>
      expr_summarise() |>
      dplyr::mutate(nivel_agregacao = nivel, .before = 1)
  }
  
  out |>
    dplyr::mutate(
      prop_residente_presente = safe_div(.data$populacao_residente_presente, .data$populacao_residente_total, 100),
      prop_residente_ausente = safe_div(.data$populacao_residente_ausente, .data$populacao_residente_total, 100),
      prop_visitantes_sobre_total_base = safe_div(.data$visitantes, .data$pessoas_total_base, 100),
      razao_sexo = safe_div(.data$homens_residentes, .data$mulheres_residentes, 100),
      prop_criancas_0_4 = safe_div(.data$pop_0_4, .data$populacao_residente_total, 100),
      prop_criancas_0_14 = safe_div(.data$pop_0_14, .data$populacao_residente_total, 100),
      prop_jovens_15_24 = safe_div(.data$pop_15_24, .data$populacao_residente_total, 100),
      prop_pia_15_64 = safe_div(.data$pop_15_64, .data$populacao_residente_total, 100),
      prop_idosos_60_mais = safe_div(.data$pop_60_mais, .data$populacao_residente_total, 100),
      prop_idosos_65_mais = safe_div(.data$pop_65_mais, .data$populacao_residente_total, 100),
      indice_envelhecimento_60 = safe_div(.data$pop_60_mais, .data$pop_0_14, 100),
      indice_envelhecimento_65 = safe_div(.data$pop_65_mais, .data$pop_0_14, 100),
      razao_dependencia_total_65 = safe_div(.data$pop_0_14 + .data$pop_65_mais, .data$pop_15_64, 100),
      razao_dependencia_jovem = safe_div(.data$pop_0_14, .data$pop_15_64, 100),
      razao_dependencia_idosa_65 = safe_div(.data$pop_65_mais, .data$pop_15_64, 100),
      prop_idade_ausente_ou_invalida_residentes = safe_div(.data$idade_ausente_ou_invalida_residentes, .data$populacao_residente_total, 100),
      tipo_resultado = "Preliminar - não oficial"
    )
}

calcular_distribuicao <- function(df, grupo_cols = NULL, var, nivel) {
  if (!var %in% names(df)) return(data.frame())
  grupo_cols <- grupo_cols[grupo_cols %in% names(df)]
  
  df_res <- df |>
    dplyr::filter(.data$FLAG_RESIDENTE) |>
    dplyr::mutate(CATEGORIA = as.character(.data[[var]]))
  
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

indicadores_demograficos_pais <- calcular_metricas_demograficas(base_individuos_demografia, NULL, "País")
indicadores_demograficos_regiao <- calcular_metricas_demograficas(base_individuos_demografia, c("COD_REGIAO_INDICADOR"), "Região")
indicadores_demograficos_setor <- calcular_metricas_demograficas(base_individuos_demografia, c("COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR"), "Setor")
indicadores_demograficos_dr <- calcular_metricas_demograficas(base_individuos_demografia, c("COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR", "COD_DR_INDICADOR"), "DR")
indicadores_demograficos_meio <- calcular_metricas_demograficas(base_individuos_demografia, c("MEIO_INDICADOR"), "Meio urbano/rural")
indicadores_demograficos_sexo <- calcular_metricas_demograficas(base_individuos_demografia, c("SEXO_INDICADOR"), "Sexo")

indicadores_demograficos_consolidados <- dplyr::bind_rows(
  indicadores_demograficos_pais,
  indicadores_demograficos_regiao,
  indicadores_demograficos_setor,
  indicadores_demograficos_dr,
  indicadores_demograficos_meio,
  indicadores_demograficos_sexo
)

estrutura_etaria_quinquenal_pais <- calcular_distribuicao(base_individuos_demografia, NULL, "GRUPO_IDADE_QUINQUENAL", "País")
estrutura_etaria_quinquenal_regiao_sexo <- calcular_distribuicao(base_individuos_demografia, c("COD_REGIAO_INDICADOR", "SEXO_INDICADOR"), "GRUPO_IDADE_QUINQUENAL", "Região x sexo")
estrutura_etaria_decenal_pais <- calcular_distribuicao(base_individuos_demografia, NULL, "GRUPO_IDADE_DECENAL", "País")
estrutura_etaria_sintetica_regiao <- calcular_distribuicao(base_individuos_demografia, c("COD_REGIAO_INDICADOR"), "GRUPO_IDADE_SINTETICO", "Região")

distribuicao_condicao_populacao <- base_individuos_demografia |>
  dplyr::count(.data$CONDICAO_POPULACAO_INDICADOR, name = "frequencia") |>
  dplyr::mutate(total = sum(.data$frequencia), percentual = safe_div(.data$frequencia, .data$total, 100), tipo_resultado = "Preliminar - não oficial")

distribuicao_sexo_residentes <- base_individuos_demografia |>
  dplyr::filter(.data$FLAG_RESIDENTE) |>
  dplyr::count(.data$SEXO_INDICADOR, name = "frequencia") |>
  dplyr::mutate(total = sum(.data$frequencia), percentual = safe_div(.data$frequencia, .data$total, 100), tipo_resultado = "Preliminar - não oficial")

piramide_etaria_preliminar <- base_individuos_demografia |>
  dplyr::filter(.data$FLAG_RESIDENTE, .data$SEXO_INDICADOR %in% c("Masculino", "Feminino"), !is.na(.data$GRUPO_IDADE_QUINQUENAL)) |>
  dplyr::mutate(GRUPO_IDADE_QUINQUENAL = as.character(.data$GRUPO_IDADE_QUINQUENAL)) |>
  dplyr::count(.data$GRUPO_IDADE_QUINQUENAL, .data$SEXO_INDICADOR, name = "populacao") |>
  dplyr::mutate(populacao_plot = ifelse(.data$SEXO_INDICADOR == "Masculino", -.data$populacao, .data$populacao), tipo_resultado = "Preliminar - não oficial")

diagnostico_base_demografica <- data.frame(
  indicador = c(
    "Registros na base de indivíduos", "Com ID de indivíduo", "Com ID de agregado", "Residentes classificados",
    "Residentes presentes", "Residentes ausentes", "Visitantes", "Não classificados quanto à condição de população",
    "Residentes com sexo masculino/feminino", "Residentes com sexo não informado/outro", "Residentes com idade válida",
    "Residentes com idade ausente ou inválida", "Com região informada", "Com setor informado", "Com DR informado"
  ),
  valor = c(
    nrow(base_individuos_demografia),
    sum(!valor_vazio_33(base_individuos_demografia$ID_INDIVIDUO_INDICADOR)),
    sum(!valor_vazio_33(base_individuos_demografia$ID_AGREGADO_INDICADOR)),
    sum(base_individuos_demografia$FLAG_RESIDENTE, na.rm = TRUE),
    sum(base_individuos_demografia$FLAG_RESIDENTE_PRESENTE, na.rm = TRUE),
    sum(base_individuos_demografia$FLAG_RESIDENTE_AUSENTE, na.rm = TRUE),
    sum(base_individuos_demografia$FLAG_VISITANTE, na.rm = TRUE),
    sum(base_individuos_demografia$CONDICAO_POPULACAO_INDICADOR == "Não classificado", na.rm = TRUE),
    sum(base_individuos_demografia$FLAG_RESIDENTE & base_individuos_demografia$SEXO_INDICADOR %in% c("Masculino", "Feminino"), na.rm = TRUE),
    sum(base_individuos_demografia$FLAG_RESIDENTE & base_individuos_demografia$SEXO_INDICADOR %in% c("Não informado", "Outro/ignorado"), na.rm = TRUE),
    sum(base_individuos_demografia$FLAG_RESIDENTE & base_individuos_demografia$FLAG_IDADE_VALIDA, na.rm = TRUE),
    sum(base_individuos_demografia$FLAG_RESIDENTE & base_individuos_demografia$FLAG_IDADE_AUSENTE_OU_INVALIDA, na.rm = TRUE),
    sum(base_individuos_demografia$COD_REGIAO_INDICADOR != "Não informado", na.rm = TRUE),
    sum(base_individuos_demografia$COD_SETOR_INDICADOR != "Não informado", na.rm = TRUE),
    sum(base_individuos_demografia$COD_DR_INDICADOR != "Não informado", na.rm = TRUE)
  ),
  stringsAsFactors = FALSE
) |>
  dplyr::mutate(percentual_sobre_base = safe_div(.data$valor, nrow(base_individuos_demografia), 100), tipo_resultado = "Diagnóstico preliminar")

# ============================================================
# 7. Salvar produtos
# ============================================================

produtos_demograficos <- list(
  base_individuos_demografia = base_individuos_demografia,
  diagnostico_base_demografica = diagnostico_base_demografica,
  indicadores_demograficos_pais = indicadores_demograficos_pais,
  indicadores_demograficos_regiao = indicadores_demograficos_regiao,
  indicadores_demograficos_setor = indicadores_demograficos_setor,
  indicadores_demograficos_dr = indicadores_demograficos_dr,
  indicadores_demograficos_meio = indicadores_demograficos_meio,
  indicadores_demograficos_sexo = indicadores_demograficos_sexo,
  indicadores_demograficos_consolidados = indicadores_demograficos_consolidados,
  estrutura_etaria_quinquenal_pais = estrutura_etaria_quinquenal_pais,
  estrutura_etaria_quinquenal_regiao_sexo = estrutura_etaria_quinquenal_regiao_sexo,
  estrutura_etaria_decenal_pais = estrutura_etaria_decenal_pais,
  estrutura_etaria_sintetica_regiao = estrutura_etaria_sintetica_regiao,
  distribuicao_condicao_populacao = distribuicao_condicao_populacao,
  distribuicao_sexo_residentes = distribuicao_sexo_residentes,
  piramide_etaria_preliminar = piramide_etaria_preliminar
)

pasta_ind_dem <- criar_pasta(pastas_indicadores$indicadores_demograficos)
pasta_graficos <- criar_pasta(pastas_indicadores$graficos)

arquivo_produtos_rds <- file.path(pasta_ind_dem, paste0("produtos_indicadores_demograficos_", id_execucao_indicadores, ".rds"))
arquivo_produtos_atual_rds <- file.path(pasta_ind_dem, "produtos_indicadores_demograficos_atual.rds")
arquivo_base_demografia_rds <- file.path(pasta_ind_dem, paste0("base_individuos_demografia_", id_execucao_indicadores, ".rds"))
arquivo_base_demografia_atual_rds <- file.path(pasta_ind_dem, "base_individuos_demografia_atual.rds")

salvar_rds_seguro(produtos_demograficos, arquivo_produtos_rds)
salvar_rds_seguro(produtos_demograficos, arquivo_produtos_atual_rds)
salvar_rds_seguro(base_individuos_demografia, arquivo_base_demografia_rds)
salvar_rds_seguro(base_individuos_demografia, arquivo_base_demografia_atual_rds)

tabelas_csv <- list(
  diagnostico_base_demografica = diagnostico_base_demografica,
  indicadores_demograficos_pais = indicadores_demograficos_pais,
  indicadores_demograficos_regiao = indicadores_demograficos_regiao,
  indicadores_demograficos_setor = indicadores_demograficos_setor,
  indicadores_demograficos_dr = indicadores_demograficos_dr,
  indicadores_demograficos_meio = indicadores_demograficos_meio,
  indicadores_demograficos_sexo = indicadores_demograficos_sexo,
  indicadores_demograficos_consolidados = indicadores_demograficos_consolidados,
  estrutura_etaria_quinquenal_pais = estrutura_etaria_quinquenal_pais,
  estrutura_etaria_quinquenal_regiao_sexo = estrutura_etaria_quinquenal_regiao_sexo,
  estrutura_etaria_decenal_pais = estrutura_etaria_decenal_pais,
  estrutura_etaria_sintetica_regiao = estrutura_etaria_sintetica_regiao,
  distribuicao_condicao_populacao = distribuicao_condicao_populacao,
  distribuicao_sexo_residentes = distribuicao_sexo_residentes,
  piramide_etaria_preliminar = piramide_etaria_preliminar
)

arquivos_csv_gerados <- list()
for (nm in names(tabelas_csv)) {
  arq <- file.path(pasta_ind_dem, paste0(nm, "_", id_execucao_indicadores, ".csv"))
  salvar_csv_seguro(tabelas_csv[[nm]], arq)
  arquivos_csv_gerados[[nm]] <- data.frame(produto = nm, tipo = "csv", arquivo = arq, linhas = nrow(tabelas_csv[[nm]]), colunas = ncol(tabelas_csv[[nm]]), stringsAsFactors = FALSE)
}
arquivos_csv_gerados <- dplyr::bind_rows(arquivos_csv_gerados)

# ============================================================
# 8. Gráficos básicos
# ============================================================

arquivos_graficos <- data.frame(grafico = character(), arquivo = character(), status = character(), stringsAsFactors = FALSE)

if (usar_ggplot2) {
  grafico_condicao <- file.path(pasta_graficos, paste0("grafico_condicao_populacao_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados_cond <- distribuicao_condicao_populacao |>
      dplyr::mutate(CONDICAO_PLOT = reorder(.data$CONDICAO_POPULACAO_INDICADOR, .data$frequencia))
    p1 <- ggplot2::ggplot(dados_cond, ggplot2::aes(x = .data$CONDICAO_PLOT, y = .data$frequencia)) +
      ggplot2::geom_col() + ggplot2::coord_flip() +
      ggplot2::labs(title = "Condição de população - RGPH4 preliminar", x = NULL, y = "Frequência") +
      ggplot2::theme_minimal()
    ggplot2::ggsave(grafico_condicao, p1, width = 9, height = 5, dpi = 120)
    arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, data.frame(grafico = "Condição de população", arquivo = grafico_condicao, status = "gerado", stringsAsFactors = FALSE))
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, data.frame(grafico = "Condição de população", arquivo = grafico_condicao, status = paste("erro:", conditionMessage(e)), stringsAsFactors = FALSE))
  })
  
  grafico_piramide <- file.path(pasta_graficos, paste0("grafico_piramide_etaria_preliminar_", id_execucao_indicadores, ".png"))
  tryCatch({
    if (nrow(piramide_etaria_preliminar) > 0) {
      p2 <- ggplot2::ggplot(piramide_etaria_preliminar, ggplot2::aes(x = .data$GRUPO_IDADE_QUINQUENAL, y = .data$populacao_plot, fill = .data$SEXO_INDICADOR)) +
        ggplot2::geom_col() + ggplot2::coord_flip() +
        ggplot2::labs(title = "Pirâmide etária preliminar - população residente", x = "Grupo etário quinquenal", y = "População", fill = "Sexo") +
        ggplot2::scale_y_continuous(labels = function(x) abs(x)) +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_piramide, p2, width = 9, height = 7, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, data.frame(grafico = "Pirâmide etária preliminar", arquivo = grafico_piramide, status = "gerado", stringsAsFactors = FALSE))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, data.frame(grafico = "Pirâmide etária preliminar", arquivo = grafico_piramide, status = "não gerado: tabela vazia", stringsAsFactors = FALSE))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, data.frame(grafico = "Pirâmide etária preliminar", arquivo = grafico_piramide, status = paste("erro:", conditionMessage(e)), stringsAsFactors = FALSE))
  })
} else {
  arquivos_graficos <- data.frame(
    grafico = c("Condição de população", "Pirâmide etária preliminar"),
    arquivo = NA_character_,
    status = "não gerado: pacote ggplot2 ausente",
    stringsAsFactors = FALSE
  )
}

salvar_csv_seguro(arquivos_graficos, file.path(pasta_ind_dem, paste0("graficos_indicadores_demograficos_", id_execucao_indicadores, ".csv")))

# ============================================================
# 9. Relatório HTML
# ============================================================

formatar_indicadores_chave <- function(df_pais) {
  campos <- c(
    "pessoas_total_base", "populacao_residente_total", "populacao_residente_presente", "populacao_residente_ausente",
    "visitantes", "razao_sexo", "prop_criancas_0_4", "prop_criancas_0_14", "prop_idosos_60_mais",
    "prop_idosos_65_mais", "indice_envelhecimento_60", "indice_envelhecimento_65", "razao_dependencia_total_65",
    "razao_dependencia_jovem", "razao_dependencia_idosa_65", "idade_media_residentes", "idade_mediana_residentes",
    "prop_idade_ausente_ou_invalida_residentes"
  )
  rotulos <- c(
    "Pessoas na base de indivíduos", "População residente preliminar", "Residentes presentes", "Residentes ausentes",
    "Visitantes", "Razão de sexo - residentes", "Proporção de crianças 0-4 (%)", "Proporção de crianças 0-14 (%)",
    "Proporção de idosos 60+ (%)", "Proporção de idosos 65+ (%)", "Índice de envelhecimento 60+ / 0-14",
    "Índice de envelhecimento 65+ / 0-14", "Razão de dependência total - padrão 65+", "Razão de dependência jovem",
    "Razão de dependência idosa 65+", "Idade média - residentes", "Idade mediana - residentes", "Idade ausente ou inválida - residentes (%)"
  )
  valores <- vapply(campos, function(campo) if (campo %in% names(df_pais)) as.numeric(df_pais[[campo]][1]) else NA_real_, numeric(1))
  data.frame(indicador = rotulos, valor = round(valores, 3), stringsAsFactors = FALSE)
}

indicadores_chave_pais <- formatar_indicadores_chave(indicadores_demograficos_pais)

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

corpo_relatorio_33 <- paste0(
  "<h1>RGPH4 - Indicadores demográficos preliminares</h1>",
  "<p><strong>ID da execução:</strong> <span class='mono'>", esc_html(id_execucao_indicadores), "</span></p>",
  "<p><strong>Data/hora:</strong> ", esc_html(format(Sys.time(), "%Y-%m-%d %H:%M:%S")), "</p>",
  "<div class='nota'><strong>Aviso metodológico:</strong> Indicadores preliminares, internos e não oficiais. Os dados ainda não foram editados nem imputados definitivamente.</div>",
  "<h2>1. Indicadores-chave - país</h2>", criar_tabela_html(indicadores_chave_pais),
  "<h2>2. Diagnóstico da base demográfica</h2>", criar_tabela_html(diagnostico_base_demografica),
  "<h2>3. Indicadores por região</h2>", criar_tabela_html(indicadores_demograficos_regiao),
  "<h2>4. Condição de população</h2>", criar_tabela_html(distribuicao_condicao_populacao),
  "<h2>5. Sexo da população residente</h2>", criar_tabela_html(distribuicao_sexo_residentes),
  "<h2>6. Estrutura etária quinquenal - país</h2>", criar_tabela_html(estrutura_etaria_quinquenal_pais),
  "<h2>7. Gráficos exploratórios</h2>", html_graficos,
  "<h2>8. Arquivos gerados</h2>", criar_tabela_html(dplyr::bind_rows(
    data.frame(produto = "produtos_demograficos_rds", tipo = "rds", arquivo = arquivo_produtos_rds, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE),
    arquivos_csv_gerados,
    data.frame(produto = arquivos_graficos$grafico, tipo = "png", arquivo = arquivos_graficos$arquivo, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE)
  )),
  "<div class='rodape'>Relatório gerado automaticamente pelo script 33_calcular_indicadores_demograficos.R.</div>"
)

arquivo_relatorio_33 <- file.path(pasta_ind_dem, paste0("relatorio_indicadores_demograficos_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Indicadores demográficos preliminares", corpo_relatorio_33, arquivo_relatorio_33)

arquivo_relatorio_33_relatorios <- file.path(pastas_indicadores$relatorios, paste0("relatorio_indicadores_demograficos_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Indicadores demográficos preliminares", corpo_relatorio_33, arquivo_relatorio_33_relatorios)

# ============================================================
# 10. Resumo final
# ============================================================

fim_script_33 <- Sys.time()
duracao_script_33 <- difftime(fim_script_33, inicio_script_33, units = "secs")

resumo_execucao_script_33 <- data.frame(
  id_execucao_indicadores = id_execucao_indicadores,
  script = "33_calcular_indicadores_demograficos.R",
  inicio = format(inicio_script_33, "%Y-%m-%d %H:%M:%S"),
  fim = format(fim_script_33, "%Y-%m-%d %H:%M:%S"),
  duracao_segundos = as.numeric(duracao_script_33),
  registros_individuos = nrow(base_individuos_demografia),
  populacao_residente_preliminar = indicadores_demograficos_pais$populacao_residente_total[1],
  residentes_presentes = indicadores_demograficos_pais$populacao_residente_presente[1],
  residentes_ausentes = indicadores_demograficos_pais$populacao_residente_ausente[1],
  visitantes = indicadores_demograficos_pais$visitantes[1],
  arquivo_produtos_rds = arquivo_produtos_rds,
  relatorio_html = arquivo_relatorio_33,
  stringsAsFactors = FALSE
)

salvar_csv_seguro(resumo_execucao_script_33, file.path(pasta_ind_dem, paste0("resumo_execucao_script_33_", id_execucao_indicadores, ".csv")))
salvar_rds_seguro(resumo_execucao_script_33, file.path(pasta_ind_dem, paste0("resumo_execucao_script_33_", id_execucao_indicadores, ".rds")))

cat("\nIndicadores demográficos preliminares calculados.\n")
cat("Registros na base de indivíduos:", nrow(base_individuos_demografia), "\n")
cat("População residente preliminar:", indicadores_demograficos_pais$populacao_residente_total[1], "\n")
cat("Residentes presentes:", indicadores_demograficos_pais$populacao_residente_presente[1], "\n")
cat("Residentes ausentes:", indicadores_demograficos_pais$populacao_residente_ausente[1], "\n")
cat("Visitantes:", indicadores_demograficos_pais$visitantes[1], "\n")
cat("Produtos RDS:", arquivo_produtos_rds, "\n")
cat("Relatório HTML:", arquivo_relatorio_33, "\n")
cat("Duração:", round(as.numeric(duracao_script_33), 2), "segundos\n")
cat("============================================================\n")
