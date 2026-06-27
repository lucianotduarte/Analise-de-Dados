# -*- coding: UTF-8 -*-
# ============================================================
# RGPH4 - Etapa 3: Indicadores derivados preliminares
# Script 36: Calcular indicadores preliminares de nupcialidade e fecundidade
# Arquivo: 36_calcular_indicadores_nupcialidade_fecundidade.R
# ============================================================
# Objetivo:
# - Carregar a configuração da Etapa 3.
# - Reaproveitar a base individual demográfica preparada pelo script 33.
# - Padronizar variáveis de estado civil, natureza da união e fecundidade.
# - Calcular indicadores preliminares de nupcialidade e fecundidade.
# - Gerar saídas em RDS, CSV, HTML e gráficos básicos.
#
# Variáveis principais tratadas:
# - IND0460: estado civil.
# - IND0470 a IND0473: natureza da união, quando existirem como múltiplas variáveis.
# - IND0480: teve algum filho/filha nascido(a) vivo(a).
# - IND0490: total de filhos nascidos vivos.
# - IND0501/IND0502: filhos nascidos vivos por sexo, quando disponíveis.
# - IND0511/IND0512 ou IND0511/IND0513: filhos ainda vivos por sexo, conforme versão da base.
# - Variáveis finais de fecundidade de 12 meses/último filho, conforme disponibilidade.
#
# Observação metodológica:
# Os indicadores produzidos neste script são preliminares, internos e não oficiais.
# Eles servem para controle de qualidade, avaliação da coleta, sala de veille e
# coordenação técnica. Não substituem os resultados finais editados e imputados.
# ============================================================

options(stringsAsFactors = FALSE, scipen = 999, encoding = "UTF-8", warn = 1)

inicio_script_36 <- Sys.time()

cat("============================================================\n")
cat("RGPH4 - Etapa 3: Script 36 - Nupcialidade e fecundidade\n")
cat("Início:", format(inicio_script_36, "%Y-%m-%d %H:%M:%S"), "\n")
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

pacotes_obrigatorios_36 <- c("dplyr", "readr", "stringr", "tidyr")
pacotes_ausentes_36 <- pacotes_obrigatorios_36[
  !vapply(pacotes_obrigatorios_36, requireNamespace, logical(1), quietly = TRUE)
]

if (length(pacotes_ausentes_36) > 0) {
  stop(
    "Pacotes obrigatórios ausentes para o script 36: ",
    paste(pacotes_ausentes_36, collapse = ", "),
    ". Instale com install.packages(c(",
    paste(sprintf('"%s"', pacotes_ausentes_36), collapse = ", "),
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

remover_acentos_36 <- function(x) {
  x <- as.character(x)
  y <- suppressWarnings(iconv(x, from = "", to = "ASCII//TRANSLIT"))
  y[is.na(y)] <- x[is.na(y)]
  y
}

normalizar_categoria_36 <- function(x) {
  x <- as.character(x)
  x <- remover_acentos_36(x)
  x <- toupper(trimws(x))
  x <- gsub("[[:space:]]+", "_", x)
  x <- gsub("[^A-Z0-9_]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x[x == "" | is.na(x)] <- NA_character_
  x
}

valor_vazio_36 <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

como_numero_36 <- function(x) {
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

coalesce_colunas_36 <- function(df, candidatas, padrao = NA_character_) {
  candidatas <- candidatas[candidatas %in% names(df)]
  if (length(candidatas) == 0) return(rep(padrao, nrow(df)))

  x <- as.character(df[[candidatas[1]]])

  if (length(candidatas) > 1) {
    for (col in candidatas[-1]) {
      vazio <- valor_vazio_36(x)
      x[vazio] <- as.character(df[[col]][vazio])
    }
  }

  x[valor_vazio_36(x)] <- NA_character_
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
# 4. Carregar base individual
# ============================================================

carregar_base_individuos_para_nupcialidade_fecundidade <- function() {
  if (exists("produtos_demograficos", inherits = TRUE)) {
    obj <- get("produtos_demograficos", inherits = TRUE)
    if (is.list(obj) && "base_individuos_demografia" %in% names(obj)) {
      return(as.data.frame(obj$base_individuos_demografia, stringsAsFactors = FALSE))
    }
  }

  if (exists("base_individuos_demografia", inherits = TRUE)) {
    return(as.data.frame(get("base_individuos_demografia", inherits = TRUE), stringsAsFactors = FALSE))
  }

  arquivo_produtos_33 <- mais_recente(c(
    file.path(pastas_indicadores$indicadores_demograficos, "produtos_indicadores_demograficos_atual.rds"),
    localizar_arquivo_mais_recente(
      pastas_indicadores$indicadores_demograficos,
      "^produtos_indicadores_demograficos_.*[.]rds$"
    )
  ))

  if (!is.na(arquivo_produtos_33) && file.exists(arquivo_produtos_33)) {
    cat("Carregando base individual a partir dos produtos do script 33:\n", arquivo_produtos_33, "\n\n")
    obj <- readRDS(arquivo_produtos_33)
    if (is.list(obj) && "base_individuos_demografia" %in% names(obj)) {
      return(as.data.frame(obj$base_individuos_demografia, stringsAsFactors = FALSE))
    }
  }

  arquivo_base_33 <- mais_recente(c(
    file.path(pastas_indicadores$indicadores_demograficos, "base_individuos_demografia_atual.rds"),
    localizar_arquivo_mais_recente(
      pastas_indicadores$indicadores_demograficos,
      "^base_individuos_demografia_.*[.]rds$"
    )
  ))

  if (!is.na(arquivo_base_33) && file.exists(arquivo_base_33)) {
    cat("Carregando base individual demográfica do script 33:\n", arquivo_base_33, "\n\n")
    return(as.data.frame(readRDS(arquivo_base_33), stringsAsFactors = FALSE))
  }

  arquivo_bases_32 <- mais_recente(c(
    file.path(pastas_indicadores$bases_analiticas, "bases_indicadores_atual.rds"),
    file.path(pastas_indicadores$bases_analiticas, "bases_analiticas_indicadores_atual.rds"),
    localizar_arquivo_mais_recente(
      pastas_indicadores$bases_analiticas,
      "^(bases_indicadores|bases_analiticas_indicadores).*[.]rds$"
    )
  ))

  if (!is.na(arquivo_bases_32) && file.exists(arquivo_bases_32)) {
    cat("Carregando base individual a partir das bases analíticas do script 32:\n", arquivo_bases_32, "\n\n")
    bases <- readRDS(arquivo_bases_32)
    if (is.list(bases)) {
      candidatos <- c("individuo", "individuos", "base_individuos_indicadores", "base_individuo_indicadores", "pessoas", "pessoa")
      nome <- candidatos[candidatos %in% names(bases)][1]
      if (!is.na(nome) && length(nome) > 0) return(as.data.frame(bases[[nome]], stringsAsFactors = FALSE))
    }
  }

  stop(
    "Não foi possível localizar a base individual para o script 36. ",
    "Execute antes os scripts 32 e 33.",
    call. = FALSE
  )
}

base_nup_fec <- carregar_base_individuos_para_nupcialidade_fecundidade()
if (nrow(base_nup_fec) == 0) stop("A base individual carregada está vazia.", call. = FALSE)

# ============================================================
# 5. Variáveis candidatas e recodificações
# ============================================================

candidatas_basicas <- list(
  idade = c("IDADE_INDICADOR", "IDADE_INDICADORES", "IDADE_BASE_PAD", "IDADE_CALCULADA", "IDADE_POR_DATA_PLAUSIBILIDADE", "IDADE", "IND0082", "IND0081"),
  sexo = c("SEXO_INDICADOR", "SEXO_PAD", "SEXO", "IND003"),
  condicao_populacao = c("CONDICAO_POPULACAO_INDICADOR", "CONDICAO_RESIDENCIA_INDICADOR", "TIPO_POPULACAO", "TIPO_RESIDENTE"),
  cod_regiao = c("COD_REGIAO_INDICADOR", "COD_REGIAO_PAD", "COD_REGIAO", "REGIAO"),
  cod_setor = c("COD_SETOR_INDICADOR", "COD_SETOR_PAD", "COD_SETOR", "SETOR"),
  cod_dr = c("COD_DR_INDICADOR", "COD_DR_PAD", "COD_DR", "DR"),
  meio = c("MEIO_INDICADOR", "MEIO_PAD", "URBANO_RURAL", "MEIO", "MILIEU")
)

candidatas_nup_fec <- list(
  estado_civil = c("ESTADO_CIVIL_INDICADOR", "ESTADO_CIVIL", "IND0460"),
  uniao_tradicional = c("UNIAO_TRADICIONAL_INDICADOR", "IND0470"),
  uniao_civil = c("UNIAO_CIVIL_INDICADOR", "IND0471"),
  uniao_religiosa = c("UNIAO_RELIGIOSA_INDICADOR", "IND0472"),
  uniao_facto = c("UNIAO_FACTO_INDICADOR", "UNIAO_DE_FACTO_INDICADOR", "IND0473"),
  teve_filho_nascido_vivo = c("TEVE_FILHO_NASCIDO_VIVO_INDICADOR", "TEVE_FILHO_NASCIDO_VIVO", "IND0480"),
  total_filhos_nascidos_vivos = c("TOTAL_FILHOS_NASCIDOS_VIVOS_INDICADOR", "FILHOS_NASCIDOS_VIVOS", "IND0490"),
  filhos_nascidos_vivos_masc = c("FILHOS_NASCIDOS_VIVOS_MASC_INDICADOR", "IND0501"),
  filhos_nascidos_vivos_fem = c("FILHOS_NASCIDOS_VIVOS_FEM_INDICADOR", "IND0502"),
  filhos_vivos_masc = c("FILHOS_VIVOS_MASC_INDICADOR", "IND0511"),
  filhos_vivos_fem = c("FILHOS_VIVOS_FEM_INDICADOR", "IND0512", "IND0513"),
  nao_sabe_filhos_vivos_masc = c("NAO_SABE_FILHOS_VIVOS_MASC_INDICADOR", "IND0512"),
  nao_sabe_filhos_vivos_fem = c("NAO_SABE_FILHOS_VIVOS_FEM_INDICADOR", "IND0514"),
  teve_filho_ultimos_12_meses = c("TEVE_FILHO_ULTIMOS_12_MESES_INDICADOR", "TEVE_FILHO_12M_INDICADOR", "IND0520"),
  filhos_12m_masc = c("FILHOS_12M_MASC_INDICADOR", "IND0531"),
  filhos_12m_fem = c("FILHOS_12M_FEM_INDICADOR", "IND0532"),
  data_ultimo_filho = c("DATA_ULTIMO_FILHO_INDICADOR", "IND0521"),
  dia_ultimo_filho = c("DIA_ULTIMO_FILHO_INDICADOR", "IND052A"),
  mes_ultimo_filho = c("MES_ULTIMO_FILHO_INDICADOR", "IND052B"),
  ano_ultimo_filho = c("ANO_ULTIMO_FILHO_INDICADOR", "IND052C"),
  ultimo_filho_vivo = c("ULTIMO_FILHO_VIVO_INDICADOR", "IND0530"),
  sexo_ultimo_filho = c("SEXO_ULTIMO_FILHO_INDICADOR", "IND0540"),
  tipo_gravidez = c("TIPO_GRAVIDEZ_INDICADOR", "IND0540"),
  tipo_parto = c("TIPO_PARTO_INDICADOR", "IND0550")
)

recodificar_sexo_36 <- function(x) {
  y <- normalizar_categoria_36(x)
  dplyr::case_when(
    y %in% c("1", "M", "MASC", "MASCULINO", "HOMEM", "H") ~ "Masculino",
    y %in% c("2", "F", "FEM", "FEMININO", "MULHER") ~ "Feminino",
    is.na(y) ~ "Não informado",
    TRUE ~ "Outro/ignorado"
  )
}

recodificar_condicao_pop_36 <- function(x) {
  y <- normalizar_categoria_36(x)
  dplyr::case_when(
    y %in% c("RESIDENTE_PRESENTE", "PRESENTE", "RP", "1_RESIDENTE_PRESENTE") ~ "Residente presente",
    y %in% c("RESIDENTE_AUSENTE", "AUSENTE", "RA", "2_RESIDENTE_AUSENTE") ~ "Residente ausente",
    y %in% c("RESIDENTE_PRESENCA_NAO_INFORMADA", "RESIDENTE", "RESIDENTE_HABITUAL") ~ "Residente - presença não informada",
    y %in% c("VISITANTE", "NAO_RESIDENTE", "V", "3_VISITANTE") ~ "Visitante",
    is.na(y) ~ "Não classificado",
    TRUE ~ as.character(x)
  )
}

recodificar_sim_nao_36 <- function(x) {
  y <- normalizar_categoria_36(x)
  dplyr::case_when(
    y %in% c("1", "SIM", "S", "YES", "Y") ~ "Sim",
    y %in% c("2", "NAO", "N", "NO") ~ "Não",
    y %in% c("8", "9", "88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO", "SEM_INFORMACAO") ~ "Não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ "Outro/ignorado"
  )
}

recodificar_estado_civil_36 <- function(x) {
  y <- normalizar_categoria_36(x)
  dplyr::case_when(
    y %in% c("1", "SOLTEIRO", "SOLTEIRA") ~ "Solteiro(a)",
    y %in% c("2", "CASADO_MONOGAMICO", "CASADO_A_MONOGAMICO_A") ~ "Casado(a) monogâmico(a)",
    y %in% c("3", "CASADO_POLIGAMICO", "CASADO_A_POLIGAMICO_A") ~ "Casado(a) poligâmico(a)",
    y %in% c("4", "UNIAO_DE_FACTO", "UNIAO_FACTO") ~ "União de facto",
    y %in% c("5", "DIVORCIADO", "DIVORCIADA") ~ "Divorciado(a)",
    y %in% c("6", "SEPARADO", "SEPARADA") ~ "Separado(a)",
    y %in% c("7", "VIUVO", "VIUVA") ~ "Viúvo(a)",
    y %in% c("8", "9", "88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO") ~ "Não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_tipo_gravidez_36 <- function(x) {
  y <- normalizar_categoria_36(x)
  dplyr::case_when(
    y %in% c("1") ~ "Gravidez simples",
    y %in% c("2") ~ "Gravidez gemelar",
    y %in% c("3") ~ "Gravidez trigemelar ou mais",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_tipo_parto_36 <- function(x) {
  y <- normalizar_categoria_36(x)
  dplyr::case_when(
    y %in% c("1") ~ "Parto normal",
    y %in% c("2") ~ "Parto cesariana",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

# ============================================================
# 6. Preparar base de nupcialidade e fecundidade
# ============================================================

base_nup_fec$IDADE_INDICADOR <- como_numero_36(coalesce_colunas_36(base_nup_fec, candidatas_basicas$idade))
base_nup_fec$SEXO_INDICADOR <- recodificar_sexo_36(coalesce_colunas_36(base_nup_fec, candidatas_basicas$sexo))
base_nup_fec$CONDICAO_POPULACAO_INDICADOR <- recodificar_condicao_pop_36(coalesce_colunas_36(base_nup_fec, candidatas_basicas$condicao_populacao))
base_nup_fec$COD_REGIAO_INDICADOR <- coalesce_colunas_36(base_nup_fec, candidatas_basicas$cod_regiao, "Não informado")
base_nup_fec$COD_SETOR_INDICADOR <- coalesce_colunas_36(base_nup_fec, candidatas_basicas$cod_setor, "Não informado")
base_nup_fec$COD_DR_INDICADOR <- coalesce_colunas_36(base_nup_fec, candidatas_basicas$cod_dr, "Não informado")
base_nup_fec$MEIO_INDICADOR <- coalesce_colunas_36(base_nup_fec, candidatas_basicas$meio, "Não informado")

base_nup_fec$ESTADO_CIVIL_INDICADOR <- recodificar_estado_civil_36(coalesce_colunas_36(base_nup_fec, candidatas_nup_fec$estado_civil))
base_nup_fec$UNIAO_TRADICIONAL_INDICADOR <- recodificar_sim_nao_36(coalesce_colunas_36(base_nup_fec, candidatas_nup_fec$uniao_tradicional))
base_nup_fec$UNIAO_CIVIL_INDICADOR <- recodificar_sim_nao_36(coalesce_colunas_36(base_nup_fec, candidatas_nup_fec$uniao_civil))
base_nup_fec$UNIAO_RELIGIOSA_INDICADOR <- recodificar_sim_nao_36(coalesce_colunas_36(base_nup_fec, candidatas_nup_fec$uniao_religiosa))
base_nup_fec$UNIAO_FACTO_INDICADOR <- recodificar_sim_nao_36(coalesce_colunas_36(base_nup_fec, candidatas_nup_fec$uniao_facto))

base_nup_fec$TEVE_FILHO_NASCIDO_VIVO_INDICADOR <- recodificar_sim_nao_36(coalesce_colunas_36(base_nup_fec, candidatas_nup_fec$teve_filho_nascido_vivo))
base_nup_fec$TOTAL_FILHOS_NASCIDOS_VIVOS_INDICADOR <- como_numero_36(coalesce_colunas_36(base_nup_fec, candidatas_nup_fec$total_filhos_nascidos_vivos))
base_nup_fec$FILHOS_NASCIDOS_VIVOS_MASC_INDICADOR <- como_numero_36(coalesce_colunas_36(base_nup_fec, candidatas_nup_fec$filhos_nascidos_vivos_masc))
base_nup_fec$FILHOS_NASCIDOS_VIVOS_FEM_INDICADOR <- como_numero_36(coalesce_colunas_36(base_nup_fec, candidatas_nup_fec$filhos_nascidos_vivos_fem))
base_nup_fec$FILHOS_VIVOS_MASC_INDICADOR <- como_numero_36(coalesce_colunas_36(base_nup_fec, candidatas_nup_fec$filhos_vivos_masc))
base_nup_fec$FILHOS_VIVOS_FEM_INDICADOR <- como_numero_36(coalesce_colunas_36(base_nup_fec, candidatas_nup_fec$filhos_vivos_fem))

base_nup_fec$TEVE_FILHO_ULTIMOS_12_MESES_INDICADOR <- recodificar_sim_nao_36(coalesce_colunas_36(base_nup_fec, candidatas_nup_fec$teve_filho_ultimos_12_meses))
base_nup_fec$FILHOS_12M_MASC_INDICADOR <- como_numero_36(coalesce_colunas_36(base_nup_fec, candidatas_nup_fec$filhos_12m_masc))
base_nup_fec$FILHOS_12M_FEM_INDICADOR <- como_numero_36(coalesce_colunas_36(base_nup_fec, candidatas_nup_fec$filhos_12m_fem))
base_nup_fec$ULTIMO_FILHO_VIVO_INDICADOR <- recodificar_sim_nao_36(coalesce_colunas_36(base_nup_fec, candidatas_nup_fec$ultimo_filho_vivo))
base_nup_fec$SEXO_ULTIMO_FILHO_INDICADOR <- recodificar_sexo_36(coalesce_colunas_36(base_nup_fec, candidatas_nup_fec$sexo_ultimo_filho))
base_nup_fec$TIPO_GRAVIDEZ_INDICADOR <- recodificar_tipo_gravidez_36(coalesce_colunas_36(base_nup_fec, candidatas_nup_fec$tipo_gravidez))
base_nup_fec$TIPO_PARTO_INDICADOR <- recodificar_tipo_parto_36(coalesce_colunas_36(base_nup_fec, candidatas_nup_fec$tipo_parto))

base_nup_fec$TOTAL_FILHOS_NASCIDOS_VIVOS_SEXO_INDICADOR <- rowSums(
  cbind(
    base_nup_fec$FILHOS_NASCIDOS_VIVOS_MASC_INDICADOR,
    base_nup_fec$FILHOS_NASCIDOS_VIVOS_FEM_INDICADOR
  ),
  na.rm = TRUE
)
base_nup_fec$TOTAL_FILHOS_NASCIDOS_VIVOS_SEXO_INDICADOR[
  is.na(base_nup_fec$FILHOS_NASCIDOS_VIVOS_MASC_INDICADOR) & is.na(base_nup_fec$FILHOS_NASCIDOS_VIVOS_FEM_INDICADOR)
] <- NA_real_

base_nup_fec$TOTAL_FILHOS_VIVOS_INDICADOR <- rowSums(
  cbind(base_nup_fec$FILHOS_VIVOS_MASC_INDICADOR, base_nup_fec$FILHOS_VIVOS_FEM_INDICADOR),
  na.rm = TRUE
)
base_nup_fec$TOTAL_FILHOS_VIVOS_INDICADOR[
  is.na(base_nup_fec$FILHOS_VIVOS_MASC_INDICADOR) & is.na(base_nup_fec$FILHOS_VIVOS_FEM_INDICADOR)
] <- NA_real_

base_nup_fec$TOTAL_FILHOS_12M_INDICADOR <- rowSums(
  cbind(base_nup_fec$FILHOS_12M_MASC_INDICADOR, base_nup_fec$FILHOS_12M_FEM_INDICADOR),
  na.rm = TRUE
)
base_nup_fec$TOTAL_FILHOS_12M_INDICADOR[
  is.na(base_nup_fec$FILHOS_12M_MASC_INDICADOR) & is.na(base_nup_fec$FILHOS_12M_FEM_INDICADOR)
] <- NA_real_

base_nup_fec$FLAG_RESIDENTE <- base_nup_fec$CONDICAO_POPULACAO_INDICADOR %in% c("Residente presente", "Residente ausente", "Residente - presença não informada")
base_nup_fec$FLAG_IDADE_VALIDA <- !is.na(base_nup_fec$IDADE_INDICADOR) & base_nup_fec$IDADE_INDICADOR >= 0 & base_nup_fec$IDADE_INDICADOR <= 130
base_nup_fec$FLAG_12_MAIS <- base_nup_fec$FLAG_IDADE_VALIDA & base_nup_fec$IDADE_INDICADOR >= 12
base_nup_fec$FLAG_15_MAIS <- base_nup_fec$FLAG_IDADE_VALIDA & base_nup_fec$IDADE_INDICADOR >= 15
base_nup_fec$FLAG_MULHER <- base_nup_fec$SEXO_INDICADOR == "Feminino"
base_nup_fec$FLAG_MULHER_12_MAIS <- base_nup_fec$FLAG_MULHER & base_nup_fec$FLAG_12_MAIS
base_nup_fec$FLAG_MULHER_12_49 <- base_nup_fec$FLAG_MULHER & base_nup_fec$FLAG_IDADE_VALIDA & base_nup_fec$IDADE_INDICADOR >= 12 & base_nup_fec$IDADE_INDICADOR <= 49
base_nup_fec$FLAG_MULHER_15_49 <- base_nup_fec$FLAG_MULHER & base_nup_fec$FLAG_IDADE_VALIDA & base_nup_fec$IDADE_INDICADOR >= 15 & base_nup_fec$IDADE_INDICADOR <= 49
base_nup_fec$FLAG_ESTADO_CIVIL_INFORMADO <- !base_nup_fec$ESTADO_CIVIL_INDICADOR %in% c("Não informado")
base_nup_fec$FLAG_EM_UNIAO <- base_nup_fec$ESTADO_CIVIL_INDICADOR %in% c("Casado(a) monogâmico(a)", "Casado(a) poligâmico(a)", "União de facto")
base_nup_fec$FLAG_TEVE_FILHO_NASCIDO_VIVO <- base_nup_fec$TEVE_FILHO_NASCIDO_VIVO_INDICADOR == "Sim"

base_nup_fec$GRUPO_IDADE_FECUNDIDADE <- dplyr::case_when(
  base_nup_fec$FLAG_IDADE_VALIDA & base_nup_fec$IDADE_INDICADOR >= 12 & base_nup_fec$IDADE_INDICADOR <= 14 ~ "12-14",
  base_nup_fec$FLAG_IDADE_VALIDA & base_nup_fec$IDADE_INDICADOR >= 15 & base_nup_fec$IDADE_INDICADOR <= 19 ~ "15-19",
  base_nup_fec$FLAG_IDADE_VALIDA & base_nup_fec$IDADE_INDICADOR >= 20 & base_nup_fec$IDADE_INDICADOR <= 24 ~ "20-24",
  base_nup_fec$FLAG_IDADE_VALIDA & base_nup_fec$IDADE_INDICADOR >= 25 & base_nup_fec$IDADE_INDICADOR <= 29 ~ "25-29",
  base_nup_fec$FLAG_IDADE_VALIDA & base_nup_fec$IDADE_INDICADOR >= 30 & base_nup_fec$IDADE_INDICADOR <= 34 ~ "30-34",
  base_nup_fec$FLAG_IDADE_VALIDA & base_nup_fec$IDADE_INDICADOR >= 35 & base_nup_fec$IDADE_INDICADOR <= 39 ~ "35-39",
  base_nup_fec$FLAG_IDADE_VALIDA & base_nup_fec$IDADE_INDICADOR >= 40 & base_nup_fec$IDADE_INDICADOR <= 44 ~ "40-44",
  base_nup_fec$FLAG_IDADE_VALIDA & base_nup_fec$IDADE_INDICADOR >= 45 & base_nup_fec$IDADE_INDICADOR <= 49 ~ "45-49",
  TRUE ~ "Fora do universo/idade não informada"
)

# ============================================================
# 7. Diagnóstico de variáveis detectadas
# ============================================================

variaveis_nup_fec_detectadas <- data.frame(
  bloco = names(candidatas_nup_fec),
  variaveis_encontradas = vapply(candidatas_nup_fec, function(v) {
    enc <- v[v %in% names(base_nup_fec)]
    if (length(enc) == 0) "Nenhuma" else paste(enc, collapse = "; ")
  }, character(1)),
  primeira_usada = vapply(candidatas_nup_fec, function(v) {
    enc <- v[v %in% names(base_nup_fec)]
    if (length(enc) == 0) NA_character_ else enc[1]
  }, character(1)),
  stringsAsFactors = FALSE
)

# ============================================================
# 8. Funções de cálculo
# ============================================================

calcular_distribuicao_36 <- function(df, grupo_cols = NULL, var, nivel, filtro_logico = NULL) {
  if (!var %in% names(df)) return(data.frame())

  df_res <- df |> dplyr::filter(.data$FLAG_RESIDENTE)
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

calcular_metricas_nupcialidade <- function(df, grupo_cols = NULL, nivel = "País") {
  df_res <- df |> dplyr::filter(.data$FLAG_RESIDENTE)
  grupo_cols <- if (is.null(grupo_cols)) character() else grupo_cols[grupo_cols %in% names(df_res)]

  resumir <- function(data) {
    data |>
      dplyr::summarise(
        populacao_residente = dplyr::n(),
        pop_12_mais = sum(.data$FLAG_12_MAIS, na.rm = TRUE),
        pop_15_mais = sum(.data$FLAG_15_MAIS, na.rm = TRUE),
        estado_civil_informado_12_mais = sum(.data$FLAG_12_MAIS & .data$FLAG_ESTADO_CIVIL_INFORMADO, na.rm = TRUE),
        solteiros_12_mais = sum(.data$FLAG_12_MAIS & .data$ESTADO_CIVIL_INDICADOR == "Solteiro(a)", na.rm = TRUE),
        em_uniao_12_mais = sum(.data$FLAG_12_MAIS & .data$FLAG_EM_UNIAO, na.rm = TRUE),
        casados_monogamicos_12_mais = sum(.data$FLAG_12_MAIS & .data$ESTADO_CIVIL_INDICADOR == "Casado(a) monogâmico(a)", na.rm = TRUE),
        casados_poligamicos_12_mais = sum(.data$FLAG_12_MAIS & .data$ESTADO_CIVIL_INDICADOR == "Casado(a) poligâmico(a)", na.rm = TRUE),
        uniao_facto_12_mais = sum(.data$FLAG_12_MAIS & .data$ESTADO_CIVIL_INDICADOR == "União de facto", na.rm = TRUE),
        divorciados_separados_viuvos_12_mais = sum(.data$FLAG_12_MAIS & .data$ESTADO_CIVIL_INDICADOR %in% c("Divorciado(a)", "Separado(a)", "Viúvo(a)"), na.rm = TRUE),
        .groups = "drop"
      )
  }

  if (length(grupo_cols) == 0) {
    out <- resumir(df_res) |> dplyr::mutate(nivel_agregacao = nivel, .before = 1)
  } else {
    out <- df_res |>
      dplyr::group_by(dplyr::across(dplyr::all_of(grupo_cols))) |>
      resumir() |>
      dplyr::mutate(nivel_agregacao = nivel, .before = 1)
  }

  out |>
    dplyr::mutate(
      prop_estado_civil_informado_12_mais = safe_div(.data$estado_civil_informado_12_mais, .data$pop_12_mais, 100),
      prop_solteiros_12_mais = safe_div(.data$solteiros_12_mais, .data$pop_12_mais, 100),
      prop_em_uniao_12_mais = safe_div(.data$em_uniao_12_mais, .data$pop_12_mais, 100),
      prop_casados_poligamicos_entre_em_uniao = safe_div(.data$casados_poligamicos_12_mais, .data$em_uniao_12_mais, 100),
      prop_div_sep_viuv_12_mais = safe_div(.data$divorciados_separados_viuvos_12_mais, .data$pop_12_mais, 100),
      tipo_resultado = "Preliminar - não oficial"
    )
}

calcular_metricas_fecundidade <- function(df, grupo_cols = NULL, nivel = "País") {
  df_res <- df |> dplyr::filter(.data$FLAG_RESIDENTE)
  grupo_cols <- if (is.null(grupo_cols)) character() else grupo_cols[grupo_cols %in% names(df_res)]

  resumir <- function(data) {
    data |>
      dplyr::summarise(
        mulheres_12_mais = sum(.data$FLAG_MULHER_12_MAIS, na.rm = TRUE),
        mulheres_12_49 = sum(.data$FLAG_MULHER_12_49, na.rm = TRUE),
        mulheres_15_49 = sum(.data$FLAG_MULHER_15_49, na.rm = TRUE),
        mulheres_12_mais_com_resposta_fec = sum(.data$FLAG_MULHER_12_MAIS & .data$TEVE_FILHO_NASCIDO_VIVO_INDICADOR %in% c("Sim", "Não"), na.rm = TRUE),
        mulheres_12_mais_com_filho = sum(.data$FLAG_MULHER_12_MAIS & .data$TEVE_FILHO_NASCIDO_VIVO_INDICADOR == "Sim", na.rm = TRUE),
        filhos_nascidos_vivos_total = sum(.data$TOTAL_FILHOS_NASCIDOS_VIVOS_INDICADOR[.data$FLAG_MULHER_12_MAIS], na.rm = TRUE),
        filhos_nascidos_vivos_total_por_sexo = sum(.data$TOTAL_FILHOS_NASCIDOS_VIVOS_SEXO_INDICADOR[.data$FLAG_MULHER_12_MAIS], na.rm = TRUE),
        filhos_vivos_total = sum(.data$TOTAL_FILHOS_VIVOS_INDICADOR[.data$FLAG_MULHER_12_MAIS], na.rm = TRUE),
        mulheres_12_49_com_filho_12m = sum(.data$FLAG_MULHER_12_49 & .data$TEVE_FILHO_ULTIMOS_12_MESES_INDICADOR == "Sim", na.rm = TRUE),
        nascidos_vivos_12m = sum(.data$TOTAL_FILHOS_12M_INDICADOR[.data$FLAG_MULHER_12_49], na.rm = TRUE),
        ultimo_filho_vivo_sim = sum(.data$FLAG_MULHER_12_49 & .data$ULTIMO_FILHO_VIVO_INDICADOR == "Sim", na.rm = TRUE),
        ultimo_filho_vivo_nao = sum(.data$FLAG_MULHER_12_49 & .data$ULTIMO_FILHO_VIVO_INDICADOR == "Não", na.rm = TRUE),
        .groups = "drop"
      )
  }

  if (length(grupo_cols) == 0) {
    out <- resumir(df_res) |> dplyr::mutate(nivel_agregacao = nivel, .before = 1)
  } else {
    out <- df_res |>
      dplyr::group_by(dplyr::across(dplyr::all_of(grupo_cols))) |>
      resumir() |>
      dplyr::mutate(nivel_agregacao = nivel, .before = 1)
  }

  out |>
    dplyr::mutate(
      prop_mulheres_12_mais_com_resposta_fec = safe_div(.data$mulheres_12_mais_com_resposta_fec, .data$mulheres_12_mais, 100),
      prop_mulheres_12_mais_com_filho = safe_div(.data$mulheres_12_mais_com_filho, .data$mulheres_12_mais, 100),
      filhos_nascidos_vivos_por_mulher_12_mais = safe_div(.data$filhos_nascidos_vivos_total, .data$mulheres_12_mais, 1),
      filhos_nascidos_vivos_por_mulher_12_49 = safe_div(.data$filhos_nascidos_vivos_total, .data$mulheres_12_49, 1),
      filhos_vivos_por_mulher_12_mais = safe_div(.data$filhos_vivos_total, .data$mulheres_12_mais, 1),
      razao_sobrevivencia_filhos = safe_div(.data$filhos_vivos_total, .data$filhos_nascidos_vivos_total, 100),
      taxa_fecundidade_12m_por_mil_mulheres_12_49 = safe_div(.data$nascidos_vivos_12m, .data$mulheres_12_49, 1000),
      prop_mulheres_12_49_com_filho_12m = safe_div(.data$mulheres_12_49_com_filho_12m, .data$mulheres_12_49, 100),
      tipo_resultado = "Preliminar - não oficial"
    )
}

corrigir_inf_nan_36 <- function(df) {
  df[] <- lapply(df, function(x) {
    if (is.numeric(x)) x[is.nan(x) | is.infinite(x)] <- NA_real_
    x
  })
  df
}

# ============================================================
# 9. Calcular produtos
# ============================================================

indicadores_nupcialidade_pais <- calcular_metricas_nupcialidade(base_nup_fec, NULL, "País") |> corrigir_inf_nan_36()
indicadores_nupcialidade_regiao <- calcular_metricas_nupcialidade(base_nup_fec, c("COD_REGIAO_INDICADOR"), "Região") |> corrigir_inf_nan_36()
indicadores_nupcialidade_sexo <- calcular_metricas_nupcialidade(base_nup_fec, c("SEXO_INDICADOR"), "Sexo") |> corrigir_inf_nan_36()
indicadores_nupcialidade_meio <- calcular_metricas_nupcialidade(base_nup_fec, c("MEIO_INDICADOR"), "Meio urbano/rural") |> corrigir_inf_nan_36()
indicadores_nupcialidade_regiao_sexo <- calcular_metricas_nupcialidade(base_nup_fec, c("COD_REGIAO_INDICADOR", "SEXO_INDICADOR"), "Região x sexo") |> corrigir_inf_nan_36()

indicadores_nupcialidade_consolidados <- dplyr::bind_rows(
  indicadores_nupcialidade_pais,
  indicadores_nupcialidade_regiao,
  indicadores_nupcialidade_sexo,
  indicadores_nupcialidade_meio,
  indicadores_nupcialidade_regiao_sexo
)

indicadores_fecundidade_pais <- calcular_metricas_fecundidade(base_nup_fec, NULL, "País") |> corrigir_inf_nan_36()
indicadores_fecundidade_regiao <- calcular_metricas_fecundidade(base_nup_fec, c("COD_REGIAO_INDICADOR"), "Região") |> corrigir_inf_nan_36()
indicadores_fecundidade_meio <- calcular_metricas_fecundidade(base_nup_fec, c("MEIO_INDICADOR"), "Meio urbano/rural") |> corrigir_inf_nan_36()
indicadores_fecundidade_grupo_idade <- calcular_metricas_fecundidade(base_nup_fec, c("GRUPO_IDADE_FECUNDIDADE"), "Grupo de idade") |> corrigir_inf_nan_36()
indicadores_fecundidade_regiao_grupo_idade <- calcular_metricas_fecundidade(base_nup_fec, c("COD_REGIAO_INDICADOR", "GRUPO_IDADE_FECUNDIDADE"), "Região x grupo de idade") |> corrigir_inf_nan_36()

indicadores_fecundidade_consolidados <- dplyr::bind_rows(
  indicadores_fecundidade_pais,
  indicadores_fecundidade_regiao,
  indicadores_fecundidade_meio,
  indicadores_fecundidade_grupo_idade,
  indicadores_fecundidade_regiao_grupo_idade
)

dist_estado_civil_12_mais_pais <- calcular_distribuicao_36(base_nup_fec, NULL, "ESTADO_CIVIL_INDICADOR", "País - 12+", function(d) d$FLAG_12_MAIS)
dist_estado_civil_12_mais_regiao <- calcular_distribuicao_36(base_nup_fec, c("COD_REGIAO_INDICADOR"), "ESTADO_CIVIL_INDICADOR", "Região - 12+", function(d) d$FLAG_12_MAIS)
dist_estado_civil_12_mais_sexo <- calcular_distribuicao_36(base_nup_fec, c("SEXO_INDICADOR"), "ESTADO_CIVIL_INDICADOR", "Sexo - 12+", function(d) d$FLAG_12_MAIS)
dist_natureza_uniao_tradicional <- calcular_distribuicao_36(base_nup_fec, NULL, "UNIAO_TRADICIONAL_INDICADOR", "País - pessoas em união", function(d) d$FLAG_EM_UNIAO)
dist_natureza_uniao_civil <- calcular_distribuicao_36(base_nup_fec, NULL, "UNIAO_CIVIL_INDICADOR", "País - pessoas em união", function(d) d$FLAG_EM_UNIAO)
dist_natureza_uniao_religiosa <- calcular_distribuicao_36(base_nup_fec, NULL, "UNIAO_RELIGIOSA_INDICADOR", "País - pessoas em união", function(d) d$FLAG_EM_UNIAO)
dist_natureza_uniao_facto <- calcular_distribuicao_36(base_nup_fec, NULL, "UNIAO_FACTO_INDICADOR", "País - pessoas em união", function(d) d$FLAG_EM_UNIAO)
dist_teve_filho_mulheres_12_mais <- calcular_distribuicao_36(base_nup_fec, NULL, "TEVE_FILHO_NASCIDO_VIVO_INDICADOR", "Mulheres 12+", function(d) d$FLAG_MULHER_12_MAIS)
dist_teve_filho_12m_mulheres_12_49 <- calcular_distribuicao_36(base_nup_fec, NULL, "TEVE_FILHO_ULTIMOS_12_MESES_INDICADOR", "Mulheres 12-49", function(d) d$FLAG_MULHER_12_49)
dist_ultimo_filho_vivo <- calcular_distribuicao_36(base_nup_fec, NULL, "ULTIMO_FILHO_VIVO_INDICADOR", "Mulheres 12-49", function(d) d$FLAG_MULHER_12_49)
dist_tipo_gravidez <- calcular_distribuicao_36(base_nup_fec, NULL, "TIPO_GRAVIDEZ_INDICADOR", "Mulheres 12-49", function(d) d$FLAG_MULHER_12_49)
dist_tipo_parto <- calcular_distribuicao_36(base_nup_fec, NULL, "TIPO_PARTO_INDICADOR", "Mulheres 12-49", function(d) d$FLAG_MULHER_12_49)

diagnostico_base_nup_fec <- data.frame(
  indicador = c(
    "Registros na base individual",
    "População residente preliminar",
    "Residentes 12+",
    "Residentes 12+ com estado civil informado",
    "Mulheres residentes 12+",
    "Mulheres residentes 12-49",
    "Mulheres 12+ com resposta sobre filhos nascidos vivos",
    "Mulheres 12+ que tiveram filhos nascidos vivos",
    "Mulheres 12+ com total de filhos nascidos vivos informado",
    "Mulheres 12+ com filhos ainda vivos informado",
    "Mulheres 12-49 com resposta sobre filho nos últimos 12 meses"
  ),
  valor = c(
    nrow(base_nup_fec),
    sum(base_nup_fec$FLAG_RESIDENTE, na.rm = TRUE),
    sum(base_nup_fec$FLAG_RESIDENTE & base_nup_fec$FLAG_12_MAIS, na.rm = TRUE),
    sum(base_nup_fec$FLAG_RESIDENTE & base_nup_fec$FLAG_12_MAIS & base_nup_fec$FLAG_ESTADO_CIVIL_INFORMADO, na.rm = TRUE),
    sum(base_nup_fec$FLAG_RESIDENTE & base_nup_fec$FLAG_MULHER_12_MAIS, na.rm = TRUE),
    sum(base_nup_fec$FLAG_RESIDENTE & base_nup_fec$FLAG_MULHER_12_49, na.rm = TRUE),
    sum(base_nup_fec$FLAG_RESIDENTE & base_nup_fec$FLAG_MULHER_12_MAIS & base_nup_fec$TEVE_FILHO_NASCIDO_VIVO_INDICADOR %in% c("Sim", "Não"), na.rm = TRUE),
    sum(base_nup_fec$FLAG_RESIDENTE & base_nup_fec$FLAG_MULHER_12_MAIS & base_nup_fec$TEVE_FILHO_NASCIDO_VIVO_INDICADOR == "Sim", na.rm = TRUE),
    sum(base_nup_fec$FLAG_RESIDENTE & base_nup_fec$FLAG_MULHER_12_MAIS & !is.na(base_nup_fec$TOTAL_FILHOS_NASCIDOS_VIVOS_INDICADOR), na.rm = TRUE),
    sum(base_nup_fec$FLAG_RESIDENTE & base_nup_fec$FLAG_MULHER_12_MAIS & !is.na(base_nup_fec$TOTAL_FILHOS_VIVOS_INDICADOR), na.rm = TRUE),
    sum(base_nup_fec$FLAG_RESIDENTE & base_nup_fec$FLAG_MULHER_12_49 & base_nup_fec$TEVE_FILHO_ULTIMOS_12_MESES_INDICADOR %in% c("Sim", "Não"), na.rm = TRUE)
  ),
  stringsAsFactors = FALSE
) |>
  dplyr::mutate(
    percentual_sobre_base = safe_div(.data$valor, nrow(base_nup_fec), 100),
    tipo_resultado = "Diagnóstico preliminar"
  )

# ============================================================
# 10. Salvar produtos
# ============================================================

pasta_ind_nup_fec <- if (exists("pastas_indicadores", inherits = TRUE) && "indicadores_nupcialidade_fecundidade" %in% names(pastas_indicadores)) {
  criar_pasta(pastas_indicadores$indicadores_nupcialidade_fecundidade)
} else {
  criar_pasta(file.path(pasta_raiz, "output_indicadores_preliminares_rgph4", "indicadores_nupcialidade_fecundidade"))
}

pasta_graficos <- criar_pasta(pastas_indicadores$graficos)

produtos_nupcialidade_fecundidade <- list(
  base_nup_fec = base_nup_fec,
  variaveis_nup_fec_detectadas = variaveis_nup_fec_detectadas,
  diagnostico_base_nup_fec = diagnostico_base_nup_fec,
  indicadores_nupcialidade_pais = indicadores_nupcialidade_pais,
  indicadores_nupcialidade_regiao = indicadores_nupcialidade_regiao,
  indicadores_nupcialidade_sexo = indicadores_nupcialidade_sexo,
  indicadores_nupcialidade_meio = indicadores_nupcialidade_meio,
  indicadores_nupcialidade_regiao_sexo = indicadores_nupcialidade_regiao_sexo,
  indicadores_nupcialidade_consolidados = indicadores_nupcialidade_consolidados,
  indicadores_fecundidade_pais = indicadores_fecundidade_pais,
  indicadores_fecundidade_regiao = indicadores_fecundidade_regiao,
  indicadores_fecundidade_meio = indicadores_fecundidade_meio,
  indicadores_fecundidade_grupo_idade = indicadores_fecundidade_grupo_idade,
  indicadores_fecundidade_regiao_grupo_idade = indicadores_fecundidade_regiao_grupo_idade,
  indicadores_fecundidade_consolidados = indicadores_fecundidade_consolidados,
  dist_estado_civil_12_mais_pais = dist_estado_civil_12_mais_pais,
  dist_estado_civil_12_mais_regiao = dist_estado_civil_12_mais_regiao,
  dist_estado_civil_12_mais_sexo = dist_estado_civil_12_mais_sexo,
  dist_teve_filho_mulheres_12_mais = dist_teve_filho_mulheres_12_mais,
  dist_teve_filho_12m_mulheres_12_49 = dist_teve_filho_12m_mulheres_12_49,
  dist_ultimo_filho_vivo = dist_ultimo_filho_vivo,
  dist_tipo_gravidez = dist_tipo_gravidez,
  dist_tipo_parto = dist_tipo_parto
)

arquivo_produtos_36_rds <- file.path(pasta_ind_nup_fec, paste0("produtos_indicadores_nupcialidade_fecundidade_", id_execucao_indicadores, ".rds"))
arquivo_produtos_36_atual_rds <- file.path(pasta_ind_nup_fec, "produtos_indicadores_nupcialidade_fecundidade_atual.rds")
arquivo_base_36_rds <- file.path(pasta_ind_nup_fec, paste0("base_nupcialidade_fecundidade_", id_execucao_indicadores, ".rds"))
arquivo_base_36_atual_rds <- file.path(pasta_ind_nup_fec, "base_nupcialidade_fecundidade_atual.rds")

salvar_rds_seguro(produtos_nupcialidade_fecundidade, arquivo_produtos_36_rds)
salvar_rds_seguro(produtos_nupcialidade_fecundidade, arquivo_produtos_36_atual_rds)
salvar_rds_seguro(base_nup_fec, arquivo_base_36_rds)
salvar_rds_seguro(base_nup_fec, arquivo_base_36_atual_rds)

tabelas_csv <- list(
  variaveis_nup_fec_detectadas = variaveis_nup_fec_detectadas,
  diagnostico_base_nup_fec = diagnostico_base_nup_fec,
  indicadores_nupcialidade_pais = indicadores_nupcialidade_pais,
  indicadores_nupcialidade_regiao = indicadores_nupcialidade_regiao,
  indicadores_nupcialidade_sexo = indicadores_nupcialidade_sexo,
  indicadores_nupcialidade_meio = indicadores_nupcialidade_meio,
  indicadores_nupcialidade_regiao_sexo = indicadores_nupcialidade_regiao_sexo,
  indicadores_nupcialidade_consolidados = indicadores_nupcialidade_consolidados,
  indicadores_fecundidade_pais = indicadores_fecundidade_pais,
  indicadores_fecundidade_regiao = indicadores_fecundidade_regiao,
  indicadores_fecundidade_meio = indicadores_fecundidade_meio,
  indicadores_fecundidade_grupo_idade = indicadores_fecundidade_grupo_idade,
  indicadores_fecundidade_regiao_grupo_idade = indicadores_fecundidade_regiao_grupo_idade,
  indicadores_fecundidade_consolidados = indicadores_fecundidade_consolidados,
  dist_estado_civil_12_mais_pais = dist_estado_civil_12_mais_pais,
  dist_estado_civil_12_mais_regiao = dist_estado_civil_12_mais_regiao,
  dist_estado_civil_12_mais_sexo = dist_estado_civil_12_mais_sexo,
  dist_teve_filho_mulheres_12_mais = dist_teve_filho_mulheres_12_mais,
  dist_teve_filho_12m_mulheres_12_49 = dist_teve_filho_12m_mulheres_12_49,
  dist_ultimo_filho_vivo = dist_ultimo_filho_vivo,
  dist_tipo_gravidez = dist_tipo_gravidez,
  dist_tipo_parto = dist_tipo_parto
)

arquivos_csv_gerados <- list()
for (nm in names(tabelas_csv)) {
  arq <- file.path(pasta_ind_nup_fec, paste0(nm, "_", id_execucao_indicadores, ".csv"))
  salvar_csv_seguro(tabelas_csv[[nm]], arq)
  arquivos_csv_gerados[[nm]] <- data.frame(produto = nm, tipo = "csv", arquivo = arq, linhas = nrow(tabelas_csv[[nm]]), colunas = ncol(tabelas_csv[[nm]]), stringsAsFactors = FALSE)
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
  grafico_estado_civil <- file.path(pasta_graficos, paste0("grafico_estado_civil_12_mais_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- dist_estado_civil_12_mais_pais |>
      dplyr::filter(!is.na(.data$CATEGORIA), .data$CATEGORIA != "Não informado") |>
      dplyr::mutate(CATEGORIA_PLOT = stats::reorder(as.character(.data$CATEGORIA), .data$frequencia))
    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$CATEGORIA_PLOT, y = .data$frequencia)) +
        ggplot2::geom_col() + ggplot2::coord_flip() +
        ggplot2::labs(title = "Estado civil da população residente 12+ - preliminar", x = NULL, y = "Frequência") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_estado_civil, p, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Estado civil 12+", grafico_estado_civil, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Estado civil 12+", grafico_estado_civil, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Estado civil 12+", grafico_estado_civil, paste("erro:", conditionMessage(e))))
  })

  grafico_fecundidade_idade <- file.path(pasta_graficos, paste0("grafico_fecundidade_12m_grupo_idade_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- indicadores_fecundidade_grupo_idade |>
      dplyr::filter(.data$GRUPO_IDADE_FECUNDIDADE != "Fora do universo/idade não informada") |>
      dplyr::filter(!is.na(.data$taxa_fecundidade_12m_por_mil_mulheres_12_49))
    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$GRUPO_IDADE_FECUNDIDADE, y = .data$taxa_fecundidade_12m_por_mil_mulheres_12_49)) +
        ggplot2::geom_col() +
        ggplot2::labs(title = "Taxa preliminar de fecundidade nos últimos 12 meses por grupo etário", x = "Grupo etário", y = "Nascidos vivos por mil mulheres") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_fecundidade_idade, p, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Fecundidade 12m por grupo etário", grafico_fecundidade_idade, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Fecundidade 12m por grupo etário", grafico_fecundidade_idade, "não gerado: tabela vazia ou variável não preenchida"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Fecundidade 12m por grupo etário", grafico_fecundidade_idade, paste("erro:", conditionMessage(e))))
  })
} else {
  arquivos_graficos <- data.frame(
    grafico = c("Estado civil 12+", "Fecundidade 12m por grupo etário"),
    arquivo = NA_character_,
    status = "não gerado: pacote ggplot2 ausente",
    stringsAsFactors = FALSE
  )
}

salvar_csv_seguro(arquivos_graficos, file.path(pasta_ind_nup_fec, paste0("graficos_indicadores_nupcialidade_fecundidade_", id_execucao_indicadores, ".csv")))

# ============================================================
# 12. Relatório HTML
# ============================================================

formatar_indicadores_chave_36 <- function(nup_pais, fec_pais) {
  data.frame(
    indicador = c(
      "População residente preliminar",
      "População 12+",
      "Pessoas 12+ em união (%)",
      "Casados poligâmicos entre pessoas em união (%)",
      "Mulheres residentes 12+",
      "Mulheres residentes 12-49",
      "Mulheres 12+ que tiveram filhos nascidos vivos (%)",
      "Filhos nascidos vivos por mulher 12+",
      "Razão de sobrevivência dos filhos (%)",
      "Taxa de fecundidade 12m por mil mulheres 12-49"
    ),
    valor = round(c(
      nup_pais$populacao_residente[1],
      nup_pais$pop_12_mais[1],
      nup_pais$prop_em_uniao_12_mais[1],
      nup_pais$prop_casados_poligamicos_entre_em_uniao[1],
      fec_pais$mulheres_12_mais[1],
      fec_pais$mulheres_12_49[1],
      fec_pais$prop_mulheres_12_mais_com_filho[1],
      fec_pais$filhos_nascidos_vivos_por_mulher_12_mais[1],
      fec_pais$razao_sobrevivencia_filhos[1],
      fec_pais$taxa_fecundidade_12m_por_mil_mulheres_12_49[1]
    ), 3),
    stringsAsFactors = FALSE
  )
}

indicadores_chave_36 <- formatar_indicadores_chave_36(indicadores_nupcialidade_pais, indicadores_fecundidade_pais)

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

corpo_relatorio_36 <- paste0(
  "<h1>RGPH4 - Indicadores preliminares de nupcialidade e fecundidade</h1>",
  "<p><strong>ID da execução:</strong> <span class='mono'>", esc_html(id_execucao_indicadores), "</span></p>",
  "<p><strong>Data/hora:</strong> ", esc_html(format(Sys.time(), "%Y-%m-%d %H:%M:%S")), "</p>",
  "<div class='nota'><strong>Aviso metodológico:</strong> Indicadores preliminares, internos e não oficiais. As variáveis finais de fecundidade podem variar entre versões do questionário e do dicionário SAR; o diagnóstico de variáveis detectadas deve ser conferido.</div>",
  "<h2>1. Indicadores-chave</h2>", criar_tabela_html(indicadores_chave_36),
  "<h2>2. Diagnóstico da base</h2>", criar_tabela_html(diagnostico_base_nup_fec),
  "<h2>3. Variáveis detectadas</h2>", criar_tabela_html(variaveis_nup_fec_detectadas),
  "<h2>4. Indicadores de nupcialidade por região</h2>", criar_tabela_html(indicadores_nupcialidade_regiao),
  "<h2>5. Indicadores de fecundidade por região</h2>", criar_tabela_html(indicadores_fecundidade_regiao),
  "<h2>6. Estado civil da população 12+ - país</h2>", criar_tabela_html(dist_estado_civil_12_mais_pais),
  "<h2>7. Fecundidade por grupo de idade</h2>", criar_tabela_html(indicadores_fecundidade_grupo_idade),
  "<h2>8. Mulheres 12+ segundo filhos nascidos vivos</h2>", criar_tabela_html(dist_teve_filho_mulheres_12_mais),
  "<h2>9. Mulheres 12-49 segundo nascimento nos últimos 12 meses</h2>", criar_tabela_html(dist_teve_filho_12m_mulheres_12_49),
  "<h2>10. Gráficos exploratórios</h2>", html_graficos,
  "<h2>11. Arquivos gerados</h2>", criar_tabela_html(dplyr::bind_rows(
    data.frame(produto = "produtos_indicadores_nupcialidade_fecundidade_rds", tipo = "rds", arquivo = arquivo_produtos_36_rds, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE),
    arquivos_csv_gerados,
    data.frame(produto = arquivos_graficos$grafico, tipo = "png", arquivo = arquivos_graficos$arquivo, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE)
  )),
  "<div class='rodape'>Relatório gerado automaticamente pelo script 36_calcular_indicadores_nupcialidade_fecundidade.R.</div>"
)

arquivo_relatorio_36 <- file.path(pasta_ind_nup_fec, paste0("relatorio_indicadores_nupcialidade_fecundidade_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Nupcialidade e fecundidade", corpo_relatorio_36, arquivo_relatorio_36)

arquivo_relatorio_36_relatorios <- file.path(pastas_indicadores$relatorios, paste0("relatorio_indicadores_nupcialidade_fecundidade_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Nupcialidade e fecundidade", corpo_relatorio_36, arquivo_relatorio_36_relatorios)

# ============================================================
# 13. Resumo final
# ============================================================

fim_script_36 <- Sys.time()
duracao_script_36 <- difftime(fim_script_36, inicio_script_36, units = "secs")

resumo_execucao_script_36 <- data.frame(
  id_execucao_indicadores = id_execucao_indicadores,
  script = "36_calcular_indicadores_nupcialidade_fecundidade.R",
  inicio = format(inicio_script_36, "%Y-%m-%d %H:%M:%S"),
  fim = format(fim_script_36, "%Y-%m-%d %H:%M:%S"),
  duracao_segundos = as.numeric(duracao_script_36),
  registros_individuos = nrow(base_nup_fec),
  populacao_residente_preliminar = indicadores_nupcialidade_pais$populacao_residente[1],
  pop_12_mais = indicadores_nupcialidade_pais$pop_12_mais[1],
  mulheres_12_mais = indicadores_fecundidade_pais$mulheres_12_mais[1],
  mulheres_12_49 = indicadores_fecundidade_pais$mulheres_12_49[1],
  arquivo_produtos_rds = arquivo_produtos_36_rds,
  relatorio_html = arquivo_relatorio_36,
  stringsAsFactors = FALSE
)

salvar_csv_seguro(resumo_execucao_script_36, file.path(pasta_ind_nup_fec, paste0("resumo_execucao_script_36_", id_execucao_indicadores, ".csv")))
salvar_rds_seguro(resumo_execucao_script_36, file.path(pasta_ind_nup_fec, paste0("resumo_execucao_script_36_", id_execucao_indicadores, ".rds")))

cat("\nIndicadores preliminares de nupcialidade e fecundidade calculados.\n")
cat("Registros na base individual:", nrow(base_nup_fec), "\n")
cat("População residente preliminar:", indicadores_nupcialidade_pais$populacao_residente[1], "\n")
cat("População 12+:", indicadores_nupcialidade_pais$pop_12_mais[1], "\n")
cat("Mulheres 12+:", indicadores_fecundidade_pais$mulheres_12_mais[1], "\n")
cat("Mulheres 12-49:", indicadores_fecundidade_pais$mulheres_12_49[1], "\n")
cat("Produtos RDS:", arquivo_produtos_36_rds, "\n")
cat("Relatório HTML:", arquivo_relatorio_36, "\n")
cat("Duração:", round(as.numeric(duracao_script_36), 2), "segundos\n")
cat("============================================================\n")
