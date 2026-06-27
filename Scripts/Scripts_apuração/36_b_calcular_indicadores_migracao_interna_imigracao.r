# -*- coding: UTF-8 -*-
# ============================================================
# RGPH4 - Etapa 3: Indicadores derivados preliminares
# Script 36b: Calcular indicadores preliminares de migração interna e imigração internacional
# Arquivo: 36b_calcular_indicadores_migracao_interna_imigracao.R
# ============================================================
# Objetivo:
# - Carregar a configuração da Etapa 3.
# - Reaproveitar a base individual demográfica preparada pelo script 33.
# - Padronizar variáveis de naturalidade, nacionalidade, tempo de residência,
#   residência há um ano, residência atual e residência anterior.
# - Calcular indicadores preliminares de migração interna e imigração internacional.
# - Gerar saídas em RDS, CSV, HTML e gráficos básicos.
#
# Variáveis principais tratadas no dicionário SAR RGPH.xlsx:
# - IND0090: local de nascimento - Guiné-Bissau ou estrangeiro.
# - IND0091: setor de nascimento, quando nasceu na Guiné-Bissau.
# - IND0092: país de nascimento, quando nasceu no estrangeiro.
# - IND0120: nacionalidade.
# - IND0130: país/nacionalidade específica, quando aplicável.
# - IND0150: tipo de resposta do tempo de residência ininterrupta no setor atual.
# - IND0151: número de meses de residência ininterrupta no setor atual.
# - IND0152: número de anos de residência ininterrupta no setor atual.
# - IND0160: local de residência há um ano - Guiné-Bissau, estrangeiro ou neste setor.
# - IND0161: setor de residência há um ano.
# - IND0162: país de residência há um ano.
# - IND0163: local de residência atual, quando aplicável.
# - IND0164: setor de residência atual, quando aplicável.
# - IND0165: país de residência atual, quando aplicável.
# - IND0166: local de residência antes de se mudar para cá.
# - IND0167: setor de residência anterior.
# - IND0168: país de residência anterior.
# - IND0170: tipo de localidade anterior - tabanca/acampamento ou cidade.
# - IND0171: outro tipo de localidade anterior.
#
# Observação metodológica:
# Os indicadores produzidos neste script são preliminares, internos e não oficiais.
# Eles servem para controle de qualidade, avaliação da coleta, sala de veille e
# coordenação técnica. Não substituem os resultados finais editados e imputados.
# ============================================================

options(stringsAsFactors = FALSE, scipen = 999, encoding = "UTF-8", warn = 1)

inicio_script_36b <- Sys.time()

cat("============================================================\n")
cat("RGPH4 - Etapa 3: Script 36b - Migração interna e imigração internacional\n")
cat("Início:", format(inicio_script_36b, "%Y-%m-%d %H:%M:%S"), "\n")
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

pacotes_obrigatorios_36b <- c("dplyr", "readr", "stringr", "tidyr")
pacotes_ausentes_36b <- pacotes_obrigatorios_36b[
  !vapply(pacotes_obrigatorios_36b, requireNamespace, logical(1), quietly = TRUE)
]

if (length(pacotes_ausentes_36b) > 0) {
  stop(
    "Pacotes obrigatórios ausentes para o script 36b: ",
    paste(pacotes_ausentes_36b, collapse = ", "),
    ". Instale com install.packages(c(",
    paste(sprintf('"%s"', pacotes_ausentes_36b), collapse = ", "),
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

remover_acentos_36b <- function(x) {
  x <- as.character(x)
  y <- suppressWarnings(iconv(x, from = "", to = "ASCII//TRANSLIT"))
  y[is.na(y)] <- x[is.na(y)]
  y
}

normalizar_categoria_36b <- function(x) {
  x <- as.character(x)
  x <- remover_acentos_36b(x)
  x <- toupper(trimws(x))
  x <- gsub("[[:space:]]+", "_", x)
  x <- gsub("[^A-Z0-9_]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x[x == "" | is.na(x)] <- NA_character_
  x
}

padronizar_texto_36b <- function(x) {
  x <- as.character(x)
  x <- trimws(x)
  x <- gsub("[[:space:]]+", " ", x)
  x[x == "" | is.na(x)] <- NA_character_
  x
}

valor_vazio_36b <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

como_numero_36b <- function(x) {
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

coalesce_colunas_36b <- function(df, candidatas, padrao = NA_character_) {
  candidatas <- candidatas[candidatas %in% names(df)]
  if (length(candidatas) == 0) return(rep(padrao, nrow(df)))

  x <- as.character(df[[candidatas[1]]])

  if (length(candidatas) > 1) {
    for (col in candidatas[-1]) {
      vazio <- valor_vazio_36b(x)
      x[vazio] <- as.character(df[[col]][vazio])
    }
  }

  x[valor_vazio_36b(x)] <- NA_character_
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

corrigir_inf_nan_36b <- function(df) {
  df[] <- lapply(df, function(x) {
    if (is.numeric(x)) x[is.nan(x) | is.infinite(x)] <- NA_real_
    x
  })
  df
}

# ============================================================
# 4. Carregar base individual
# ============================================================

carregar_base_individuos_para_migracao <- function() {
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
    "Não foi possível localizar a base individual para o script 36b. ",
    "Execute antes os scripts 32 e 33.",
    call. = FALSE
  )
}

base_migracao <- carregar_base_individuos_para_migracao()
if (nrow(base_migracao) == 0) stop("A base individual carregada está vazia.", call. = FALSE)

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

candidatas_migracao <- list(
  local_nascimento = c("LOCAL_NASCIMENTO_INDICADOR", "IND0090"),
  setor_nascimento = c("SETOR_NASCIMENTO_INDICADOR", "IND0091"),
  pais_nascimento = c("PAIS_NASCIMENTO_INDICADOR", "IND0092"),
  nacionalidade_tipo = c("NACIONALIDADE_TIPO_INDICADOR", "NACIONALIDADE_INDICADOR", "IND0120"),
  nacionalidade_pais = c("NACIONALIDADE_PAIS_INDICADOR", "PAIS_NACIONALIDADE_INDICADOR", "IND0130"),
  tempo_residencia_tipo = c("TEMPO_RESIDENCIA_TIPO_INDICADOR", "IND0150"),
  tempo_residencia_meses = c("TEMPO_RESIDENCIA_MESES_INDICADOR", "IND0151"),
  tempo_residencia_anos = c("TEMPO_RESIDENCIA_ANOS_INDICADOR", "IND0152"),
  residencia_1ano_tipo = c("RESIDENCIA_1ANO_TIPO_INDICADOR", "IND0160"),
  residencia_1ano_setor = c("RESIDENCIA_1ANO_SETOR_INDICADOR", "IND0161"),
  residencia_1ano_pais = c("RESIDENCIA_1ANO_PAIS_INDICADOR", "IND0162"),
  residencia_atual_tipo = c("RESIDENCIA_ATUAL_TIPO_INDICADOR", "IND0163"),
  residencia_atual_setor = c("RESIDENCIA_ATUAL_SETOR_INDICADOR", "IND0164"),
  residencia_atual_pais = c("RESIDENCIA_ATUAL_PAIS_INDICADOR", "IND0165"),
  residencia_anterior_tipo = c("RESIDENCIA_ANTERIOR_TIPO_INDICADOR", "IND0166"),
  residencia_anterior_setor = c("RESIDENCIA_ANTERIOR_SETOR_INDICADOR", "IND0167"),
  residencia_anterior_pais = c("RESIDENCIA_ANTERIOR_PAIS_INDICADOR", "IND0168"),
  tipo_localidade_anterior = c("TIPO_LOCALIDADE_ANTERIOR_INDICADOR", "IND0170"),
  tipo_localidade_anterior_outro = c("TIPO_LOCALIDADE_ANTERIOR_OUTRO_INDICADOR", "IND0171")
)

recodificar_sexo_36b <- function(x) {
  y <- normalizar_categoria_36b(x)
  dplyr::case_when(
    y %in% c("1", "M", "MASC", "MASCULINO", "HOMEM", "H") ~ "Masculino",
    y %in% c("2", "F", "FEM", "FEMININO", "MULHER") ~ "Feminino",
    is.na(y) ~ "Não informado",
    TRUE ~ "Outro/ignorado"
  )
}

recodificar_condicao_pop_36b <- function(x) {
  y <- normalizar_categoria_36b(x)
  dplyr::case_when(
    y %in% c("RESIDENTE_PRESENTE", "PRESENTE", "RP", "1_RESIDENTE_PRESENTE") ~ "Residente presente",
    y %in% c("RESIDENTE_AUSENTE", "AUSENTE", "RA", "2_RESIDENTE_AUSENTE") ~ "Residente ausente",
    y %in% c("RESIDENTE_PRESENCA_NAO_INFORMADA", "RESIDENTE", "RESIDENTE_HABITUAL") ~ "Residente - presença não informada",
    y %in% c("VISITANTE", "NAO_RESIDENTE", "V", "3_VISITANTE") ~ "Visitante",
    is.na(y) ~ "Não classificado",
    TRUE ~ as.character(x)
  )
}

recodificar_guinebissau_estrangeiro_36b <- function(x) {
  y <- normalizar_categoria_36b(x)
  dplyr::case_when(
    y %in% c("1", "GUINE_BISSAU", "GUINE-BISSAU", "GB", "GUINEENSE") ~ "Guiné-Bissau",
    y %in% c("2", "ESTRANGEIRO", "ESTRANGEIRA", "OUTRO_PAIS", "FORA_DA_GUINE_BISSAU") ~ "Estrangeiro",
    y %in% c("3", "NESTE_SECTOR", "NESTE_SETOR", "MESMO_SECTOR", "MESMO_SETOR") ~ "Neste setor",
    y %in% c("8", "9", "88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO") ~ "Não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_nacionalidade_36b <- function(x) {
  y <- normalizar_categoria_36b(x)
  dplyr::case_when(
    y %in% c("1") ~ "Só Guiné-Bissau",
    y %in% c("2") ~ "Guineense com dupla nacionalidade",
    y %in% c("3") ~ "Estrangeira",
    y %in% c("4") ~ "Naturalizado(a)",
    y %in% c("5") ~ "Apátrida",
    y %in% c("8", "9", "88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO") ~ "Não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_tempo_residencia_tipo_36b <- function(x) {
  y <- normalizar_categoria_36b(x)
  dplyr::case_when(
    y %in% c("1") ~ "Número de meses",
    y %in% c("2") ~ "Número de anos",
    y %in% c("3") ~ "Sempre viveu",
    y %in% c("8", "9", "88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO") ~ "Não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_tipo_localidade_anterior_36b <- function(x) {
  y <- normalizar_categoria_36b(x)
  dplyr::case_when(
    y %in% c("1") ~ "Tabanca/Acampamento",
    y %in% c("2") ~ "Cidade",
    y %in% c("8", "9", "88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO") ~ "Não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

# ============================================================
# 6. Preparar base de migração
# ============================================================

base_migracao$IDADE_INDICADOR <- como_numero_36b(coalesce_colunas_36b(base_migracao, candidatas_basicas$idade))
base_migracao$SEXO_INDICADOR <- recodificar_sexo_36b(coalesce_colunas_36b(base_migracao, candidatas_basicas$sexo))
base_migracao$CONDICAO_POPULACAO_INDICADOR <- recodificar_condicao_pop_36b(coalesce_colunas_36b(base_migracao, candidatas_basicas$condicao_populacao))
base_migracao$COD_REGIAO_INDICADOR <- coalesce_colunas_36b(base_migracao, candidatas_basicas$cod_regiao, "Não informado")
base_migracao$COD_SETOR_INDICADOR <- coalesce_colunas_36b(base_migracao, candidatas_basicas$cod_setor, "Não informado")
base_migracao$COD_DR_INDICADOR <- coalesce_colunas_36b(base_migracao, candidatas_basicas$cod_dr, "Não informado")
base_migracao$MEIO_INDICADOR <- coalesce_colunas_36b(base_migracao, candidatas_basicas$meio, "Não informado")

base_migracao$LOCAL_NASCIMENTO_INDICADOR <- recodificar_guinebissau_estrangeiro_36b(coalesce_colunas_36b(base_migracao, candidatas_migracao$local_nascimento))
base_migracao$SETOR_NASCIMENTO_INDICADOR <- coalesce_colunas_36b(base_migracao, candidatas_migracao$setor_nascimento)
base_migracao$PAIS_NASCIMENTO_INDICADOR <- padronizar_texto_36b(coalesce_colunas_36b(base_migracao, candidatas_migracao$pais_nascimento))
base_migracao$NACIONALIDADE_TIPO_INDICADOR <- recodificar_nacionalidade_36b(coalesce_colunas_36b(base_migracao, candidatas_migracao$nacionalidade_tipo))
base_migracao$NACIONALIDADE_PAIS_INDICADOR <- padronizar_texto_36b(coalesce_colunas_36b(base_migracao, candidatas_migracao$nacionalidade_pais))

base_migracao$TEMPO_RESIDENCIA_TIPO_INDICADOR <- recodificar_tempo_residencia_tipo_36b(coalesce_colunas_36b(base_migracao, candidatas_migracao$tempo_residencia_tipo))
base_migracao$TEMPO_RESIDENCIA_MESES_INDICADOR <- como_numero_36b(coalesce_colunas_36b(base_migracao, candidatas_migracao$tempo_residencia_meses))
base_migracao$TEMPO_RESIDENCIA_ANOS_INDICADOR <- como_numero_36b(coalesce_colunas_36b(base_migracao, candidatas_migracao$tempo_residencia_anos))
base_migracao$TEMPO_RESIDENCIA_ANOS_DERIVADO <- dplyr::case_when(
  base_migracao$TEMPO_RESIDENCIA_TIPO_INDICADOR == "Número de meses" & !is.na(base_migracao$TEMPO_RESIDENCIA_MESES_INDICADOR) ~ base_migracao$TEMPO_RESIDENCIA_MESES_INDICADOR / 12,
  base_migracao$TEMPO_RESIDENCIA_TIPO_INDICADOR == "Número de anos" & !is.na(base_migracao$TEMPO_RESIDENCIA_ANOS_INDICADOR) ~ base_migracao$TEMPO_RESIDENCIA_ANOS_INDICADOR,
  TRUE ~ NA_real_
)

base_migracao$RESIDENCIA_1ANO_TIPO_INDICADOR <- recodificar_guinebissau_estrangeiro_36b(coalesce_colunas_36b(base_migracao, candidatas_migracao$residencia_1ano_tipo))
base_migracao$RESIDENCIA_1ANO_SETOR_INDICADOR <- coalesce_colunas_36b(base_migracao, candidatas_migracao$residencia_1ano_setor)
base_migracao$RESIDENCIA_1ANO_PAIS_INDICADOR <- padronizar_texto_36b(coalesce_colunas_36b(base_migracao, candidatas_migracao$residencia_1ano_pais))

base_migracao$RESIDENCIA_ATUAL_TIPO_INDICADOR <- recodificar_guinebissau_estrangeiro_36b(coalesce_colunas_36b(base_migracao, candidatas_migracao$residencia_atual_tipo))
base_migracao$RESIDENCIA_ATUAL_SETOR_INDICADOR <- coalesce_colunas_36b(base_migracao, candidatas_migracao$residencia_atual_setor)
base_migracao$RESIDENCIA_ATUAL_PAIS_INDICADOR <- padronizar_texto_36b(coalesce_colunas_36b(base_migracao, candidatas_migracao$residencia_atual_pais))

base_migracao$RESIDENCIA_ANTERIOR_TIPO_INDICADOR <- recodificar_guinebissau_estrangeiro_36b(coalesce_colunas_36b(base_migracao, candidatas_migracao$residencia_anterior_tipo))
base_migracao$RESIDENCIA_ANTERIOR_SETOR_INDICADOR <- coalesce_colunas_36b(base_migracao, candidatas_migracao$residencia_anterior_setor)
base_migracao$RESIDENCIA_ANTERIOR_PAIS_INDICADOR <- padronizar_texto_36b(coalesce_colunas_36b(base_migracao, candidatas_migracao$residencia_anterior_pais))
base_migracao$TIPO_LOCALIDADE_ANTERIOR_INDICADOR <- recodificar_tipo_localidade_anterior_36b(coalesce_colunas_36b(base_migracao, candidatas_migracao$tipo_localidade_anterior))
base_migracao$TIPO_LOCALIDADE_ANTERIOR_OUTRO_INDICADOR <- padronizar_texto_36b(coalesce_colunas_36b(base_migracao, candidatas_migracao$tipo_localidade_anterior_outro))

base_migracao$FLAG_RESIDENTE <- base_migracao$CONDICAO_POPULACAO_INDICADOR %in% c(
  "Residente presente", "Residente ausente", "Residente - presença não informada"
)
base_migracao$FLAG_IDADE_VALIDA <- !is.na(base_migracao$IDADE_INDICADOR) & base_migracao$IDADE_INDICADOR >= 0 & base_migracao$IDADE_INDICADOR <= 130
base_migracao$FLAG_1_MAIS <- base_migracao$FLAG_IDADE_VALIDA & base_migracao$IDADE_INDICADOR >= 1
base_migracao$FLAG_NASCIDO_ESTRANGEIRO <- base_migracao$LOCAL_NASCIMENTO_INDICADOR == "Estrangeiro"
base_migracao$FLAG_NASCIDO_GB <- base_migracao$LOCAL_NASCIMENTO_INDICADOR == "Guiné-Bissau"
base_migracao$FLAG_NACIONALIDADE_ESTRANGEIRA <- base_migracao$NACIONALIDADE_TIPO_INDICADOR == "Estrangeira"
base_migracao$FLAG_DUPLA_NACIONALIDADE <- base_migracao$NACIONALIDADE_TIPO_INDICADOR == "Guineense com dupla nacionalidade"
base_migracao$FLAG_NATURALIZADO <- base_migracao$NACIONALIDADE_TIPO_INDICADOR == "Naturalizado(a)"
base_migracao$FLAG_APATRIDA <- base_migracao$NACIONALIDADE_TIPO_INDICADOR == "Apátrida"
base_migracao$FLAG_IMIGRANTE_ESTOQUE <- base_migracao$FLAG_NASCIDO_ESTRANGEIRO | base_migracao$FLAG_NACIONALIDADE_ESTRANGEIRA | base_migracao$FLAG_NATURALIZADO
base_migracao$FLAG_RESIDIA_EXTERIOR_1ANO <- base_migracao$RESIDENCIA_1ANO_TIPO_INDICADOR == "Estrangeiro"
base_migracao$FLAG_RESIDIA_OUTRO_SETOR_1ANO <- base_migracao$RESIDENCIA_1ANO_TIPO_INDICADOR == "Guiné-Bissau"
base_migracao$FLAG_RESIDIA_NESTE_SETOR_1ANO <- base_migracao$RESIDENCIA_1ANO_TIPO_INDICADOR == "Neste setor"
base_migracao$FLAG_MIGRANTE_INTERNO_1ANO <- base_migracao$FLAG_RESIDIA_OUTRO_SETOR_1ANO
base_migracao$FLAG_IMIGRANTE_INTERNACIONAL_1ANO <- base_migracao$FLAG_RESIDIA_EXTERIOR_1ANO
base_migracao$FLAG_RESIDENCIA_ANTERIOR_EXTERIOR <- base_migracao$RESIDENCIA_ANTERIOR_TIPO_INDICADOR == "Estrangeiro"
base_migracao$FLAG_RESIDENCIA_ANTERIOR_OUTRO_SETOR <- base_migracao$RESIDENCIA_ANTERIOR_TIPO_INDICADOR == "Guiné-Bissau"
base_migracao$FLAG_SEMPRE_VIVEU_SETOR <- base_migracao$TEMPO_RESIDENCIA_TIPO_INDICADOR == "Sempre viveu"
base_migracao$FLAG_TEMPO_RESIDENCIA_VALIDO <- !is.na(base_migracao$TEMPO_RESIDENCIA_ANOS_DERIVADO) & base_migracao$TEMPO_RESIDENCIA_ANOS_DERIVADO >= 0 & base_migracao$TEMPO_RESIDENCIA_ANOS_DERIVADO <= 130

base_migracao$GRUPO_TEMPO_RESIDENCIA <- dplyr::case_when(
  base_migracao$FLAG_SEMPRE_VIVEU_SETOR ~ "Sempre viveu",
  base_migracao$FLAG_TEMPO_RESIDENCIA_VALIDO & base_migracao$TEMPO_RESIDENCIA_ANOS_DERIVADO < 1 ~ "Menos de 1 ano",
  base_migracao$FLAG_TEMPO_RESIDENCIA_VALIDO & base_migracao$TEMPO_RESIDENCIA_ANOS_DERIVADO >= 1 & base_migracao$TEMPO_RESIDENCIA_ANOS_DERIVADO < 5 ~ "1-4 anos",
  base_migracao$FLAG_TEMPO_RESIDENCIA_VALIDO & base_migracao$TEMPO_RESIDENCIA_ANOS_DERIVADO >= 5 & base_migracao$TEMPO_RESIDENCIA_ANOS_DERIVADO < 10 ~ "5-9 anos",
  base_migracao$FLAG_TEMPO_RESIDENCIA_VALIDO & base_migracao$TEMPO_RESIDENCIA_ANOS_DERIVADO >= 10 ~ "10 anos ou mais",
  TRUE ~ "Não informado"
)

base_migracao$GRUPO_IDADE_MIGRACAO <- dplyr::case_when(
  base_migracao$FLAG_IDADE_VALIDA & base_migracao$IDADE_INDICADOR <= 4 ~ "0-4",
  base_migracao$FLAG_IDADE_VALIDA & base_migracao$IDADE_INDICADOR >= 5 & base_migracao$IDADE_INDICADOR <= 14 ~ "5-14",
  base_migracao$FLAG_IDADE_VALIDA & base_migracao$IDADE_INDICADOR >= 15 & base_migracao$IDADE_INDICADOR <= 24 ~ "15-24",
  base_migracao$FLAG_IDADE_VALIDA & base_migracao$IDADE_INDICADOR >= 25 & base_migracao$IDADE_INDICADOR <= 34 ~ "25-34",
  base_migracao$FLAG_IDADE_VALIDA & base_migracao$IDADE_INDICADOR >= 35 & base_migracao$IDADE_INDICADOR <= 49 ~ "35-49",
  base_migracao$FLAG_IDADE_VALIDA & base_migracao$IDADE_INDICADOR >= 50 & base_migracao$IDADE_INDICADOR <= 64 ~ "50-64",
  base_migracao$FLAG_IDADE_VALIDA & base_migracao$IDADE_INDICADOR >= 65 ~ "65+",
  TRUE ~ "Idade não informada"
)

# ============================================================
# 7. Diagnóstico de variáveis detectadas
# ============================================================

variaveis_migracao_detectadas <- data.frame(
  bloco = names(candidatas_migracao),
  variaveis_encontradas = vapply(candidatas_migracao, function(v) {
    enc <- v[v %in% names(base_migracao)]
    if (length(enc) == 0) "Nenhuma" else paste(enc, collapse = "; ")
  }, character(1)),
  primeira_usada = vapply(candidatas_migracao, function(v) {
    enc <- v[v %in% names(base_migracao)]
    if (length(enc) == 0) NA_character_ else enc[1]
  }, character(1)),
  stringsAsFactors = FALSE
)

# ============================================================
# 8. Funções de cálculo dos indicadores de migração
# ============================================================

calcular_metricas_migracao <- function(df, grupo_cols = NULL, nivel = "País") {
  df_res <- df |> dplyr::filter(.data$FLAG_RESIDENTE)
  grupo_cols <- if (is.null(grupo_cols)) character() else grupo_cols[grupo_cols %in% names(df_res)]

  resumir <- function(data) {
    data |>
      dplyr::summarise(
        populacao_residente = dplyr::n(),
        residentes_idade_valida = sum(.data$FLAG_IDADE_VALIDA, na.rm = TRUE),
        residentes_1_mais = sum(.data$FLAG_1_MAIS, na.rm = TRUE),
        nascidos_gb = sum(.data$FLAG_NASCIDO_GB, na.rm = TRUE),
        nascidos_estrangeiro = sum(.data$FLAG_NASCIDO_ESTRANGEIRO, na.rm = TRUE),
        nacionalidade_estrangeira = sum(.data$FLAG_NACIONALIDADE_ESTRANGEIRA, na.rm = TRUE),
        dupla_nacionalidade = sum(.data$FLAG_DUPLA_NACIONALIDADE, na.rm = TRUE),
        naturalizados = sum(.data$FLAG_NATURALIZADO, na.rm = TRUE),
        apatridas = sum(.data$FLAG_APATRIDA, na.rm = TRUE),
        imigrantes_estoque = sum(.data$FLAG_IMIGRANTE_ESTOQUE, na.rm = TRUE),
        residiam_neste_setor_1ano = sum(.data$FLAG_1_MAIS & .data$FLAG_RESIDIA_NESTE_SETOR_1ANO, na.rm = TRUE),
        migrantes_internos_1ano = sum(.data$FLAG_1_MAIS & .data$FLAG_MIGRANTE_INTERNO_1ANO, na.rm = TRUE),
        imigrantes_internacionais_1ano = sum(.data$FLAG_1_MAIS & .data$FLAG_IMIGRANTE_INTERNACIONAL_1ANO, na.rm = TRUE),
        residencia_1ano_informada = sum(.data$FLAG_1_MAIS & .data$RESIDENCIA_1ANO_TIPO_INDICADOR %in% c("Guiné-Bissau", "Estrangeiro", "Neste setor"), na.rm = TRUE),
        residencia_anterior_exterior = sum(.data$FLAG_RESIDENCIA_ANTERIOR_EXTERIOR, na.rm = TRUE),
        residencia_anterior_outro_setor = sum(.data$FLAG_RESIDENCIA_ANTERIOR_OUTRO_SETOR, na.rm = TRUE),
        sempre_viveu_setor = sum(.data$FLAG_SEMPRE_VIVEU_SETOR, na.rm = TRUE),
        tempo_residencia_valido = sum(.data$FLAG_TEMPO_RESIDENCIA_VALIDO, na.rm = TRUE),
        tempo_residencia_medio = mean(.data$TEMPO_RESIDENCIA_ANOS_DERIVADO[.data$FLAG_TEMPO_RESIDENCIA_VALIDO], na.rm = TRUE),
        tempo_residencia_mediano = stats::median(.data$TEMPO_RESIDENCIA_ANOS_DERIVADO[.data$FLAG_TEMPO_RESIDENCIA_VALIDO], na.rm = TRUE),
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
      prop_nascidos_estrangeiro = safe_div(.data$nascidos_estrangeiro, .data$populacao_residente, 100),
      prop_nacionalidade_estrangeira = safe_div(.data$nacionalidade_estrangeira, .data$populacao_residente, 100),
      prop_dupla_nacionalidade = safe_div(.data$dupla_nacionalidade, .data$populacao_residente, 100),
      prop_imigrantes_estoque = safe_div(.data$imigrantes_estoque, .data$populacao_residente, 100),
      taxa_migracao_interna_1ano_por_mil = safe_div(.data$migrantes_internos_1ano, .data$residentes_1_mais, 1000),
      taxa_imigracao_internacional_1ano_por_mil = safe_div(.data$imigrantes_internacionais_1ano, .data$residentes_1_mais, 1000),
      prop_residencia_1ano_informada = safe_div(.data$residencia_1ano_informada, .data$residentes_1_mais, 100),
      prop_migrantes_internos_1ano = safe_div(.data$migrantes_internos_1ano, .data$residencia_1ano_informada, 100),
      prop_imigrantes_internacionais_1ano = safe_div(.data$imigrantes_internacionais_1ano, .data$residencia_1ano_informada, 100),
      prop_residiam_neste_setor_1ano = safe_div(.data$residiam_neste_setor_1ano, .data$residencia_1ano_informada, 100),
      prop_sempre_viveu_setor = safe_div(.data$sempre_viveu_setor, .data$populacao_residente, 100),
      tipo_resultado = "Preliminar - não oficial"
    ) |>
    corrigir_inf_nan_36b()
}

calcular_distribuicao_migracao <- function(df, grupo_cols = NULL, var, nivel, filtro_logico = NULL, top_n = Inf) {
  if (!var %in% names(df)) return(data.frame())

  df_res <- df |> dplyr::filter(.data$FLAG_RESIDENTE)
  if (!is.null(filtro_logico)) df_res <- df_res[filtro_logico(df_res), , drop = FALSE]

  df_res <- df_res |> dplyr::mutate(CATEGORIA = as.character(.data[[var]]))
  df_res$CATEGORIA[is.na(df_res$CATEGORIA) | trimws(df_res$CATEGORIA) == ""] <- "Não informado"

  grupo_cols <- if (is.null(grupo_cols)) character() else grupo_cols[grupo_cols %in% names(df_res)]

  if (length(grupo_cols) == 0) {
    out <- df_res |>
      dplyr::count(.data$CATEGORIA, name = "frequencia") |>
      dplyr::arrange(dplyr::desc(.data$frequencia), .data$CATEGORIA) |>
      dplyr::mutate(total = sum(.data$frequencia), percentual = safe_div(.data$frequencia, .data$total, 100)) |>
      dplyr::mutate(nivel_agregacao = nivel, variavel = var, .before = 1)

    if (is.finite(top_n)) out <- out |> dplyr::slice_head(n = top_n)
  } else {
    out <- df_res |>
      dplyr::group_by(dplyr::across(dplyr::all_of(grupo_cols)), .data$CATEGORIA) |>
      dplyr::summarise(frequencia = dplyr::n(), .groups = "drop_last") |>
      dplyr::mutate(total = sum(.data$frequencia), percentual = safe_div(.data$frequencia, .data$total, 100)) |>
      dplyr::arrange(dplyr::across(dplyr::all_of(grupo_cols)), dplyr::desc(.data$frequencia), .data$CATEGORIA) |>
      dplyr::ungroup() |>
      dplyr::mutate(nivel_agregacao = nivel, variavel = var, .before = 1)

    if (is.finite(top_n)) {
      out <- out |>
        dplyr::group_by(dplyr::across(dplyr::all_of(grupo_cols))) |>
        dplyr::slice_head(n = top_n) |>
        dplyr::ungroup()
    }
  }

  out |> dplyr::mutate(tipo_resultado = "Preliminar - não oficial")
}

# ============================================================
# 9. Calcular produtos
# ============================================================

indicadores_migracao_pais <- calcular_metricas_migracao(base_migracao, NULL, "País")
indicadores_migracao_regiao <- calcular_metricas_migracao(base_migracao, c("COD_REGIAO_INDICADOR"), "Região")
indicadores_migracao_setor <- calcular_metricas_migracao(base_migracao, c("COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR"), "Setor")
indicadores_migracao_dr <- calcular_metricas_migracao(base_migracao, c("COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR", "COD_DR_INDICADOR"), "DR")
indicadores_migracao_meio <- calcular_metricas_migracao(base_migracao, c("MEIO_INDICADOR"), "Meio urbano/rural")
indicadores_migracao_sexo <- calcular_metricas_migracao(base_migracao, c("SEXO_INDICADOR"), "Sexo")
indicadores_migracao_grupo_idade <- calcular_metricas_migracao(base_migracao, c("GRUPO_IDADE_MIGRACAO"), "Grupo de idade")
indicadores_migracao_regiao_sexo <- calcular_metricas_migracao(base_migracao, c("COD_REGIAO_INDICADOR", "SEXO_INDICADOR"), "Região x sexo")

indicadores_migracao_consolidados <- dplyr::bind_rows(
  indicadores_migracao_pais,
  indicadores_migracao_regiao,
  indicadores_migracao_setor,
  indicadores_migracao_dr,
  indicadores_migracao_meio,
  indicadores_migracao_sexo,
  indicadores_migracao_grupo_idade,
  indicadores_migracao_regiao_sexo
)

dist_local_nascimento <- calcular_distribuicao_migracao(base_migracao, NULL, "LOCAL_NASCIMENTO_INDICADOR", "País")
dist_nacionalidade <- calcular_distribuicao_migracao(base_migracao, NULL, "NACIONALIDADE_TIPO_INDICADOR", "País")
dist_residencia_1ano <- calcular_distribuicao_migracao(base_migracao, NULL, "RESIDENCIA_1ANO_TIPO_INDICADOR", "País - população 1+", function(d) d$FLAG_1_MAIS)
dist_residencia_anterior <- calcular_distribuicao_migracao(base_migracao, NULL, "RESIDENCIA_ANTERIOR_TIPO_INDICADOR", "País")
dist_tempo_residencia <- calcular_distribuicao_migracao(base_migracao, NULL, "GRUPO_TEMPO_RESIDENCIA", "País")
dist_tipo_localidade_anterior <- calcular_distribuicao_migracao(base_migracao, NULL, "TIPO_LOCALIDADE_ANTERIOR_INDICADOR", "País")

top_pais_nascimento <- calcular_distribuicao_migracao(
  base_migracao,
  NULL,
  "PAIS_NASCIMENTO_INDICADOR",
  "Nascidos no estrangeiro - país de nascimento",
  function(d) d$FLAG_NASCIDO_ESTRANGEIRO,
  top_n = 50
)

top_pais_nacionalidade <- calcular_distribuicao_migracao(
  base_migracao,
  NULL,
  "NACIONALIDADE_PAIS_INDICADOR",
  "Nacionalidade estrangeira/dupla/naturalizada - país",
  function(d) d$FLAG_NACIONALIDADE_ESTRANGEIRA | d$FLAG_DUPLA_NACIONALIDADE | d$FLAG_NATURALIZADO,
  top_n = 50
)

top_pais_residencia_1ano <- calcular_distribuicao_migracao(
  base_migracao,
  NULL,
  "RESIDENCIA_1ANO_PAIS_INDICADOR",
  "Imigrantes internacionais recentes - país de residência há um ano",
  function(d) d$FLAG_IMIGRANTE_INTERNACIONAL_1ANO,
  top_n = 50
)

top_setor_residencia_1ano <- calcular_distribuicao_migracao(
  base_migracao,
  NULL,
  "RESIDENCIA_1ANO_SETOR_INDICADOR",
  "Migrantes internos recentes - setor de residência há um ano",
  function(d) d$FLAG_MIGRANTE_INTERNO_1ANO,
  top_n = 100
)

top_pais_residencia_anterior <- calcular_distribuicao_migracao(
  base_migracao,
  NULL,
  "RESIDENCIA_ANTERIOR_PAIS_INDICADOR",
  "Residentes com residência anterior no estrangeiro - país",
  function(d) d$FLAG_RESIDENCIA_ANTERIOR_EXTERIOR,
  top_n = 50
)

top_setor_residencia_anterior <- calcular_distribuicao_migracao(
  base_migracao,
  NULL,
  "RESIDENCIA_ANTERIOR_SETOR_INDICADOR",
  "Residentes com residência anterior em outro setor - setor",
  function(d) d$FLAG_RESIDENCIA_ANTERIOR_OUTRO_SETOR,
  top_n = 100
)

diagnostico_base_migracao <- data.frame(
  indicador = c(
    "Registros na base individual",
    "População residente preliminar",
    "Residentes com idade válida",
    "Residentes 1+",
    "Residentes nascidos no estrangeiro",
    "Residentes com nacionalidade estrangeira",
    "Residentes com dupla nacionalidade",
    "Residentes naturalizados",
    "Residentes apátridas",
    "Imigrantes de estoque preliminares",
    "Residentes 1+ com residência há um ano informada",
    "Migrantes internos recentes - residência há um ano em outro setor da Guiné-Bissau",
    "Imigrantes internacionais recentes - residência há um ano no estrangeiro",
    "Residentes que sempre viveram no setor atual",
    "Residentes com tempo de residência válido"
  ),
  valor = c(
    nrow(base_migracao),
    sum(base_migracao$FLAG_RESIDENTE, na.rm = TRUE),
    sum(base_migracao$FLAG_RESIDENTE & base_migracao$FLAG_IDADE_VALIDA, na.rm = TRUE),
    sum(base_migracao$FLAG_RESIDENTE & base_migracao$FLAG_1_MAIS, na.rm = TRUE),
    sum(base_migracao$FLAG_RESIDENTE & base_migracao$FLAG_NASCIDO_ESTRANGEIRO, na.rm = TRUE),
    sum(base_migracao$FLAG_RESIDENTE & base_migracao$FLAG_NACIONALIDADE_ESTRANGEIRA, na.rm = TRUE),
    sum(base_migracao$FLAG_RESIDENTE & base_migracao$FLAG_DUPLA_NACIONALIDADE, na.rm = TRUE),
    sum(base_migracao$FLAG_RESIDENTE & base_migracao$FLAG_NATURALIZADO, na.rm = TRUE),
    sum(base_migracao$FLAG_RESIDENTE & base_migracao$FLAG_APATRIDA, na.rm = TRUE),
    sum(base_migracao$FLAG_RESIDENTE & base_migracao$FLAG_IMIGRANTE_ESTOQUE, na.rm = TRUE),
    sum(base_migracao$FLAG_RESIDENTE & base_migracao$FLAG_1_MAIS & base_migracao$RESIDENCIA_1ANO_TIPO_INDICADOR %in% c("Guiné-Bissau", "Estrangeiro", "Neste setor"), na.rm = TRUE),
    sum(base_migracao$FLAG_RESIDENTE & base_migracao$FLAG_1_MAIS & base_migracao$FLAG_MIGRANTE_INTERNO_1ANO, na.rm = TRUE),
    sum(base_migracao$FLAG_RESIDENTE & base_migracao$FLAG_1_MAIS & base_migracao$FLAG_IMIGRANTE_INTERNACIONAL_1ANO, na.rm = TRUE),
    sum(base_migracao$FLAG_RESIDENTE & base_migracao$FLAG_SEMPRE_VIVEU_SETOR, na.rm = TRUE),
    sum(base_migracao$FLAG_RESIDENTE & base_migracao$FLAG_TEMPO_RESIDENCIA_VALIDO, na.rm = TRUE)
  ),
  stringsAsFactors = FALSE
) |>
  dplyr::mutate(
    percentual_sobre_base = safe_div(.data$valor, nrow(base_migracao), 100),
    tipo_resultado = "Diagnóstico preliminar"
  ) |>
  corrigir_inf_nan_36b()

# ============================================================
# 10. Salvar produtos
# ============================================================

pasta_ind_migracao <- if (exists("pastas_indicadores", inherits = TRUE) && "indicadores_migracao" %in% names(pastas_indicadores)) {
  criar_pasta(pastas_indicadores$indicadores_migracao)
} else {
  criar_pasta(file.path(pasta_raiz, "output_indicadores_preliminares_rgph4", "indicadores_migracao"))
}

pasta_graficos <- criar_pasta(pastas_indicadores$graficos)

produtos_migracao <- list(
  base_migracao = base_migracao,
  variaveis_migracao_detectadas = variaveis_migracao_detectadas,
  diagnostico_base_migracao = diagnostico_base_migracao,
  indicadores_migracao_pais = indicadores_migracao_pais,
  indicadores_migracao_regiao = indicadores_migracao_regiao,
  indicadores_migracao_setor = indicadores_migracao_setor,
  indicadores_migracao_dr = indicadores_migracao_dr,
  indicadores_migracao_meio = indicadores_migracao_meio,
  indicadores_migracao_sexo = indicadores_migracao_sexo,
  indicadores_migracao_grupo_idade = indicadores_migracao_grupo_idade,
  indicadores_migracao_regiao_sexo = indicadores_migracao_regiao_sexo,
  indicadores_migracao_consolidados = indicadores_migracao_consolidados,
  dist_local_nascimento = dist_local_nascimento,
  dist_nacionalidade = dist_nacionalidade,
  dist_residencia_1ano = dist_residencia_1ano,
  dist_residencia_anterior = dist_residencia_anterior,
  dist_tempo_residencia = dist_tempo_residencia,
  dist_tipo_localidade_anterior = dist_tipo_localidade_anterior,
  top_pais_nascimento = top_pais_nascimento,
  top_pais_nacionalidade = top_pais_nacionalidade,
  top_pais_residencia_1ano = top_pais_residencia_1ano,
  top_setor_residencia_1ano = top_setor_residencia_1ano,
  top_pais_residencia_anterior = top_pais_residencia_anterior,
  top_setor_residencia_anterior = top_setor_residencia_anterior
)

arquivo_produtos_36b_rds <- file.path(pasta_ind_migracao, paste0("produtos_indicadores_migracao_", id_execucao_indicadores, ".rds"))
arquivo_produtos_36b_atual_rds <- file.path(pasta_ind_migracao, "produtos_indicadores_migracao_atual.rds")
arquivo_base_36b_rds <- file.path(pasta_ind_migracao, paste0("base_migracao_", id_execucao_indicadores, ".rds"))
arquivo_base_36b_atual_rds <- file.path(pasta_ind_migracao, "base_migracao_atual.rds")

salvar_rds_seguro(produtos_migracao, arquivo_produtos_36b_rds)
salvar_rds_seguro(produtos_migracao, arquivo_produtos_36b_atual_rds)
salvar_rds_seguro(base_migracao, arquivo_base_36b_rds)
salvar_rds_seguro(base_migracao, arquivo_base_36b_atual_rds)

tabelas_csv <- list(
  variaveis_migracao_detectadas = variaveis_migracao_detectadas,
  diagnostico_base_migracao = diagnostico_base_migracao,
  indicadores_migracao_pais = indicadores_migracao_pais,
  indicadores_migracao_regiao = indicadores_migracao_regiao,
  indicadores_migracao_setor = indicadores_migracao_setor,
  indicadores_migracao_dr = indicadores_migracao_dr,
  indicadores_migracao_meio = indicadores_migracao_meio,
  indicadores_migracao_sexo = indicadores_migracao_sexo,
  indicadores_migracao_grupo_idade = indicadores_migracao_grupo_idade,
  indicadores_migracao_regiao_sexo = indicadores_migracao_regiao_sexo,
  indicadores_migracao_consolidados = indicadores_migracao_consolidados,
  dist_local_nascimento = dist_local_nascimento,
  dist_nacionalidade = dist_nacionalidade,
  dist_residencia_1ano = dist_residencia_1ano,
  dist_residencia_anterior = dist_residencia_anterior,
  dist_tempo_residencia = dist_tempo_residencia,
  dist_tipo_localidade_anterior = dist_tipo_localidade_anterior,
  top_pais_nascimento = top_pais_nascimento,
  top_pais_nacionalidade = top_pais_nacionalidade,
  top_pais_residencia_1ano = top_pais_residencia_1ano,
  top_setor_residencia_1ano = top_setor_residencia_1ano,
  top_pais_residencia_anterior = top_pais_residencia_anterior,
  top_setor_residencia_anterior = top_setor_residencia_anterior
)

arquivos_csv_gerados <- list()
for (nm in names(tabelas_csv)) {
  arq <- file.path(pasta_ind_migracao, paste0(nm, "_", id_execucao_indicadores, ".csv"))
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
  grafico_imigrantes_regiao <- file.path(pasta_graficos, paste0("grafico_imigrantes_estoque_regiao_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- indicadores_migracao_regiao |>
      dplyr::filter(!is.na(.data$imigrantes_estoque)) |>
      dplyr::mutate(COD_REGIAO_PLOT = stats::reorder(as.character(.data$COD_REGIAO_INDICADOR), .data$imigrantes_estoque))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$COD_REGIAO_PLOT, y = .data$imigrantes_estoque)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Imigrantes internacionais de estoque por região - preliminar", x = "Região", y = "Pessoas") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_imigrantes_regiao, p, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Imigrantes de estoque por região", grafico_imigrantes_regiao, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Imigrantes de estoque por região", grafico_imigrantes_regiao, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Imigrantes de estoque por região", grafico_imigrantes_regiao, paste("erro:", conditionMessage(e))))
  })

  grafico_migracao_1ano_regiao <- file.path(pasta_graficos, paste0("grafico_migracao_1ano_regiao_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- indicadores_migracao_regiao |>
      dplyr::select(COD_REGIAO_INDICADOR, migrantes_internos_1ano, imigrantes_internacionais_1ano) |>
      tidyr::pivot_longer(
        cols = c("migrantes_internos_1ano", "imigrantes_internacionais_1ano"),
        names_to = "tipo",
        values_to = "valor"
      ) |>
      dplyr::mutate(tipo = dplyr::case_when(
        .data$tipo == "migrantes_internos_1ano" ~ "Migração interna há 1 ano",
        .data$tipo == "imigrantes_internacionais_1ano" ~ "Imigração internacional há 1 ano",
        TRUE ~ .data$tipo
      ))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$COD_REGIAO_INDICADOR, y = .data$valor, fill = .data$tipo)) +
        ggplot2::geom_col(position = "dodge") +
        ggplot2::labs(title = "Migração no último ano por região - preliminar", x = "Região", y = "Pessoas", fill = NULL) +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_migracao_1ano_regiao, p, width = 10, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Migração no último ano por região", grafico_migracao_1ano_regiao, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Migração no último ano por região", grafico_migracao_1ano_regiao, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Migração no último ano por região", grafico_migracao_1ano_regiao, paste("erro:", conditionMessage(e))))
  })

  grafico_nacionalidade <- file.path(pasta_graficos, paste0("grafico_nacionalidade_residentes_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- dist_nacionalidade |>
      dplyr::filter(!is.na(.data$CATEGORIA), .data$CATEGORIA != "Não informado") |>
      dplyr::mutate(CATEGORIA_PLOT = stats::reorder(as.character(.data$CATEGORIA), .data$frequencia))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$CATEGORIA_PLOT, y = .data$frequencia)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Nacionalidade da população residente - preliminar", x = NULL, y = "Pessoas") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_nacionalidade, p, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Nacionalidade dos residentes", grafico_nacionalidade, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Nacionalidade dos residentes", grafico_nacionalidade, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Nacionalidade dos residentes", grafico_nacionalidade, paste("erro:", conditionMessage(e))))
  })

  grafico_tempo_residencia <- file.path(pasta_graficos, paste0("grafico_tempo_residencia_setor_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- dist_tempo_residencia |>
      dplyr::filter(!is.na(.data$CATEGORIA)) |>
      dplyr::mutate(CATEGORIA_PLOT = factor(
        .data$CATEGORIA,
        levels = c("Menos de 1 ano", "1-4 anos", "5-9 anos", "10 anos ou mais", "Sempre viveu", "Não informado")
      ))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$CATEGORIA_PLOT, y = .data$frequencia)) +
        ggplot2::geom_col() +
        ggplot2::labs(title = "Tempo de residência ininterrupta no setor atual - preliminar", x = "Tempo de residência", y = "Pessoas") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_tempo_residencia, p, width = 10, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Tempo de residência no setor", grafico_tempo_residencia, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Tempo de residência no setor", grafico_tempo_residencia, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Tempo de residência no setor", grafico_tempo_residencia, paste("erro:", conditionMessage(e))))
  })
} else {
  arquivos_graficos <- data.frame(
    grafico = c("Imigrantes de estoque por região", "Migração no último ano por região", "Nacionalidade dos residentes", "Tempo de residência no setor"),
    arquivo = NA_character_,
    status = "não gerado: pacote ggplot2 ausente",
    stringsAsFactors = FALSE
  )
}

salvar_csv_seguro(arquivos_graficos, file.path(pasta_ind_migracao, paste0("graficos_indicadores_migracao_", id_execucao_indicadores, ".csv")))

# ============================================================
# 12. Relatório HTML
# ============================================================

formatar_indicadores_chave_36b <- function(df_pais) {
  campos <- c(
    "populacao_residente",
    "nascidos_estrangeiro",
    "prop_nascidos_estrangeiro",
    "nacionalidade_estrangeira",
    "dupla_nacionalidade",
    "imigrantes_estoque",
    "prop_imigrantes_estoque",
    "residentes_1_mais",
    "migrantes_internos_1ano",
    "taxa_migracao_interna_1ano_por_mil",
    "imigrantes_internacionais_1ano",
    "taxa_imigracao_internacional_1ano_por_mil",
    "sempre_viveu_setor",
    "prop_sempre_viveu_setor"
  )

  rotulos <- c(
    "População residente preliminar",
    "Residentes nascidos no estrangeiro",
    "Residentes nascidos no estrangeiro (%)",
    "Residentes com nacionalidade estrangeira",
    "Residentes com dupla nacionalidade",
    "Imigrantes internacionais de estoque preliminares",
    "Imigrantes internacionais de estoque (%)",
    "Residentes de 1 ano ou mais",
    "Migrantes internos recentes - residência há um ano em outro setor",
    "Taxa de migração interna recente por mil residentes 1+",
    "Imigrantes internacionais recentes - residência há um ano no estrangeiro",
    "Taxa de imigração internacional recente por mil residentes 1+",
    "Residentes que sempre viveram no setor atual",
    "Residentes que sempre viveram no setor atual (%)"
  )

  valores <- vapply(campos, function(campo) {
    if (campo %in% names(df_pais)) as.numeric(df_pais[[campo]][1]) else NA_real_
  }, numeric(1))

  data.frame(indicador = rotulos, valor = round(valores, 3), stringsAsFactors = FALSE)
}

indicadores_chave_36b <- formatar_indicadores_chave_36b(indicadores_migracao_pais)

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

corpo_relatorio_36b <- paste0(
  "<h1>RGPH4 - Indicadores preliminares de migração interna e imigração internacional</h1>",
  "<p><strong>ID da execução:</strong> <span class='mono'>", esc_html(id_execucao_indicadores), "</span></p>",
  "<p><strong>Data/hora:</strong> ", esc_html(format(Sys.time(), "%Y-%m-%d %H:%M:%S")), "</p>",
  "<div class='nota'><strong>Aviso metodológico:</strong> Indicadores preliminares, internos e não oficiais. Este relatório usa os quesitos individuais de naturalidade, nacionalidade, tempo de residência e residência anterior/há um ano. Não deve ser confundido com o módulo de emigração internacional do agregado, tratado no script 38.</div>",
  "<h2>1. Indicadores-chave - país</h2>", criar_tabela_html(indicadores_chave_36b),
  "<h2>2. Diagnóstico da base de migração</h2>", criar_tabela_html(diagnostico_base_migracao),
  "<h2>3. Variáveis de migração detectadas</h2>", criar_tabela_html(variaveis_migracao_detectadas),
  "<h2>4. Indicadores por região</h2>", criar_tabela_html(indicadores_migracao_regiao),
  "<h2>5. Indicadores por grupo de idade</h2>", criar_tabela_html(indicadores_migracao_grupo_idade),
  "<h2>6. Local de nascimento</h2>", criar_tabela_html(dist_local_nascimento),
  "<h2>7. Nacionalidade</h2>", criar_tabela_html(dist_nacionalidade),
  "<h2>8. Residência há um ano</h2>", criar_tabela_html(dist_residencia_1ano),
  "<h2>9. Residência anterior</h2>", criar_tabela_html(dist_residencia_anterior),
  "<h2>10. Tempo de residência no setor atual</h2>", criar_tabela_html(dist_tempo_residencia),
  "<h2>11. Principais países de nascimento dos nascidos no estrangeiro</h2>", criar_tabela_html(top_pais_nascimento),
  "<h2>12. Principais países de residência há um ano dos imigrantes internacionais recentes</h2>", criar_tabela_html(top_pais_residencia_1ano),
  "<h2>13. Principais setores de residência há um ano dos migrantes internos recentes</h2>", criar_tabela_html(top_setor_residencia_1ano),
  "<h2>14. Gráficos exploratórios</h2>", html_graficos,
  "<h2>15. Arquivos gerados</h2>", criar_tabela_html(dplyr::bind_rows(
    data.frame(produto = "produtos_indicadores_migracao_rds", tipo = "rds", arquivo = arquivo_produtos_36b_rds, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE),
    arquivos_csv_gerados,
    data.frame(produto = arquivos_graficos$grafico, tipo = "png", arquivo = arquivos_graficos$arquivo, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE)
  )),
  "<div class='rodape'>Relatório gerado automaticamente pelo script 36b_calcular_indicadores_migracao_interna_imigracao.R.</div>"
)

arquivo_relatorio_36b <- file.path(pasta_ind_migracao, paste0("relatorio_indicadores_migracao_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Migração interna e imigração internacional", corpo_relatorio_36b, arquivo_relatorio_36b)

arquivo_relatorio_36b_relatorios <- file.path(pastas_indicadores$relatorios, paste0("relatorio_indicadores_migracao_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Migração interna e imigração internacional", corpo_relatorio_36b, arquivo_relatorio_36b_relatorios)

# ============================================================
# 13. Resumo final
# ============================================================

fim_script_36b <- Sys.time()
duracao_script_36b <- difftime(fim_script_36b, inicio_script_36b, units = "secs")

resumo_execucao_script_36b <- data.frame(
  id_execucao_indicadores = id_execucao_indicadores,
  script = "36b_calcular_indicadores_migracao_interna_imigracao.R",
  inicio = format(inicio_script_36b, "%Y-%m-%d %H:%M:%S"),
  fim = format(fim_script_36b, "%Y-%m-%d %H:%M:%S"),
  duracao_segundos = as.numeric(duracao_script_36b),
  registros_individuos = nrow(base_migracao),
  populacao_residente_preliminar = indicadores_migracao_pais$populacao_residente[1],
  imigrantes_estoque = indicadores_migracao_pais$imigrantes_estoque[1],
  migrantes_internos_1ano = indicadores_migracao_pais$migrantes_internos_1ano[1],
  imigrantes_internacionais_1ano = indicadores_migracao_pais$imigrantes_internacionais_1ano[1],
  arquivo_produtos_rds = arquivo_produtos_36b_rds,
  relatorio_html = arquivo_relatorio_36b,
  stringsAsFactors = FALSE
)

salvar_csv_seguro(resumo_execucao_script_36b, file.path(pasta_ind_migracao, paste0("resumo_execucao_script_36b_", id_execucao_indicadores, ".csv")))
salvar_rds_seguro(resumo_execucao_script_36b, file.path(pasta_ind_migracao, paste0("resumo_execucao_script_36b_", id_execucao_indicadores, ".rds")))

cat("\nIndicadores preliminares de migração interna e imigração internacional calculados.\n")
cat("Registros na base individual:", nrow(base_migracao), "\n")
cat("População residente preliminar:", indicadores_migracao_pais$populacao_residente[1], "\n")
cat("Imigrantes internacionais de estoque:", indicadores_migracao_pais$imigrantes_estoque[1], "\n")
cat("Migrantes internos recentes:", indicadores_migracao_pais$migrantes_internos_1ano[1], "\n")
cat("Imigrantes internacionais recentes:", indicadores_migracao_pais$imigrantes_internacionais_1ano[1], "\n")
cat("Produtos RDS:", arquivo_produtos_36b_rds, "\n")
cat("Relatório HTML:", arquivo_relatorio_36b, "\n")
cat("Duração:", round(as.numeric(duracao_script_36b), 2), "segundos\n")
cat("============================================================\n")
