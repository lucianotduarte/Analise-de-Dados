# -*- coding: UTF-8 -*-
# ============================================================
# RGPH4 - Etapa 3: Indicadores derivados preliminares
# Script 34: Calcular indicadores preliminares de educação
# Arquivo: 34_calcular_indicadores_educacao.R
# ============================================================
# Objetivo:
# - Carregar a configuração da Etapa 3.
# - Reaproveitar, sempre que possível, a base individual demográfica preparada
#   pelo script 33, garantindo coerência entre população residente, sexo, idade
#   e território.
# - Padronizar variáveis educacionais para tabulação preliminar.
# - Calcular indicadores preliminares de alfabetização, frequência escolar e
#   nível de instrução/escolaridade.
# - Gerar saídas em RDS, CSV, HTML e gráficos básicos.
#
# Observação metodológica:
# Os indicadores produzidos neste script são preliminares, internos e não oficiais.
# Eles servem para controle de qualidade, avaliação da coleta, sala de veille e
# coordenação técnica. Não substituem os resultados finais editados e imputados.
#
# Atenção:
# Os códigos das variáveis educacionais devem ser conferidos no dicionário SAR
# RGPH.xlsx. Este script usa listas de nomes candidatos e mapeamentos flexíveis.
# Caso os nomes/códigos finais sejam diferentes, ajustar a seção 5.
# ============================================================

options(
  stringsAsFactors = FALSE,
  scipen = 999,
  encoding = "UTF-8",
  warn = 1
)

inicio_script_34 <- Sys.time()

cat("============================================================\n")
cat("RGPH4 - Etapa 3: Script 34 - Indicadores de educação\n")
cat("Início:", format(inicio_script_34, "%Y-%m-%d %H:%M:%S"), "\n")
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

pacotes_obrigatorios_34 <- c("dplyr", "readr", "stringr", "tidyr")
pacotes_ausentes_34 <- pacotes_obrigatorios_34[
  !vapply(pacotes_obrigatorios_34, requireNamespace, logical(1), quietly = TRUE)
]

if (length(pacotes_ausentes_34) > 0) {
  stop(
    "Pacotes obrigatórios ausentes para o script 34: ",
    paste(pacotes_ausentes_34, collapse = ", "),
    ". Instale com install.packages(c(",
    paste(sprintf('"%s"', pacotes_ausentes_34), collapse = ", "),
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
if (usar_ggplot2) {
  suppressPackageStartupMessages(library(ggplot2))
}

# ============================================================
# 3. Funções auxiliares específicas do script 34
# ============================================================

remover_acentos_34 <- function(x) {
  x <- as.character(x)
  y <- suppressWarnings(iconv(x, from = "", to = "ASCII//TRANSLIT"))
  y[is.na(y)] <- x[is.na(y)]
  y
}

normalizar_categoria_34 <- function(x) {
  x <- as.character(x)
  x <- remover_acentos_34(x)
  x <- toupper(trimws(x))
  x <- gsub("\\s+", "_", x)
  x <- gsub("[^A-Z0-9_]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x[x == "" | is.na(x)] <- NA_character_
  x
}

valor_vazio_34 <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

como_numero_34 <- function(x) {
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

coalesce_colunas_34 <- function(df, candidatas, padrao = NA_character_) {
  candidatas <- candidatas[candidatas %in% names(df)]
  
  if (length(candidatas) == 0) {
    return(rep(padrao, nrow(df)))
  }
  
  x <- as.character(df[[candidatas[1]]])
  
  if (length(candidatas) > 1) {
    for (col in candidatas[-1]) {
      vazio <- valor_vazio_34(x)
      x[vazio] <- as.character(df[[col]][vazio])
    }
  }
  
  x[valor_vazio_34(x)] <- NA_character_
  x
}

mais_recente <- function(arquivos) {
  arquivos <- arquivos[file.exists(arquivos)]
  if (length(arquivos) == 0) return(NA_character_)
  info <- file.info(arquivos)
  arquivos[order(info$mtime, decreasing = TRUE)][1]
}

localizar_arquivo_mais_recente <- function(pasta, padrao) {
  if (!dir.exists(pasta)) return(NA_character_)
  arquivos <- list.files(pasta, pattern = padrao, full.names = TRUE, recursive = FALSE)
  mais_recente(arquivos)
}

# ============================================================
# 4. Carregar base individual para indicadores de educação
# ============================================================

carregar_base_individuos_para_educacao <- function() {
  # Opção preferencial: produtos demográficos do script 33.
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
      "^produtos_indicadores_demograficos_.*\\.rds$"
    )
  ))
  
  if (!is.na(arquivo_produtos_33) && file.exists(arquivo_produtos_33)) {
    cat("Carregando base individual a partir dos produtos do script 33:\n", arquivo_produtos_33, "\n\n")
    obj <- readRDS(arquivo_produtos_33)
    if (is.list(obj) && "base_individuos_demografia" %in% names(obj)) {
      return(as.data.frame(obj$base_individuos_demografia, stringsAsFactors = FALSE))
    }
  }
  
  # Fallback: bases analíticas do script 32.
  arquivo_bases_32 <- mais_recente(c(
    file.path(pastas_indicadores$bases_analiticas, "bases_indicadores_atual.rds"),
    file.path(pastas_indicadores$bases_analiticas, "bases_analiticas_indicadores_atual.rds"),
    localizar_arquivo_mais_recente(
      pastas_indicadores$bases_analiticas,
      "^(bases_indicadores|bases_analiticas_indicadores).*\\.rds$"
    )
  ))
  
  if (!is.na(arquivo_bases_32) && file.exists(arquivo_bases_32)) {
    cat("Carregando base individual a partir das bases analíticas do script 32:\n", arquivo_bases_32, "\n\n")
    bases <- readRDS(arquivo_bases_32)
    
    if (is.list(bases)) {
      nomes <- names(bases)
      candidatos <- c(
        "individuo",
        "individuos",
        "base_individuos_indicadores",
        "base_individuo_indicadores",
        "pessoas",
        "pessoa"
      )
      
      nome <- candidatos[candidatos %in% nomes][1]
      if (!is.na(nome) && length(nome) > 0) {
        return(as.data.frame(bases[[nome]], stringsAsFactors = FALSE))
      }
    }
  }
  
  stop(
    "Não foi possível localizar a base individual para indicadores de educação. ",
    "Execute antes os scripts 32 e 33.",
    call. = FALSE
  )
}

base_individuos_educacao <- carregar_base_individuos_para_educacao()

if (nrow(base_individuos_educacao) == 0) {
  stop("A base individual carregada está vazia.", call. = FALSE)
}

# ============================================================
# 5. Variáveis candidatas e recodificações educacionais
# ============================================================

# ATENÇÃO: conferir os nomes finais no dicionário SAR RGPH.xlsx.
# A lista abaixo é deliberadamente ampla para aceitar nomes derivados dos scripts
# de plausibilidade, nomes padronizados ou nomes originais do questionário.

candidatas_educacao <- list(
  alfabetizacao = c(
    "ALFABETIZACAO_INDICADOR", "ALFABETIZADO_INDICADOR", "SABE_LER_ESCREVER_INDICADOR",
    "ALFABETIZACAO", "ALFABETIZADO", "SABE_LER_ESCREVER", "SABE_LER", "LER_ESCREVER",
    "IND_ALFABETIZACAO", "IND_ALFABETIZADO", "IND_SABE_LER_ESCREVER",
    "IND020", "IND021", "IND022", "IND023", "IND024", "IND025"
  ),
  frequencia_escolar = c(
    "FREQUENCIA_ESCOLAR_INDICADOR", "FREQUENTA_ESCOLA_INDICADOR", "SITUACAO_ESCOLAR_INDICADOR",
    "FREQUENCIA_ESCOLAR", "FREQUENTA_ESCOLA", "FREQUENTA_ESTABELECIMENTO_ENSINO",
    "SITUACAO_ESCOLAR", "ESCOLA_FREQUENCIA", "FREQUENTA_OU_FREQUENTOU",
    "IND026", "IND027", "IND028", "IND029", "IND030", "IND031"
  ),
  nivel_frequentado = c(
    "NIVEL_FREQUENTADO_INDICADOR", "NIVEL_ENSINO_FREQUENTADO_INDICADOR",
    "NIVEL_FREQUENTADO", "NIVEL_ENSINO_FREQUENTADO", "ANO_NIVEL_FREQUENTADO",
    "CLASSE_FREQUENTADA", "GRAU_FREQUENTADO", "ENSINO_FREQUENTADO",
    "IND032", "IND033", "IND034", "IND035"
  ),
  nivel_atingido = c(
    "NIVEL_ATINGIDO_INDICADOR", "NIVEL_INSTRUCAO_INDICADOR", "NIVEL_ESCOLARIDADE_INDICADOR",
    "NIVEL_ATINGIDO", "NIVEL_INSTRUCAO", "NIVEL_ESCOLARIDADE", "MAIOR_NIVEL_ATINGIDO",
    "GRAU_INSTRUCAO", "ENSINO_ATINGIDO", "NIVEL_ENSINO_CONCLUIDO",
    "IND036", "IND037", "IND038", "IND039", "IND040"
  ),
  anos_estudo = c(
    "ANOS_ESTUDO_INDICADOR", "ANOS_DE_ESTUDO", "ANOS_ESTUDO", "ANOS_ESCOLARIDADE",
    "CLASSE_ANO_CONCLUIDO", "ULTIMA_CLASSE_CONCLUIDA", "IND041", "IND042"
  )
)

# Variáveis demográficas e geográficas esperadas do script 33.
candidatas_basicas <- list(
  idade = c("IDADE_INDICADOR", "IDADE_INDICADORES", "IDADE_BASE_PAD", "IDADE_CALCULADA", "IDADE_POR_DATA_PLAUSIBILIDADE", "IDADE", "IND0082", "IND0081"),
  sexo = c("SEXO_INDICADOR", "SEXO_PAD", "SEXO", "IND003"),
  condicao_populacao = c("CONDICAO_POPULACAO_INDICADOR", "CONDICAO_RESIDENCIA_INDICADOR", "TIPO_POPULACAO", "TIPO_RESIDENTE"),
  cod_regiao = c("COD_REGIAO_INDICADOR", "COD_REGIAO_PAD", "COD_REGIAO", "REGIAO"),
  cod_setor = c("COD_SETOR_INDICADOR", "COD_SETOR_PAD", "COD_SETOR", "SETOR"),
  cod_dr = c("COD_DR_INDICADOR", "COD_DR_PAD", "COD_DR", "DR"),
  meio = c("MEIO_INDICADOR", "MEIO_PAD", "URBANO_RURAL", "MEIO", "MILIEU")
)

# Mapeamentos flexíveis. Devem ser ajustados caso os códigos oficiais sejam diferentes.
recodificar_sim_nao <- function(x) {
  y <- normalizar_categoria_34(x)
  
  dplyr::case_when(
    y %in% c("1", "SIM", "S", "YES", "Y", "ALFABETIZADO", "SABE", "SABE_LER", "SABE_LER_ESCREVER") ~ "Sim",
    y %in% c("2", "NAO", "N", "NO", "NAO_SABE", "NAO_ALFABETIZADO", "NAO_SABE_LER", "NAO_SABE_LER_ESCREVER") ~ "Não",
    y %in% c("8", "9", "88", "99", "NAO_SABE_INFORMAR", "IGNORADO", "NAO_DECLARADO", "SEM_INFORMACAO") ~ "Não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ "Outro/ignorado"
  )
}

recodificar_frequencia_escolar <- function(x) {
  y <- normalizar_categoria_34(x)
  
  dplyr::case_when(
    y %in% c("1", "FREQUENTA", "FREQUENTA_ESCOLA", "ESTUDA", "ESTA_ESTUDANDO", "A_FREQUENTAR") ~ "Frequenta",
    y %in% c("2", "JA_FREQUENTOU", "FREQUENTOU", "FREQUENTOU_NO_PASSADO", "NAO_FREQUENTA_MAS_FREQUENTOU") ~ "Frequentou no passado",
    y %in% c("3", "NUNCA_FREQUENTOU", "NUNCA_ESTUDOU", "NUNCA_FREQUENTOU_ESCOLA") ~ "Nunca frequentou",
    y %in% c("8", "9", "88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO", "SEM_INFORMACAO") ~ "Não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ "Outro/ignorado"
  )
}

padronizar_nivel_educacao <- function(x) {
  y <- as.character(x)
  y <- trimws(y)
  y[y == "" | is.na(y)] <- NA_character_
  
  z <- normalizar_categoria_34(y)
  
  dplyr::case_when(
    is.na(z) ~ "Não informado",
    z %in% c("0", "00", "NENHUM", "SEM_NIVEL", "SEM_INSTRUCAO", "NUNCA_FREQUENTOU") ~ "Nenhum/sem instrução",
    z %in% c("1", "PRE_ESCOLAR", "PRE_ESCOLA", "JARDIM", "EDUCACAO_INFANTIL") ~ "Pré-escolar",
    z %in% c("2", "BASICO", "ENSINO_BASICO", "PRIMARIO", "EB", "EBC") ~ "Básico/primário",
    z %in% c("3", "SECUNDARIO", "ENSINO_SECUNDARIO", "LICEU") ~ "Secundário",
    z %in% c("4", "TECNICO", "PROFISSIONAL", "TECNICO_PROFISSIONAL") ~ "Técnico/profissional",
    z %in% c("5", "SUPERIOR", "ENSINO_SUPERIOR", "UNIVERSITARIO") ~ "Superior",
    z %in% c("8", "9", "88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO", "SEM_INFORMACAO") ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", y)
  )
}

recodificar_sexo_34 <- function(x) {
  y <- normalizar_categoria_34(x)
  dplyr::case_when(
    y %in% c("1", "M", "MASC", "MASCULINO", "HOMEM", "H") ~ "Masculino",
    y %in% c("2", "F", "FEM", "FEMININO", "MULHER") ~ "Feminino",
    is.na(y) ~ "Não informado",
    TRUE ~ "Outro/ignorado"
  )
}

recodificar_condicao_pop_34 <- function(x) {
  y <- normalizar_categoria_34(x)
  dplyr::case_when(
    y %in% c("RESIDENTE_PRESENTE", "PRESENTE", "RP", "1_RESIDENTE_PRESENTE") ~ "Residente presente",
    y %in% c("RESIDENTE_AUSENTE", "AUSENTE", "RA", "2_RESIDENTE_AUSENTE") ~ "Residente ausente",
    y %in% c("RESIDENTE_PRESENCA_NAO_INFORMADA", "RESIDENTE", "RESIDENTE_HABITUAL") ~ "Residente - presença não informada",
    y %in% c("VISITANTE", "NAO_RESIDENTE", "V", "3_VISITANTE") ~ "Visitante",
    is.na(y) ~ "Não classificado",
    TRUE ~ as.character(x)
  )
}

# ============================================================
# 6. Preparar base individual de educação
# ============================================================

base_individuos_educacao$IDADE_INDICADOR <- como_numero_34(coalesce_colunas_34(base_individuos_educacao, candidatas_basicas$idade))
base_individuos_educacao$SEXO_INDICADOR <- recodificar_sexo_34(coalesce_colunas_34(base_individuos_educacao, candidatas_basicas$sexo))
base_individuos_educacao$CONDICAO_POPULACAO_INDICADOR <- recodificar_condicao_pop_34(coalesce_colunas_34(base_individuos_educacao, candidatas_basicas$condicao_populacao))

base_individuos_educacao$COD_REGIAO_INDICADOR <- coalesce_colunas_34(base_individuos_educacao, candidatas_basicas$cod_regiao, "Não informado")
base_individuos_educacao$COD_SETOR_INDICADOR <- coalesce_colunas_34(base_individuos_educacao, candidatas_basicas$cod_setor, "Não informado")
base_individuos_educacao$COD_DR_INDICADOR <- coalesce_colunas_34(base_individuos_educacao, candidatas_basicas$cod_dr, "Não informado")
base_individuos_educacao$MEIO_INDICADOR <- coalesce_colunas_34(base_individuos_educacao, candidatas_basicas$meio, "Não informado")

base_individuos_educacao$ALFABETIZACAO_INDICADOR <- recodificar_sim_nao(coalesce_colunas_34(base_individuos_educacao, candidatas_educacao$alfabetizacao))
base_individuos_educacao$FREQUENCIA_ESCOLAR_INDICADOR <- recodificar_frequencia_escolar(coalesce_colunas_34(base_individuos_educacao, candidatas_educacao$frequencia_escolar))
base_individuos_educacao$NIVEL_FREQUENTADO_INDICADOR <- padronizar_nivel_educacao(coalesce_colunas_34(base_individuos_educacao, candidatas_educacao$nivel_frequentado))
base_individuos_educacao$NIVEL_ATINGIDO_INDICADOR <- padronizar_nivel_educacao(coalesce_colunas_34(base_individuos_educacao, candidatas_educacao$nivel_atingido))
base_individuos_educacao$ANOS_ESTUDO_INDICADOR <- como_numero_34(coalesce_colunas_34(base_individuos_educacao, candidatas_educacao$anos_estudo))

# Flags de universo.
base_individuos_educacao$FLAG_RESIDENTE <- base_individuos_educacao$CONDICAO_POPULACAO_INDICADOR %in% c(
  "Residente presente", "Residente ausente", "Residente - presença não informada"
)
base_individuos_educacao$FLAG_IDADE_VALIDA <- !is.na(base_individuos_educacao$IDADE_INDICADOR) &
  base_individuos_educacao$IDADE_INDICADOR >= 0 &
  base_individuos_educacao$IDADE_INDICADOR <= 130

base_individuos_educacao$FLAG_3_5 <- base_individuos_educacao$FLAG_IDADE_VALIDA & base_individuos_educacao$IDADE_INDICADOR >= 3 & base_individuos_educacao$IDADE_INDICADOR <= 5
base_individuos_educacao$FLAG_5_14 <- base_individuos_educacao$FLAG_IDADE_VALIDA & base_individuos_educacao$IDADE_INDICADOR >= 5 & base_individuos_educacao$IDADE_INDICADOR <= 14
base_individuos_educacao$FLAG_6_MAIS <- base_individuos_educacao$FLAG_IDADE_VALIDA & base_individuos_educacao$IDADE_INDICADOR >= 6
base_individuos_educacao$FLAG_6_14 <- base_individuos_educacao$FLAG_IDADE_VALIDA & base_individuos_educacao$IDADE_INDICADOR >= 6 & base_individuos_educacao$IDADE_INDICADOR <= 14
base_individuos_educacao$FLAG_15_17 <- base_individuos_educacao$FLAG_IDADE_VALIDA & base_individuos_educacao$IDADE_INDICADOR >= 15 & base_individuos_educacao$IDADE_INDICADOR <= 17
base_individuos_educacao$FLAG_15_24 <- base_individuos_educacao$FLAG_IDADE_VALIDA & base_individuos_educacao$IDADE_INDICADOR >= 15 & base_individuos_educacao$IDADE_INDICADOR <= 24
base_individuos_educacao$FLAG_15_MAIS <- base_individuos_educacao$FLAG_IDADE_VALIDA & base_individuos_educacao$IDADE_INDICADOR >= 15
base_individuos_educacao$FLAG_18_24 <- base_individuos_educacao$FLAG_IDADE_VALIDA & base_individuos_educacao$IDADE_INDICADOR >= 18 & base_individuos_educacao$IDADE_INDICADOR <= 24
base_individuos_educacao$FLAG_25_MAIS <- base_individuos_educacao$FLAG_IDADE_VALIDA & base_individuos_educacao$IDADE_INDICADOR >= 25

base_individuos_educacao$FLAG_ALFABETIZADO <- base_individuos_educacao$ALFABETIZACAO_INDICADOR == "Sim"
base_individuos_educacao$FLAG_NAO_ALFABETIZADO <- base_individuos_educacao$ALFABETIZACAO_INDICADOR == "Não"
base_individuos_educacao$FLAG_ALFABETIZACAO_INFORMADA <- base_individuos_educacao$ALFABETIZACAO_INDICADOR %in% c("Sim", "Não")
base_individuos_educacao$FLAG_FREQUENTA_ESCOLA <- base_individuos_educacao$FREQUENCIA_ESCOLAR_INDICADOR == "Frequenta"
base_individuos_educacao$FLAG_JA_FREQUENTOU <- base_individuos_educacao$FREQUENCIA_ESCOLAR_INDICADOR == "Frequentou no passado"
base_individuos_educacao$FLAG_NUNCA_FREQUENTOU <- base_individuos_educacao$FREQUENCIA_ESCOLAR_INDICADOR == "Nunca frequentou"
base_individuos_educacao$FLAG_FREQUENCIA_INFORMADA <- base_individuos_educacao$FREQUENCIA_ESCOLAR_INDICADOR %in% c(
  "Frequenta", "Frequentou no passado", "Nunca frequentou"
)

# Grupos etários educacionais.
base_individuos_educacao$GRUPO_IDADE_EDUCACAO <- dplyr::case_when(
  base_individuos_educacao$FLAG_3_5 ~ "3-5",
  base_individuos_educacao$FLAG_6_14 ~ "6-14",
  base_individuos_educacao$FLAG_15_17 ~ "15-17",
  base_individuos_educacao$FLAG_18_24 ~ "18-24",
  base_individuos_educacao$FLAG_25_MAIS ~ "25+",
  TRUE ~ "Fora dos grupos/idade não informada"
)

# ============================================================
# 7. Diagnóstico de variáveis educacionais encontradas
# ============================================================

variaveis_educacao_detectadas <- data.frame(
  bloco = names(candidatas_educacao),
  variaveis_encontradas = vapply(candidatas_educacao, function(v) {
    enc <- v[v %in% names(base_individuos_educacao)]
    if (length(enc) == 0) "Nenhuma" else paste(enc, collapse = "; ")
  }, character(1)),
  primeira_usada = vapply(candidatas_educacao, function(v) {
    enc <- v[v %in% names(base_individuos_educacao)]
    if (length(enc) == 0) NA_character_ else enc[1]
  }, character(1)),
  stringsAsFactors = FALSE
)

# ============================================================
# 8. Funções de cálculo dos indicadores de educação
# ============================================================

calcular_metricas_educacao <- function(df, grupo_cols = NULL, nivel = "País") {
  df <- df |> dplyr::filter(.data$FLAG_RESIDENTE)
  
  sumarizar <- function(data) {
    data |>
      dplyr::summarise(
        .groups = "drop",
        populacao_residente = dplyr::n(),
        residentes_idade_valida = sum(.data$FLAG_IDADE_VALIDA, na.rm = TRUE),
        
        pop_6_mais = sum(.data$FLAG_6_MAIS, na.rm = TRUE),
        pop_15_mais = sum(.data$FLAG_15_MAIS, na.rm = TRUE),
        pop_3_5 = sum(.data$FLAG_3_5, na.rm = TRUE),
        pop_5_14 = sum(.data$FLAG_5_14, na.rm = TRUE),
        pop_6_14 = sum(.data$FLAG_6_14, na.rm = TRUE),
        pop_15_17 = sum(.data$FLAG_15_17, na.rm = TRUE),
        pop_15_24 = sum(.data$FLAG_15_24, na.rm = TRUE),
        pop_18_24 = sum(.data$FLAG_18_24, na.rm = TRUE),
        pop_25_mais = sum(.data$FLAG_25_MAIS, na.rm = TRUE),
        
        alfabetizacao_informada_6_mais = sum(.data$FLAG_6_MAIS & .data$FLAG_ALFABETIZACAO_INFORMADA, na.rm = TRUE),
        alfabetizados_6_mais = sum(.data$FLAG_6_MAIS & .data$FLAG_ALFABETIZADO, na.rm = TRUE),
        nao_alfabetizados_6_mais = sum(.data$FLAG_6_MAIS & .data$FLAG_NAO_ALFABETIZADO, na.rm = TRUE),
        
        alfabetizacao_informada_15_mais = sum(.data$FLAG_15_MAIS & .data$FLAG_ALFABETIZACAO_INFORMADA, na.rm = TRUE),
        alfabetizados_15_mais = sum(.data$FLAG_15_MAIS & .data$FLAG_ALFABETIZADO, na.rm = TRUE),
        nao_alfabetizados_15_mais = sum(.data$FLAG_15_MAIS & .data$FLAG_NAO_ALFABETIZADO, na.rm = TRUE),
        
        frequencia_informada_3_5 = sum(.data$FLAG_3_5 & .data$FLAG_FREQUENCIA_INFORMADA, na.rm = TRUE),
        frequentam_3_5 = sum(.data$FLAG_3_5 & .data$FLAG_FREQUENTA_ESCOLA, na.rm = TRUE),
        
        frequencia_informada_5_14 = sum(.data$FLAG_5_14 & .data$FLAG_FREQUENCIA_INFORMADA, na.rm = TRUE),
        frequentam_5_14 = sum(.data$FLAG_5_14 & .data$FLAG_FREQUENTA_ESCOLA, na.rm = TRUE),
        
        frequencia_informada_6_14 = sum(.data$FLAG_6_14 & .data$FLAG_FREQUENCIA_INFORMADA, na.rm = TRUE),
        frequentam_6_14 = sum(.data$FLAG_6_14 & .data$FLAG_FREQUENTA_ESCOLA, na.rm = TRUE),
        
        frequencia_informada_15_17 = sum(.data$FLAG_15_17 & .data$FLAG_FREQUENCIA_INFORMADA, na.rm = TRUE),
        frequentam_15_17 = sum(.data$FLAG_15_17 & .data$FLAG_FREQUENTA_ESCOLA, na.rm = TRUE),
        
        frequencia_informada_15_24 = sum(.data$FLAG_15_24 & .data$FLAG_FREQUENCIA_INFORMADA, na.rm = TRUE),
        frequentam_15_24 = sum(.data$FLAG_15_24 & .data$FLAG_FREQUENTA_ESCOLA, na.rm = TRUE),
        
        frequencia_informada_18_24 = sum(.data$FLAG_18_24 & .data$FLAG_FREQUENCIA_INFORMADA, na.rm = TRUE),
        frequentam_18_24 = sum(.data$FLAG_18_24 & .data$FLAG_FREQUENTA_ESCOLA, na.rm = TRUE),
        
        nunca_frequentou_15_mais = sum(.data$FLAG_15_MAIS & .data$FLAG_NUNCA_FREQUENTOU, na.rm = TRUE),
        nivel_atingido_informado_15_mais = sum(.data$FLAG_15_MAIS & !.data$NIVEL_ATINGIDO_INDICADOR %in% c("Não informado"), na.rm = TRUE),
        anos_estudo_medio_15_mais = mean(.data$ANOS_ESTUDO_INDICADOR[.data$FLAG_15_MAIS], na.rm = TRUE),
        anos_estudo_mediano_15_mais = stats::median(.data$ANOS_ESTUDO_INDICADOR[.data$FLAG_15_MAIS], na.rm = TRUE)
      )
  }
  
  if (is.null(grupo_cols) || length(grupo_cols) == 0) {
    out <- sumarizar(df) |>
      dplyr::mutate(nivel_agregacao = nivel, .before = 1)
  } else {
    grupo_cols <- grupo_cols[grupo_cols %in% names(df)]
    out <- df |>
      dplyr::group_by(dplyr::across(dplyr::all_of(grupo_cols))) |>
      sumarizar() |>
      dplyr::mutate(nivel_agregacao = nivel, .before = 1)
  }
  
  out |>
    dplyr::mutate(
      taxa_alfabetizacao_6_mais = safe