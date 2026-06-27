# -*- coding: UTF-8 -*-
# ============================================================
# RGPH4 - Etapa 3: Indicadores derivados preliminares
# Script 35b: Análises complementares de trabalho e rendimento
# Arquivo: 35b_calcular_indicadores_trabalho_complementares.R
# ============================================================
# Objetivo:
# - Carregar a configuração da Etapa 3.
# - Reaproveitar preferencialmente a base individual de trabalho preparada pelo
#   script 35.
# - Analisar as variáveis de trabalho que ficaram fora do script 35 principal:
#   ocupação aberta, atividade econômica aberta, categoria socioprofissional,
#   setor institucional, motivo aberto e rendimento.
# - Gerar saídas em RDS, CSV, HTML e gráficos básicos.
#
# Variáveis tratadas neste script:
# - IND0371: outro motivo por que não trabalhou, texto aberto.
# - IND0400: profissão/ocupação/tarefa principal, texto aberto.
# - IND0410: atividade principal da empresa/negócio, texto aberto.
# - IND0420: estatuto/categoria socioprofissional.
# - IND0430: setor institucional/natureza da empresa/negócio.
# - IND0440: rendimento bruto mensal em dinheiro.
# - IND0450: faixa de rendimento bruto mensal.
#
# Observação metodológica:
# Os produtos deste script são preliminares, internos e não oficiais. As variáveis
# abertas IND0400 e IND0410 não são classificadas automaticamente em códigos
# ocupacionais ou de atividade econômica; aqui são geradas apenas frequências,
# diagnósticos de preenchimento e listas de respostas mais frequentes para apoio
# ao controle de qualidade e eventual codificação posterior.
# ============================================================

options(stringsAsFactors = FALSE, scipen = 999, encoding = "UTF-8", warn = 1)

inicio_script_35b <- Sys.time()

cat("============================================================\n")
cat("RGPH4 - Etapa 3: Script 35b - Trabalho complementar e rendimento\n")
cat("Início:", format(inicio_script_35b, "%Y-%m-%d %H:%M:%S"), "\n")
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
    file.path(dirname(getwd(), ""), "31_configuracao_indicadores_preliminares.R"),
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

pacotes_obrigatorios_35b <- c("dplyr", "readr", "stringr", "tidyr")
pacotes_ausentes_35b <- pacotes_obrigatorios_35b[
  !vapply(pacotes_obrigatorios_35b, requireNamespace, logical(1), quietly = TRUE)
]

if (length(pacotes_ausentes_35b) > 0) {
  stop(
    "Pacotes obrigatórios ausentes para o script 35b: ",
    paste(pacotes_ausentes_35b, collapse = ", "),
    ". Instale com install.packages(c(",
    paste(sprintf('"%s"', pacotes_ausentes_35b), collapse = ", "),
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

remover_acentos_35b <- function(x) {
  x <- as.character(x)
  y <- suppressWarnings(iconv(x, from = "", to = "ASCII//TRANSLIT"))
  y[is.na(y)] <- x[is.na(y)]
  y
}

normalizar_categoria_35b <- function(x) {
  x <- as.character(x)
  x <- remover_acentos_35b(x)
  x <- toupper(trimws(x))
  x <- gsub("[[:space:]]+", "_", x)
  x <- gsub("[^A-Z0-9_]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x[x == "" | is.na(x)] <- NA_character_
  x
}

padronizar_texto_35b <- function(x) {
  x <- as.character(x)
  x <- trimws(x)
  x <- gsub("[[:space:]]+", " ", x)
  x[x == "" | is.na(x)] <- NA_character_
  x
}

valor_vazio_35b <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

como_numero_35b <- function(x) {
  if (is.numeric(x)) return(x)
  x <- as.character(x)
  x <- trimws(x)
  x <- gsub("[[:space:]]+", "", x)
  x <- gsub("[.]", "", x)
  x <- gsub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

safe_div <- function(num, den, mult = 1) {
  num <- as.numeric(num)
  den <- as.numeric(den)
  ifelse(!is.na(den) & den > 0, (num / den) * mult, NA_real_)
}

coalesce_colunas_35b <- function(df, candidatas, padrao = NA_character_) {
  candidatas <- candidatas[candidatas %in% names(df)]
  
  if (length(candidatas) == 0) return(rep(padrao, nrow(df)))
  
  x <- as.character(df[[candidatas[1]]])
  
  if (length(candidatas) > 1) {
    for (col in candidatas[-1]) {
      vazio <- valor_vazio_35b(x)
      x[vazio] <- as.character(df[[col]][vazio])
    }
  }
  
  x[valor_vazio_35b(x)] <- NA_character_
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
# 4. Carregar base individual para análises complementares
# ============================================================

carregar_base_individuos_para_trabalho_complementar <- function() {
  # 1) Preferir produtos do script 35 em memória.
  if (exists("produtos_trabalho", inherits = TRUE)) {
    obj <- get("produtos_trabalho", inherits = TRUE)
    if (is.list(obj) && "base_individuos_trabalho" %in% names(obj)) {
      return(as.data.frame(obj$base_individuos_trabalho, stringsAsFactors = FALSE))
    }
  }
  
  if (exists("base_individuos_trabalho", inherits = TRUE)) {
    return(as.data.frame(get("base_individuos_trabalho", inherits = TRUE), stringsAsFactors = FALSE))
  }
  
  # 2) Procurar arquivos do script 35.
  arquivo_produtos_35 <- mais_recente(c(
    file.path(pastas_indicadores$indicadores_trabalho, "produtos_indicadores_trabalho_atual.rds"),
    localizar_arquivo_mais_recente(
      pastas_indicadores$indicadores_trabalho,
      "^produtos_indicadores_trabalho_.*[.]rds$"
    )
  ))
  
  if (!is.na(arquivo_produtos_35) && file.exists(arquivo_produtos_35)) {
    cat("Carregando base individual a partir dos produtos do script 35:\n", arquivo_produtos_35, "\n\n")
    obj <- readRDS(arquivo_produtos_35)
    if (is.list(obj) && "base_individuos_trabalho" %in% names(obj)) {
      return(as.data.frame(obj$base_individuos_trabalho, stringsAsFactors = FALSE))
    }
  }
  
  arquivo_base_35 <- mais_recente(c(
    file.path(pastas_indicadores$indicadores_trabalho, "base_individuos_trabalho_atual.rds"),
    localizar_arquivo_mais_recente(
      pastas_indicadores$indicadores_trabalho,
      "^base_individuos_trabalho_.*[.]rds$"
    )
  ))
  
  if (!is.na(arquivo_base_35) && file.exists(arquivo_base_35)) {
    cat("Carregando base individual de trabalho do script 35:\n", arquivo_base_35, "\n\n")
    return(as.data.frame(readRDS(arquivo_base_35), stringsAsFactors = FALSE))
  }
  
  # 3) Fallback para a base demográfica do script 33.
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
  
  stop(
    "Não foi possível localizar a base individual para o script 35b. ",
    "Execute antes os scripts 33 e 35.",
    call. = FALSE
  )
}

base_trabalho_complementar <- carregar_base_individuos_para_trabalho_complementar()
if (nrow(base_trabalho_complementar) == 0) stop("A base individual carregada está vazia.", call. = FALSE)

# ============================================================
# 5. Variáveis candidatas e recodificações
# ============================================================

candidatas_basicas_35b <- list(
  idade = c("IDADE_INDICADOR", "IDADE_INDICADORES", "IDADE_BASE_PAD", "IDADE_CALCULADA", "IDADE_POR_DATA_PLAUSIBILIDADE", "IDADE", "IND0082", "IND0081"),
  sexo = c("SEXO_INDICADOR", "SEXO_PAD", "SEXO", "IND003"),
  condicao_populacao = c("CONDICAO_POPULACAO_INDICADOR", "CONDICAO_RESIDENCIA_INDICADOR", "TIPO_POPULACAO", "TIPO_RESIDENTE"),
  condicao_atividade = c("CONDICAO_ATIVIDADE_INDICADOR"),
  cod_regiao = c("COD_REGIAO_INDICADOR", "COD_REGIAO_PAD", "COD_REGIAO", "REGIAO"),
  cod_setor = c("COD_SETOR_INDICADOR", "COD_SETOR_PAD", "COD_SETOR", "SETOR"),
  cod_dr = c("COD_DR_INDICADOR", "COD_DR_PAD", "COD_DR", "DR"),
  meio = c("MEIO_INDICADOR", "MEIO_PAD", "URBANO_RURAL", "MEIO", "MILIEU")
)

candidatas_trabalho_35b <- list(
  motivo_nao_trabalhou_outro = c("MOTIVO_NAO_TRABALHOU_OUTRO_INDICADOR", "IND0371"),
  profissao = c("PROFISSAO_INDICADOR", "OCUPACAO_INDICADOR", "IND0400"),
  ramo_atividade = c("RAMO_ATIVIDADE_INDICADOR", "ATIVIDADE_ECONOMICA_INDICADOR", "IND0410"),
  categoria_socioprofissional = c("CATEGORIA_SOCIOPROFISSIONAL_INDICADOR", "CSP_INDICADOR", "IND0420"),
  setor_institucional = c("SETOR_INSTITUCIONAL_INDICADOR", "IND0430"),
  rendimento_mensal = c("RENDIMENTO_MENSAL_INDICADOR", "IND0440"),
  faixa_rendimento = c("FAIXA_RENDIMENTO_INDICADOR", "IND0450")
)

recodificar_sexo_35b <- function(x) {
  y <- normalizar_categoria_35b(x)
  dplyr::case_when(
    y %in% c("1", "M", "MASC", "MASCULINO", "HOMEM", "H") ~ "Masculino",
    y %in% c("2", "F", "FEM", "FEMININO", "MULHER") ~ "Feminino",
    is.na(y) ~ "Não informado",
    TRUE ~ "Outro/ignorado"
  )
}

recodificar_condicao_pop_35b <- function(x) {
  y <- normalizar_categoria_35b(x)
  dplyr::case_when(
    y %in% c("RESIDENTE_PRESENTE", "PRESENTE", "RP", "1_RESIDENTE_PRESENTE") ~ "Residente presente",
    y %in% c("RESIDENTE_AUSENTE", "AUSENTE", "RA", "2_RESIDENTE_AUSENTE") ~ "Residente ausente",
    y %in% c("RESIDENTE_PRESENCA_NAO_INFORMADA", "RESIDENTE", "RESIDENTE_HABITUAL") ~ "Residente - presença não informada",
    y %in% c("VISITANTE", "NAO_RESIDENTE", "V", "3_VISITANTE") ~ "Visitante",
    is.na(y) ~ "Não classificado",
    TRUE ~ as.character(x)
  )
}

recodificar_condicao_atividade_35b <- function(x) {
  y <- normalizar_categoria_35b(x)
  dplyr::case_when(
    y %in% c("OCUPADO", "OCUPADA") ~ "Ocupado",
    y %in% c("DESEMPREGADO", "DESEMPREGADA", "DESOCUPADO", "DESOCUPADA") ~ "Desempregado",
    y %in% c("FORA_DA_FORCA_DE_TRABALHO", "FORA_FORCA_TRABALHO") ~ "Fora da força de trabalho",
    y %in% c("FORCA_DE_TRABALHO_POTENCIAL", "FORCA_TRABALHO_POTENCIAL") ~ "Força de trabalho potencial",
    is.na(y) ~ "Não classificado",
    TRUE ~ as.character(x)
  )
}

recodificar_categoria_socioprofissional_35b <- function(x) {
  y <- normalizar_categoria_35b(x)
  dplyr::case_when(
    y %in% c("1") ~ "Assalariado do público",
    y %in% c("2") ~ "Assalariado do privado",
    y %in% c("3") ~ "Empregador ou associado/patrão",
    y %in% c("4") ~ "Trabalhador por conta própria",
    y %in% c("5") ~ "Ajuda familiar/voluntário pago em dinheiro ou espécie",
    y %in% c("6") ~ "Aprendiz/estagiário remunerado",
    y %in% c("7") ~ "Aprendiz/estagiário não remunerado",
    y %in% c("8", "88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO") ~ "Não sabe/não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_setor_institucional_35b <- function(x) {
  y <- normalizar_categoria_35b(x)
  dplyr::case_when(
    y %in% c("1") ~ "Administração pública",
    y %in% c("2") ~ "Empresa pública ou parapública",
    y %in% c("3") ~ "Empresa privada não agrícola",
    y %in% c("4") ~ "Exploração agrícola",
    y %in% c("5") ~ "Organização internacional",
    y %in% c("6") ~ "Empresa associativa/cooperativa/ONG/sindicato",
    y %in% c("7") ~ "Agregado familiar",
    y %in% c("8", "88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO") ~ "Não sabe/não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_faixa_rendimento_35b <- function(x) {
  y <- normalizar_categoria_35b(x)
  dplyr::case_when(
    y %in% c("1") ~ "0 - 25.000",
    y %in% c("2") ~ "25.001 - 50.000",
    y %in% c("3") ~ "50.001 - 75.000",
    y %in% c("4") ~ "75.001 - 100.000",
    y %in% c("5") ~ "100.001 - 150.000",
    y %in% c("6") ~ "150.001 - 200.000",
    y %in% c("7") ~ "200.001 - 250.000",
    y %in% c("8") ~ "250.001 - 300.000",
    y %in% c("9") ~ "300.001 - 400.000",
    y %in% c("10") ~ "400.001 - 500.000",
    y %in% c("11") ~ "500.001 e +",
    y %in% c("88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO") ~ "Não sabe/não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

# ============================================================
# 6. Preparar base complementar
# ============================================================

base_trabalho_complementar$IDADE_INDICADOR <- como_numero_35b(
  coalesce_colunas_35b(base_trabalho_complementar, candidatas_basicas_35b$idade)
)
base_trabalho_complementar$SEXO_INDICADOR <- recodificar_sexo_35b(
  coalesce_colunas_35b(base_trabalho_complementar, candidatas_basicas_35b$sexo)
)
base_trabalho_complementar$CONDICAO_POPULACAO_INDICADOR <- recodificar_condicao_pop_35b(
  coalesce_colunas_35b(base_trabalho_complementar, candidatas_basicas_35b$condicao_populacao)
)
base_trabalho_complementar$CONDICAO_ATIVIDADE_INDICADOR <- recodificar_condicao_atividade_35b(
  coalesce_colunas_35b(base_trabalho_complementar, candidatas_basicas_35b$condicao_atividade)
)
base_trabalho_complementar$COD_REGIAO_INDICADOR <- coalesce_colunas_35b(base_trabalho_complementar, candidatas_basicas_35b$cod_regiao, "Não informado")
base_trabalho_complementar$COD_SETOR_INDICADOR <- coalesce_colunas_35b(base_trabalho_complementar, candidatas_basicas_35b$cod_setor, "Não informado")
base_trabalho_complementar$COD_DR_INDICADOR <- coalesce_colunas_35b(base_trabalho_complementar, candidatas_basicas_35b$cod_dr, "Não informado")
base_trabalho_complementar$MEIO_INDICADOR <- coalesce_colunas_35b(base_trabalho_complementar, candidatas_basicas_35b$meio, "Não informado")

base_trabalho_complementar$MOTIVO_NAO_TRABALHOU_OUTRO_INDICADOR <- padronizar_texto_35b(
  coalesce_colunas_35b(base_trabalho_complementar, candidatas_trabalho_35b$motivo_nao_trabalhou_outro)
)
base_trabalho_complementar$PROFISSAO_INDICADOR <- padronizar_texto_35b(
  coalesce_colunas_35b(base_trabalho_complementar, candidatas_trabalho_35b$profissao)
)
base_trabalho_complementar$RAMO_ATIVIDADE_INDICADOR <- padronizar_texto_35b(
  coalesce_colunas_35b(base_trabalho_complementar, candidatas_trabalho_35b$ramo_atividade)
)
base_trabalho_complementar$CATEGORIA_SOCIOPROFISSIONAL_INDICADOR <- recodificar_categoria_socioprofissional_35b(
  coalesce_colunas_35b(base_trabalho_complementar, candidatas_trabalho_35b$categoria_socioprofissional)
)
base_trabalho_complementar$SETOR_INSTITUCIONAL_INDICADOR <- recodificar_setor_institucional_35b(
  coalesce_colunas_35b(base_trabalho_complementar, candidatas_trabalho_35b$setor_institucional)
)
base_trabalho_complementar$RENDIMENTO_MENSAL_INDICADOR <- como_numero_35b(
  coalesce_colunas_35b(base_trabalho_complementar, candidatas_trabalho_35b$rendimento_mensal)
)
base_trabalho_complementar$FAIXA_RENDIMENTO_INDICADOR <- recodificar_faixa_rendimento_35b(
  coalesce_colunas_35b(base_trabalho_complementar, candidatas_trabalho_35b$faixa_rendimento)
)

base_trabalho_complementar$FLAG_RESIDENTE <- base_trabalho_complementar$CONDICAO_POPULACAO_INDICADOR %in% c(
  "Residente presente", "Residente ausente", "Residente - presença não informada"
)
base_trabalho_complementar$FLAG_OCUPADO <- base_trabalho_complementar$CONDICAO_ATIVIDADE_INDICADOR == "Ocupado"
base_trabalho_complementar$FLAG_IDADE_VALIDA <- !is.na(base_trabalho_complementar$IDADE_INDICADOR) &
  base_trabalho_complementar$IDADE_INDICADOR >= 0 &
  base_trabalho_complementar$IDADE_INDICADOR <= 130
base_trabalho_complementar$FLAG_PIA_15_MAIS <- base_trabalho_complementar$FLAG_IDADE_VALIDA &
  base_trabalho_complementar$IDADE_INDICADOR >= 15
base_trabalho_complementar$FLAG_OCUPADO_15_MAIS <- base_trabalho_complementar$FLAG_RESIDENTE &
  base_trabalho_complementar$FLAG_PIA_15_MAIS &
  base_trabalho_complementar$FLAG_OCUPADO
base_trabalho_complementar$FLAG_RENDIMENTO_VALIDO <- !is.na(base_trabalho_complementar$RENDIMENTO_MENSAL_INDICADOR) &
  base_trabalho_complementar$RENDIMENTO_MENSAL_INDICADOR >= 0

# ============================================================
# 7. Diagnóstico de variáveis detectadas
# ============================================================

variaveis_trabalho_complementares_detectadas <- data.frame(
  bloco = names(candidatas_trabalho_35b),
  variaveis_encontradas = vapply(candidatas_trabalho_35b, function(v) {
    enc <- v[v %in% names(base_trabalho_complementar)]
    if (length(enc) == 0) "Nenhuma" else paste(enc, collapse = "; ")
  }, character(1)),
  primeira_usada = vapply(candidatas_trabalho_35b, function(v) {
    enc <- v[v %in% names(base_trabalho_complementar)]
    if (length(enc) == 0) NA_character_ else enc[1]
  }, character(1)),
  stringsAsFactors = FALSE
)

# ============================================================
# 8. Funções de tabulação complementar
# ============================================================

calcular_distribuicao_35b <- function(df, grupo_cols = NULL, var, nivel, filtro_logico = NULL, top_n = Inf) {
  if (!var %in% names(df)) return(data.frame())
  
  df_res <- df |> dplyr::filter(.data$FLAG_RESIDENTE)
  
  if (!is.null(filtro_logico)) {
    df_res <- df_res[filtro_logico(df_res), , drop = FALSE]
  }
  
  df_res <- df_res |>
    dplyr::mutate(CATEGORIA = as.character(.data[[var]])) |>
    dplyr::mutate(CATEGORIA = dplyr::if_else(is.na(.data$CATEGORIA) | trimws(.data$CATEGORIA) == "", "Não informado", .data$CATEGORIA))
  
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

calcular_metricas_rendimento <- function(df, grupo_cols = NULL, nivel = "País") {
  df_res <- df |>
    dplyr::filter(.data$FLAG_OCUPADO_15_MAIS)
  
  grupo_cols <- if (is.null(grupo_cols)) character() else grupo_cols[grupo_cols %in% names(df_res)]
  
  resumir <- function(data) {
    data |>
      dplyr::summarise(
        ocupados_15_mais = dplyr::n(),
        ocupados_com_rendimento_valido = sum(.data$FLAG_RENDIMENTO_VALIDO, na.rm = TRUE),
        ocupados_sem_rendimento_valido = sum(!.data$FLAG_RENDIMENTO_VALIDO, na.rm = TRUE),
        rendimento_medio = mean(.data$RENDIMENTO_MENSAL_INDICADOR[.data$FLAG_RENDIMENTO_VALIDO], na.rm = TRUE),
        rendimento_mediano = stats::median(.data$RENDIMENTO_MENSAL_INDICADOR[.data$FLAG_RENDIMENTO_VALIDO], na.rm = TRUE),
        rendimento_minimo = suppressWarnings(min(.data$RENDIMENTO_MENSAL_INDICADOR[.data$FLAG_RENDIMENTO_VALIDO], na.rm = TRUE)),
        rendimento_maximo = suppressWarnings(max(.data$RENDIMENTO_MENSAL_INDICADOR[.data$FLAG_RENDIMENTO_VALIDO], na.rm = TRUE)),
        rendimento_p25 = suppressWarnings(stats::quantile(.data$RENDIMENTO_MENSAL_INDICADOR[.data$FLAG_RENDIMENTO_VALIDO], 0.25, na.rm = TRUE, names = FALSE)),
        rendimento_p75 = suppressWarnings(stats::quantile(.data$RENDIMENTO_MENSAL_INDICADOR[.data$FLAG_RENDIMENTO_VALIDO], 0.75, na.rm = TRUE, names = FALSE)),
        .groups = "drop"
      )
  }
  
  if (length(grupo_cols) == 0) {
    out <- resumir(df_res) |>
      dplyr::mutate(nivel_agregacao = nivel, .before = 1)
  } else {
    out <- df_res |>
      dplyr::group_by(dplyr::across(dplyr::all_of(grupo_cols))) |>
      resumir() |>
      dplyr::mutate(nivel_agregacao = nivel, .before = 1)
  }
  
  out |>
    dplyr::mutate(
      prop_com_rendimento_valido = safe_div(.data$ocupados_com_rendimento_valido, .data$ocupados_15_mais, 100),
      tipo_resultado = "Preliminar - não oficial"
    )
}

corrigir_inf_nan <- function(df) {
  df[] <- lapply(df, function(x) {
    if (is.numeric(x)) {
      x[is.nan(x) | is.infinite(x)] <- NA_real_
    }
    x
  })
  df
}

# ============================================================
# 9. Calcular produtos complementares
# ============================================================

diagnostico_base_trabalho_complementar <- data.frame(
  indicador = c(
    "Registros na base complementar",
    "População residente preliminar",
    "Ocupados residentes 15+",
    "Ocupados 15+ com profissão/ocupação informada",
    "Ocupados 15+ com ramo de atividade informado",
    "Ocupados 15+ com categoria socioprofissional informada",
    "Ocupados 15+ com setor institucional informado",
    "Ocupados 15+ com rendimento mensal válido",
    "Ocupados 15+ com faixa de rendimento informada",
    "Não ocupados 15+ com motivo aberto informado"
  ),
  valor = c(
    nrow(base_trabalho_complementar),
    sum(base_trabalho_complementar$FLAG_RESIDENTE, na.rm = TRUE),
    sum(base_trabalho_complementar$FLAG_OCUPADO_15_MAIS, na.rm = TRUE),
    sum(base_trabalho_complementar$FLAG_OCUPADO_15_MAIS & !valor_vazio_35b(base_trabalho_complementar$PROFISSAO_INDICADOR), na.rm = TRUE),
    sum(base_trabalho_complementar$FLAG_OCUPADO_15_MAIS & !valor_vazio_35b(base_trabalho_complementar$RAMO_ATIVIDADE_INDICADOR), na.rm = TRUE),
    sum(base_trabalho_complementar$FLAG_OCUPADO_15_MAIS & !base_trabalho_complementar$CATEGORIA_SOCIOPROFISSIONAL_INDICADOR %in% c("Não informado", "Não sabe/não informado"), na.rm = TRUE),
    sum(base_trabalho_complementar$FLAG_OCUPADO_15_MAIS & !base_trabalho_complementar$SETOR_INSTITUCIONAL_INDICADOR %in% c("Não informado", "Não sabe/não informado"), na.rm = TRUE),
    sum(base_trabalho_complementar$FLAG_OCUPADO_15_MAIS & base_trabalho_complementar$FLAG_RENDIMENTO_VALIDO, na.rm = TRUE),
    sum(base_trabalho_complementar$FLAG_OCUPADO_15_MAIS & !base_trabalho_complementar$FAIXA_RENDIMENTO_INDICADOR %in% c("Não informado", "Não sabe/não informado"), na.rm = TRUE),
    sum(base_trabalho_complementar$FLAG_RESIDENTE & base_trabalho_complementar$FLAG_PIA_15_MAIS & !base_trabalho_complementar$FLAG_OCUPADO & !valor_vazio_35b(base_trabalho_complementar$MOTIVO_NAO_TRABALHOU_OUTRO_INDICADOR), na.rm = TRUE)
  ),
  stringsAsFactors = FALSE
) |>
  dplyr::mutate(
    percentual_sobre_base = safe_div(.data$valor, nrow(base_trabalho_complementar), 100),
    tipo_resultado = "Diagnóstico preliminar"
  )

# Variáveis abertas: top 100 no país e top 30 por região.
top_profissao_ocupados_pais <- calcular_distribuicao_35b(
  base_trabalho_complementar,
  NULL,
  "PROFISSAO_INDICADOR",
  "Ocupados 15+ - país",
  function(d) d$FLAG_OCUPADO_15_MAIS,
  top_n = 100
)

top_profissao_ocupados_regiao <- calcular_distribuicao_35b(
  base_trabalho_complementar,
  c("COD_REGIAO_INDICADOR"),
  "PROFISSAO_INDICADOR",
  "Ocupados 15+ - região",
  function(d) d$FLAG_OCUPADO_15_MAIS,
  top_n = 30
)

top_ramo_atividade_ocupados_pais <- calcular_distribuicao_35b(
  base_trabalho_complementar,
  NULL,
  "RAMO_ATIVIDADE_INDICADOR",
  "Ocupados 15+ - país",
  function(d) d$FLAG_OCUPADO_15_MAIS,
  top_n = 100
)

top_ramo_atividade_ocupados_regiao <- calcular_distribuicao_35b(
  base_trabalho_complementar,
  c("COD_REGIAO_INDICADOR"),
  "RAMO_ATIVIDADE_INDICADOR",
  "Ocupados 15+ - região",
  function(d) d$FLAG_OCUPADO_15_MAIS,
  top_n = 30
)

top_motivo_aberto_nao_trabalhou <- calcular_distribuicao_35b(
  base_trabalho_complementar,
  NULL,
  "MOTIVO_NAO_TRABALHOU_OUTRO_INDICADOR",
  "Não ocupados 15+ - país",
  function(d) d$FLAG_PIA_15_MAIS & !d$FLAG_OCUPADO,
  top_n = 100
)

# Variáveis categóricas.
dist_categoria_socioprofissional_ocupados <- calcular_distribuicao_35b(
  base_trabalho_complementar,
  NULL,
  "CATEGORIA_SOCIOPROFISSIONAL_INDICADOR",
  "Ocupados 15+ - país",
  function(d) d$FLAG_OCUPADO_15_MAIS,
  top_n = Inf
)

dist_categoria_socioprofissional_regiao <- calcular_distribuicao_35b(
  base_trabalho_complementar,
  c("COD_REGIAO_INDICADOR"),
  "CATEGORIA_SOCIOPROFISSIONAL_INDICADOR",
  "Ocupados 15+ - região",
  function(d) d$FLAG_OCUPADO_15_MAIS,
  top_n = Inf
)

dist_setor_institucional_ocupados <- calcular_distribuicao_35b(
  base_trabalho_complementar,
  NULL,
  "SETOR_INSTITUCIONAL_INDICADOR",
  "Ocupados 15+ - país",
  function(d) d$FLAG_OCUPADO_15_MAIS,
  top_n = Inf
)

dist_setor_institucional_regiao <- calcular_distribuicao_35b(
  base_trabalho_complementar,
  c("COD_REGIAO_INDICADOR"),
  "SETOR_INSTITUCIONAL_INDICADOR",
  "Ocupados 15+ - região",
  function(d) d$FLAG_OCUPADO_15_MAIS,
  top_n = Inf
)

dist_faixa_rendimento_ocupados <- calcular_distribuicao_35b(
  base_trabalho_complementar,
  NULL,
  "FAIXA_RENDIMENTO_INDICADOR",
  "Ocupados 15+ - país",
  function(d) d$FLAG_OCUPADO_15_MAIS,
  top_n = Inf
)

dist_faixa_rendimento_regiao <- calcular_distribuicao_35b(
  base_trabalho_complementar,
  c("COD_REGIAO_INDICADOR"),
  "FAIXA_RENDIMENTO_INDICADOR",
  "Ocupados 15+ - região",
  function(d) d$FLAG_OCUPADO_15_MAIS,
  top_n = Inf
)

# Métricas de rendimento monetário.
metricas_rendimento_pais <- calcular_metricas_rendimento(base_trabalho_complementar, NULL, "País") |> corrigir_inf_nan()
metricas_rendimento_regiao <- calcular_metricas_rendimento(base_trabalho_complementar, c("COD_REGIAO_INDICADOR"), "Região") |> corrigir_inf_nan()
metricas_rendimento_sexo <- calcular_metricas_rendimento(base_trabalho_complementar, c("SEXO_INDICADOR"), "Sexo") |> corrigir_inf_nan()
metricas_rendimento_meio <- calcular_metricas_rendimento(base_trabalho_complementar, c("MEIO_INDICADOR"), "Meio urbano/rural") |> corrigir_inf_nan()

metricas_rendimento_consolidadas <- dplyr::bind_rows(
  metricas_rendimento_pais,
  metricas_rendimento_regiao,
  metricas_rendimento_sexo,
  metricas_rendimento_meio
)

# ============================================================
# 10. Salvar produtos
# ============================================================

pasta_ind_trab_complementar <- criar_pasta(
  file.path(pastas_indicadores$indicadores_trabalho, "complementares")
)
pasta_graficos <- criar_pasta(pastas_indicadores$graficos)

produtos_trabalho_complementares <- list(
  base_trabalho_complementar = base_trabalho_complementar,
  variaveis_trabalho_complementares_detectadas = variaveis_trabalho_complementares_detectadas,
  diagnostico_base_trabalho_complementar = diagnostico_base_trabalho_complementar,
  top_profissao_ocupados_pais = top_profissao_ocupados_pais,
  top_profissao_ocupados_regiao = top_profissao_ocupados_regiao,
  top_ramo_atividade_ocupados_pais = top_ramo_atividade_ocupados_pais,
  top_ramo_atividade_ocupados_regiao = top_ramo_atividade_ocupados_regiao,
  top_motivo_aberto_nao_trabalhou = top_motivo_aberto_nao_trabalhou,
  dist_categoria_socioprofissional_ocupados = dist_categoria_socioprofissional_ocupados,
  dist_categoria_socioprofissional_regiao = dist_categoria_socioprofissional_regiao,
  dist_setor_institucional_ocupados = dist_setor_institucional_ocupados,
  dist_setor_institucional_regiao = dist_setor_institucional_regiao,
  dist_faixa_rendimento_ocupados = dist_faixa_rendimento_ocupados,
  dist_faixa_rendimento_regiao = dist_faixa_rendimento_regiao,
  metricas_rendimento_pais = metricas_rendimento_pais,
  metricas_rendimento_regiao = metricas_rendimento_regiao,
  metricas_rendimento_sexo = metricas_rendimento_sexo,
  metricas_rendimento_meio = metricas_rendimento_meio,
  metricas_rendimento_consolidadas = metricas_rendimento_consolidadas
)

arquivo_produtos_35b_rds <- file.path(
  pasta_ind_trab_complementar,
  paste0("produtos_indicadores_trabalho_complementares_", id_execucao_indicadores, ".rds")
)

arquivo_produtos_35b_atual_rds <- file.path(
  pasta_ind_trab_complementar,
  "produtos_indicadores_trabalho_complementares_atual.rds"
)

arquivo_base_35b_rds <- file.path(
  pasta_ind_trab_complementar,
  paste0("base_trabalho_complementar_", id_execucao_indicadores, ".rds")
)

arquivo_base_35b_atual_rds <- file.path(
  pasta_ind_trab_complementar,
  "base_trabalho_complementar_atual.rds"
)

salvar_rds_seguro(produtos_trabalho_complementares, arquivo_produtos_35b_rds)
salvar_rds_seguro(produtos_trabalho_complementares, arquivo_produtos_35b_atual_rds)
salvar_rds_seguro(base_trabalho_complementar, arquivo_base_35b_rds)
salvar_rds_seguro(base_trabalho_complementar, arquivo_base_35b_atual_rds)

tabelas_csv <- list(
  variaveis_trabalho_complementares_detectadas = variaveis_trabalho_complementares_detectadas,
  diagnostico_base_trabalho_complementar = diagnostico_base_trabalho_complementar,
  top_profissao_ocupados_pais = top_profissao_ocupados_pais,
  top_profissao_ocupados_regiao = top_profissao_ocupados_regiao,
  top_ramo_atividade_ocupados_pais = top_ramo_atividade_ocupados_pais,
  top_ramo_atividade_ocupados_regiao = top_ramo_atividade_ocupados_regiao,
  top_motivo_aberto_nao_trabalhou = top_motivo_aberto_nao_trabalhou,
  dist_categoria_socioprofissional_ocupados = dist_categoria_socioprofissional_ocupados,
  dist_categoria_socioprofissional_regiao = dist_categoria_socioprofissional_regiao,
  dist_setor_institucional_ocupados = dist_setor_institucional_ocupados,
  dist_setor_institucional_regiao = dist_setor_institucional_regiao,
  dist_faixa_rendimento_ocupados = dist_faixa_rendimento_ocupados,
  dist_faixa_rendimento_regiao = dist_faixa_rendimento_regiao,
  metricas_rendimento_pais = metricas_rendimento_pais,
  metricas_rendimento_regiao = metricas_rendimento_regiao,
  metricas_rendimento_sexo = metricas_rendimento_sexo,
  metricas_rendimento_meio = metricas_rendimento_meio,
  metricas_rendimento_consolidadas = metricas_rendimento_consolidadas
)

arquivos_csv_gerados <- list()

for (nm in names(tabelas_csv)) {
  arq <- file.path(
    pasta_ind_trab_complementar,
    paste0(nm, "_", id_execucao_indicadores, ".csv")
  )
  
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

arquivos_graficos <- data.frame(
  grafico = character(),
  arquivo = character(),
  status = character(),
  stringsAsFactors = FALSE
)

registrar_grafico <- function(nome_grafico, arquivo, status) {
  data.frame(grafico = nome_grafico, arquivo = arquivo, status = status, stringsAsFactors = FALSE)
}

if (usar_ggplot2) {
  # Categoria socioprofissional dos ocupados.
  grafico_categoria <- file.path(
    pasta_graficos,
    paste0("grafico_categoria_socioprofissional_ocupados_", id_execucao_indicadores, ".png")
  )
  
  tryCatch({
    dados_categoria <- dist_categoria_socioprofissional_ocupados |>
      dplyr::filter(!is.na(.data$CATEGORIA), .data$CATEGORIA != "Não informado") |>
      dplyr::mutate(CATEGORIA_PLOT = stats::reorder(as.character(.data$CATEGORIA), .data$frequencia))
    
    if (nrow(dados_categoria) > 0) {
      p1 <- ggplot2::ggplot(dados_categoria, ggplot2::aes(x = .data$CATEGORIA_PLOT, y = .data$frequencia)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(
          title = "Categoria socioprofissional dos ocupados 15+ - preliminar",
          x = NULL,
          y = "Frequência"
        ) +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_categoria, p1, width = 10, height = 6, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Categoria socioprofissional dos ocupados", grafico_categoria, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Categoria socioprofissional dos ocupados", grafico_categoria, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Categoria socioprofissional dos ocupados", grafico_categoria, paste("erro:", conditionMessage(e))))
  })
  
  # Setor institucional dos ocupados.
  grafico_setor <- file.path(
    pasta_graficos,
    paste0("grafico_setor_institucional_ocupados_", id_execucao_indicadores, ".png")
  )
  
  tryCatch({
    dados_setor <- dist_setor_institucional_ocupados |>
      dplyr::filter(!is.na(.data$CATEGORIA), .data$CATEGORIA != "Não informado") |>
      dplyr::mutate(CATEGORIA_PLOT = stats::reorder(as.character(.data$CATEGORIA), .data$frequencia))
    
    if (nrow(dados_setor) > 0) {
      p2 <- ggplot2::ggplot(dados_setor, ggplot2::aes(x = .data$CATEGORIA_PLOT, y = .data$frequencia)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(
          title = "Setor institucional dos ocupados 15+ - preliminar",
          x = NULL,
          y = "Frequência"
        ) +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_setor, p2, width = 10, height = 6, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Setor institucional dos ocupados", grafico_setor, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Setor institucional dos ocupados", grafico_setor, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Setor institucional dos ocupados", grafico_setor, paste("erro:", conditionMessage(e))))
  })
  
  # Faixa de rendimento dos ocupados.
  grafico_faixa_rendimento <- file.path(
    pasta_graficos,
    paste0("grafico_faixa_rendimento_ocupados_", id_execucao_indicadores, ".png")
  )
  
  tryCatch({
    dados_faixa <- dist_faixa_rendimento_ocupados |>
      dplyr::filter(!is.na(.data$CATEGORIA), .data$CATEGORIA != "Não informado")
    
    if (nrow(dados_faixa) > 0) {
      p3 <- ggplot2::ggplot(dados_faixa, ggplot2::aes(x = .data$CATEGORIA, y = .data$frequencia)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(
          title = "Faixa de rendimento bruto mensal dos ocupados 15+ - preliminar",
          x = "Faixa de rendimento",
          y = "Frequência"
        ) +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_faixa_rendimento, p3, width = 10, height = 6, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Faixa de rendimento dos ocupados", grafico_faixa_rendimento, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Faixa de rendimento dos ocupados", grafico_faixa_rendimento, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Faixa de rendimento dos ocupados", grafico_faixa_rendimento, paste("erro:", conditionMessage(e))))
  })
  
  # Rendimento mediano por região.
  grafico_rendimento_regiao <- file.path(
    pasta_graficos,
    paste0("grafico_rendimento_mediano_regiao_", id_execucao_indicadores, ".png")
  )
  
  tryCatch({
    dados_rend_reg <- metricas_rendimento_regiao |>
      dplyr::filter(!is.na(.data$rendimento_mediano)) |>
      dplyr::mutate(COD_REGIAO_PLOT = stats::reorder(as.character(.data$COD_REGIAO_INDICADOR), .data$rendimento_mediano))
    
    if (nrow(dados_rend_reg) > 0) {
      p4 <- ggplot2::ggplot(dados_rend_reg, ggplot2::aes(x = .data$COD_REGIAO_PLOT, y = .data$rendimento_mediano)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(
          title = "Rendimento bruto mensal mediano dos ocupados 15+ por região - preliminar",
          x = "Região",
          y = "Rendimento mediano"
        ) +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_rendimento_regiao, p4, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Rendimento mediano por região", grafico_rendimento_regiao, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Rendimento mediano por região", grafico_rendimento_regiao, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Rendimento mediano por região", grafico_rendimento_regiao, paste("erro:", conditionMessage(e))))
  })
} else {
  arquivos_graficos <- data.frame(
    grafico = c(
      "Categoria socioprofissional dos ocupados",
      "Setor institucional dos ocupados",
      "Faixa de rendimento dos ocupados",
      "Rendimento mediano por região"
    ),
    arquivo = NA_character_,
    status = "não gerado: pacote ggplot2 ausente",
    stringsAsFactors = FALSE
  )
}

salvar_csv_seguro(
  arquivos_graficos,
  file.path(pasta_ind_trab_complementar, paste0("graficos_indicadores_trabalho_complementares_", id_execucao_indicadores, ".csv"))
)

# ============================================================
# 12. Relatório HTML
# ============================================================

formatar_indicadores_chave_35b <- function(metricas_pais, diagnostico) {
  campos <- c(
    "ocupados_15_mais",
    "ocupados_com_rendimento_valido",
    "prop_com_rendimento_valido",
    "rendimento_medio",
    "rendimento_mediano",
    "rendimento_p25",
    "rendimento_p75",
    "rendimento_minimo",
    "rendimento_maximo"
  )
  
  rotulos <- c(
    "Ocupados residentes 15+",
    "Ocupados 15+ com rendimento válido",
    "Ocupados 15+ com rendimento válido (%)",
    "Rendimento médio",
    "Rendimento mediano",
    "Rendimento p25",
    "Rendimento p75",
    "Rendimento mínimo",
    "Rendimento máximo"
  )
  
  valores <- vapply(campos, function(campo) {
    if (campo %in% names(metricas_pais)) as.numeric(metricas_pais[[campo]][1]) else NA_real_
  }, numeric(1))
  
  data.frame(indicador = rotulos, valor = round(valores, 3), stringsAsFactors = FALSE)
}

indicadores_chave_35b <- formatar_indicadores_chave_35b(metricas_rendimento_pais, diagnostico_base_trabalho_complementar)

img_html <- function(arquivo, titulo) {
  if (is.na(arquivo) || !file.exists(arquivo)) return("")
  paste0(
    "<h3>", esc_html(titulo), "</h3>",
    "<p><img src='", esc_html(normalizar_caminho(arquivo)), "' style='max-width:100%;height:auto;border:1px solid #ddd;'></p>"
  )
}

html_graficos <- paste0(vapply(seq_len(nrow(arquivos_graficos)), function(i) {
  if (arquivos_graficos$status[i] == "gerado") {
    img_html(arquivos_graficos$arquivo[i], arquivos_graficos$grafico[i])
  } else {
    paste0("<p><em>", esc_html(arquivos_graficos$grafico[i]), ": ", esc_html(arquivos_graficos$status[i]), "</em></p>")
  }
}, character(1)), collapse = "\n")

corpo_relatorio_35b <- paste0(
  "<h1>RGPH4 - Análises complementares de trabalho e rendimento</h1>",
  "<p><strong>ID da execução:</strong> <span class='mono'>", esc_html(id_execucao_indicadores), "</span></p>",
  "<p><strong>Data/hora:</strong> ", esc_html(format(Sys.time(), "%Y-%m-%d %H:%M:%S")), "</p>",
  "<div class='nota'><strong>Aviso metodológico:</strong> Produtos preliminares, internos e não oficiais. As variáveis abertas de profissão/ocupação e atividade econômica são apresentadas como respostas textuais, sem codificação automática.</div>",
  "<h2>1. Indicadores-chave de rendimento - país</h2>", criar_tabela_html(indicadores_chave_35b),
  "<h2>2. Diagnóstico da base complementar</h2>", criar_tabela_html(diagnostico_base_trabalho_complementar),
  "<h2>3. Variáveis complementares detectadas</h2>", criar_tabela_html(variaveis_trabalho_complementares_detectadas),
  "<h2>4. Categoria socioprofissional dos ocupados 15+</h2>", criar_tabela_html(dist_categoria_socioprofissional_ocupados),
  "<h2>5. Setor institucional dos ocupados 15+</h2>", criar_tabela_html(dist_setor_institucional_ocupados),
  "<h2>6. Faixa de rendimento dos ocupados 15+</h2>", criar_tabela_html(dist_faixa_rendimento_ocupados),
  "<h2>7. Métricas de rendimento por região</h2>", criar_tabela_html(metricas_rendimento_regiao),
  "<h2>8. Top 100 profissões/ocupações declaradas - ocupados 15+</h2>", criar_tabela_html(top_profissao_ocupados_pais),
  "<h2>9. Top 100 atividades econômicas declaradas - ocupados 15+</h2>", criar_tabela_html(top_ramo_atividade_ocupados_pais),
  "<h2>10. Motivo aberto por que não trabalhou</h2>", criar_tabela_html(top_motivo_aberto_nao_trabalhou),
  "<h2>11. Gráficos exploratórios</h2>", html_graficos,
  "<h2>12. Arquivos gerados</h2>", criar_tabela_html(dplyr::bind_rows(
    data.frame(
      produto = "produtos_indicadores_trabalho_complementares_rds",
      tipo = "rds",
      arquivo = arquivo_produtos_35b_rds,
      linhas = NA_integer_,
      colunas = NA_integer_,
      stringsAsFactors = FALSE
    ),
    arquivos_csv_gerados,
    data.frame(
      produto = arquivos_graficos$grafico,
      tipo = "png",
      arquivo = arquivos_graficos$arquivo,
      linhas = NA_integer_,
      colunas = NA_integer_,
      stringsAsFactors = FALSE
    )
  )),
  "<div class='rodape'>Relatório gerado automaticamente pelo script 35b_calcular_indicadores_trabalho_complementares.R.</div>"
)

arquivo_relatorio_35b <- file.path(
  pasta_ind_trab_complementar,
  paste0("relatorio_indicadores_trabalho_complementares_", id_execucao_indicadores, ".html")
)

gerar_html_simples(
  "RGPH4 - Trabalho complementar e rendimento",
  corpo_relatorio_35b,
  arquivo_relatorio_35b
)

arquivo_relatorio_35b_relatorios <- file.path(
  pastas_indicadores$relatorios,
  paste0("relatorio_indicadores_trabalho_complementares_", id_execucao_indicadores, ".html")
)

gerar_html_simples(
  "RGPH4 - Trabalho complementar e rendimento",
  corpo_relatorio_35b,
  arquivo_relatorio_35b_relatorios
)

# ============================================================
# 13. Resumo final da execução
# ============================================================

fim_script_35b <- Sys.time()
duracao_script_35b <- difftime(fim_script_35b, inicio_script_35b, units = "secs")

resumo_execucao_script_35b <- data.frame(
  id_execucao_indicadores = id_execucao_indicadores,
  script = "35b_calcular_indicadores_trabalho_complementares.R",
  inicio = format(inicio_script_35b, "%Y-%m-%d %H:%M:%S"),
  fim = format(fim_script_35b, "%Y-%m-%d %H:%M:%S"),
  duracao_segundos = as.numeric(duracao_script_35b),
  registros_individuos = nrow(base_trabalho_complementar),
  ocupados_15_mais = metricas_rendimento_pais$ocupados_15_mais[1],
  ocupados_com_rendimento_valido = metricas_rendimento_pais$ocupados_com_rendimento_valido[1],
  rendimento_medio = metricas_rendimento_pais$rendimento_medio[1],
  rendimento_mediano = metricas_rendimento_pais$rendimento_mediano[1],
  arquivo_produtos_rds = arquivo_produtos_35b_rds,
  relatorio_html = arquivo_relatorio_35b,
  stringsAsFactors = FALSE
)

salvar_csv_seguro(
  resumo_execucao_script_35b,
  file.path(pasta_ind_trab_complementar, paste0("resumo_execucao_script_35b_", id_execucao_indicadores, ".csv"))
)

salvar_rds_seguro(
  resumo_execucao_script_35b,
  file.path(pasta_ind_trab_complementar, paste0("resumo_execucao_script_35b_", id_execucao_indicadores, ".rds"))
)

cat("\nAnálises complementares de trabalho e rendimento calculadas.\n")
cat("Registros na base complementar:", nrow(base_trabalho_complementar), "\n")
cat("Ocupados 15+:", metricas_rendimento_pais$ocupados_15_mais[1], "\n")
cat("Ocupados 15+ com rendimento válido:", metricas_rendimento_pais$ocupados_com_rendimento_valido[1], "\n")
cat("Rendimento médio:", round(metricas_rendimento_pais$rendimento_medio[1], 2), "\n")
cat("Rendimento mediano:", round(metricas_rendimento_pais$rendimento_mediano[1], 2), "\n")
cat("Produtos RDS:", arquivo_produtos_35b_rds, "\n")
cat("Relatório HTML:", arquivo_relatorio_35b, "\n")
cat("Duração:", round(as.numeric(duracao_script_35b), 2), "segundos\n")
cat("============================================================\n")
