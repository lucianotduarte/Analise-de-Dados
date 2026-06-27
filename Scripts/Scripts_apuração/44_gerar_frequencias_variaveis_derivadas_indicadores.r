# -*- coding: UTF-8 -*-
# ============================================================
# RGPH4 - Etapa 3: Indicadores derivados preliminares
# Script 44: Gerar frequências das variáveis derivadas dos indicadores
# Arquivo: 44_gerar_frequencias_variaveis_derivadas_indicadores.R
# ============================================================
# Objetivo:
# - Carregar a configuração da Etapa 3.
# - Localizar e carregar os produtos gerados pelos scripts 33 a 41.
# - Extrair as bases derivadas usadas nos indicadores preliminares.
# - Identificar variáveis derivadas e padronizadas, especialmente:
#   * FLAG_*
#   * GRUPO_*
#   * *_INDICADOR
#   * *_DERIVADO
#   * *_VALIDO / *_VALIDA
#   * *_INFORMADO / *_INFORMADA
# - Gerar frequências absolutas e relativas dessas variáveis por base temática.
# - Gerar resumos numéricos para variáveis derivadas numéricas.
# - Gerar diagnóstico de variáveis constantes, vazias, com alta ausência,
#   alta cardinalidade e potenciais inconsistências de flags.
# - Gerar saídas em RDS, CSV, HTML e gráficos básicos.
#
# Observação metodológica:
# As frequências produzidas neste script são preliminares, internas e não oficiais.
# Elas servem para controle exploratório das variáveis derivadas que sustentam os
# indicadores da Etapa 3. Não substituem as tabulações finais editadas, imputadas
# e validadas oficialmente.
# ============================================================

options(stringsAsFactors = FALSE, scipen = 999, encoding = "UTF-8", warn = 1)

inicio_script_44 <- Sys.time()

cat("============================================================\n")
cat("RGPH4 - Etapa 3: Script 44 - Frequências das variáveis derivadas dos indicadores\n")
cat("Início:", format(inicio_script_44, "%Y-%m-%d %H:%M:%S"), "\n")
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

pacotes_obrigatorios_44 <- c("dplyr", "readr", "stringr", "tidyr")
pacotes_ausentes_44 <- pacotes_obrigatorios_44[
  !vapply(pacotes_obrigatorios_44, requireNamespace, logical(1), quietly = TRUE)
]

if (length(pacotes_ausentes_44) > 0) {
  stop(
    "Pacotes obrigatórios ausentes para o script 44: ",
    paste(pacotes_ausentes_44, collapse = ", "),
    ". Instale com install.packages(c(",
    paste(sprintf('"%s"', pacotes_ausentes_44), collapse = ", "),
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
# 4. Parâmetros do script 44
# ============================================================

# Variáveis derivadas com muitos valores distintos podem gerar CSV enorme.
# Quando o número de categorias excede este limite, o script salva apenas as
# principais categorias e agrupa o restante em "Demais valores".
limite_categorias_completo <- 5000
top_n_alta_cardinalidade <- 200

# Número máximo de linhas da tabela de frequências longa em CSV. O RDS guarda
# a frequência completa/topada conforme regra acima.
limite_linhas_csv_frequencias <- 1000000

# Se TRUE, inclui variáveis geográficas derivadas, como COD_REGIAO_INDICADOR,
# COD_SETOR_INDICADOR e COD_DR_INDICADOR. Elas podem gerar muitos registros,
# especialmente COD_DR_INDICADOR.
incluir_variaveis_geograficas_derivadas <- TRUE

# Se TRUE, considera como derivadas também variáveis numéricas de indicadores
# sintéticos presentes nas bases, mesmo sem sufixo/prefixo típico.
incluir_variaveis_numericas_sinteticas <- FALSE

# ============================================================
# 5. Funções auxiliares do script 44
# ============================================================

remover_acentos_44 <- function(x) {
  x <- as.character(x)
  y <- suppressWarnings(iconv(x, from = "", to = "ASCII//TRANSLIT"))
  y[is.na(y)] <- x[is.na(y)]
  y
}

normalizar_nome_44 <- function(x) {
  x <- as.character(x)
  x <- remover_acentos_44(x)
  x <- tolower(trimws(x))
  x <- gsub("[[:space:]]+", "_", x)
  x <- gsub("[^a-z0-9_]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x
}

valor_vazio_44 <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

como_texto_valor_44 <- function(x) {
  x <- as.character(x)
  x <- trimws(x)
  x[x == "" | is.na(x)] <- NA_character_
  x
}

como_numero_44 <- function(x) {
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

corrigir_inf_nan_44 <- function(df) {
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

pasta_saida_indicadores_44 <- criar_pasta(obter_pasta_saida_indicadores())
pasta_frequencias_44 <- if (exists("pastas_indicadores", inherits = TRUE) && "frequencias_variaveis_derivadas_indicadores" %in% names(pastas_indicadores)) {
  criar_pasta(pastas_indicadores$frequencias_variaveis_derivadas_indicadores)
} else {
  criar_pasta(file.path(pasta_saida_indicadores_44, "frequencias_variaveis_derivadas_indicadores"))
}
pasta_graficos_44 <- if (exists("pastas_indicadores", inherits = TRUE) && "graficos" %in% names(pastas_indicadores)) {
  criar_pasta(pastas_indicadores$graficos)
} else {
  criar_pasta(file.path(pasta_saida_indicadores_44, "graficos"))
}
pasta_relatorios_44 <- if (exists("pastas_indicadores", inherits = TRUE) && "relatorios" %in% names(pastas_indicadores)) {
  criar_pasta(pastas_indicadores$relatorios)
} else {
  criar_pasta(file.path(pasta_saida_indicadores_44, "relatorios"))
}

if (!exists("id_execucao_indicadores", inherits = TRUE) || is.na(id_execucao_indicadores) || !nzchar(id_execucao_indicadores)) {
  id_execucao_indicadores <- format(Sys.time(), "%Y%m%d_%H%M%S")
}

localizar_produto <- function(candidatos_nome, padroes_nome = character()) {
  todos_rds <- list.files(pasta_saida_indicadores_44, pattern = "[.]rds$", full.names = TRUE, recursive = TRUE)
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

# ============================================================
# 6. Catálogo dos produtos esperados e extração das bases derivadas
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
  stringsAsFactors = FALSE
)

candidatos_base_por_tema <- list(
  demograficos = c("base_individuos_demografia", "base_demografia", "base_individuos"),
  educacao = c("base_individuos_educacao", "base_educacao", "base_individuos_demografia"),
  trabalho = c("base_individuos_trabalho", "base_trabalho", "base_individuos_demografia"),
  trabalho_complementares = c("base_individuos_trabalho_complementares", "base_trabalho_complementar", "base_trabalho_complementares", "base_individuos_trabalho"),
  nupcialidade_fecundidade = c("base_individuos_nupcialidade_fecundidade", "base_nupcialidade_fecundidade", "base_individuos_fecundidade", "base_individuos_nupcialidade"),
  migracao = c("base_migracao", "base_individuos_migracao", "base_individuos"),
  mortalidade = c("base_mortalidade", "base_obitos", "base_agregado_mortalidade"),
  emigracao = c("base_emigracao", "base_emigrantes", "base_agregado_emigracao"),
  agregado = c("base_agregado", "base_agregados", "base_agregado_familiar"),
  alojamento = c("base_alojamento", "base_alojamentos"),
  edificio = c("base_edificio", "base_edificios")
)

extrair_bases_derivadas_produto <- function(obj, nome_curto) {
  if (is.null(obj)) return(list())

  bases <- list()

  if (is.data.frame(obj)) {
    bases[[paste0(nome_curto, "__produto_dataframe")]] <- obj
    return(bases)
  }

  if (!is.list(obj)) return(list())

  candidatos <- candidatos_base_por_tema[[nome_curto]]
  candidatos <- candidatos[candidatos %in% names(obj)]

  for (nm in candidatos) {
    if (is.data.frame(obj[[nm]])) {
      bases[[paste0(nome_curto, "__", nm)]] <- as.data.frame(obj[[nm]], stringsAsFactors = FALSE)
    }
  }

  # Complemento: captura qualquer objeto dataframe cujo nome comece por base_ e
  # que ainda não tenha sido capturado pelos candidatos principais.
  nomes_base_genericos <- names(obj)[grepl("^base_", names(obj), ignore.case = TRUE)]
  nomes_base_genericos <- nomes_base_genericos[vapply(obj[nomes_base_genericos], is.data.frame, logical(1))]

  for (nm in nomes_base_genericos) {
    chave <- paste0(nome_curto, "__", nm)
    if (!chave %in% names(bases)) {
      bases[[chave]] <- as.data.frame(obj[[nm]], stringsAsFactors = FALSE)
    }
  }

  bases
}

produtos_carregados <- list()
bases_derivadas <- list()
diagnostico_produtos <- list()

for (i in seq_len(nrow(catalogo_produtos_esperados))) {
  item <- catalogo_produtos_esperados[i, ]
  arquivo <- localizar_produto(
    candidatos_nome = item$arquivo_atual_preferencial,
    padroes_nome = item$padrao_arquivo
  )

  leitura <- ler_produto_seguro(arquivo)
  produtos_carregados[[item$nome_curto]] <- leitura$objeto
  bases_item <- extrair_bases_derivadas_produto(leitura$objeto, item$nome_curto)

  if (length(bases_item) > 0) {
    for (nm in names(bases_item)) {
      bases_derivadas[[nm]] <- bases_item[[nm]]
    }
  }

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
    bases_extraidas = length(bases_item),
    nomes_bases_extraidas = ifelse(length(bases_item) == 0, NA_character_, paste(names(bases_item), collapse = "; ")),
    stringsAsFactors = FALSE
  )
}

diagnostico_produtos <- dplyr::bind_rows(diagnostico_produtos) |>
  dplyr::mutate(
    produto_disponivel = .data$status_produto == "carregado",
    situacao = dplyr::case_when(
      .data$status_produto == "carregado" & .data$bases_extraidas > 0 ~ "OK - produto e base derivada encontrados",
      .data$status_produto == "carregado" & .data$bases_extraidas == 0 ~ "Atenção - produto sem base derivada",
      .data$status_produto == "erro" ~ "Erro ao ler produto",
      TRUE ~ "Ausente"
    )
  )

if (length(bases_derivadas) == 0) {
  stop(
    "Nenhuma base derivada foi encontrada nos produtos dos scripts 33 a 41. ",
    "Execute antes os scripts temáticos de indicadores.",
    call. = FALSE
  )
}

# ============================================================
# 7. Identificar variáveis derivadas
# ============================================================

variavel_geografica_derivada <- function(nome) {
  nome_upper <- toupper(nome)
  nome_upper %in% c(
    "COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR", "COD_DR_INDICADOR", "COD_LOC_INDICADOR",
    "COD_REGIAO_PAD", "COD_SETOR_PAD", "COD_DR_PAD", "COD_LOC_PAD",
    "MEIO_INDICADOR", "MEIO_PAD"
  )
}

classificar_variavel_derivada <- function(nome, x = NULL) {
  nome_upper <- toupper(nome)

  if (grepl("^FLAG_", nome_upper)) return("flag")
  if (grepl("^GRUPO_", nome_upper)) return("grupo")
  if (grepl("_INDICADOR$", nome_upper)) return("indicador_padronizado")
  if (grepl("_DERIVADO$|_DERIVADA$", nome_upper)) return("derivada")
  if (grepl("_VALIDO$|_VALIDA$|_VÁLIDO$|_VÁLIDA$", nome_upper)) return("flag_validacao")
  if (grepl("_INFORMADO$|_INFORMADA$", nome_upper)) return("flag_informacao")
  if (grepl("^NUM_|^N_|^TOTAL_|^QTD_|^QTDE_", nome_upper) && !is.null(x) && is.numeric(x)) return("medida_numerica_derivada")
  if (grepl("TAXA|PROP|PERCENTUAL|RAZAO|RAZÃO|MEDIA|MÉDIA|MEDIANA|INDICE|ÍNDICE", nome_upper)) return("indicador_sintetico")
  if (variavel_geografica_derivada(nome)) return("geografica_derivada")

  if (incluir_variaveis_numericas_sinteticas && !is.null(x) && is.numeric(x)) return("numerica_sintetica")

  NA_character_
}

identificar_variaveis_derivadas_base <- function(df, nome_base) {
  vars <- names(df)
  classes <- vapply(vars, function(v) classificar_variavel_derivada(v, df[[v]]), character(1))
  out <- data.frame(
    nome_base = nome_base,
    variavel = vars,
    classe_derivada = classes,
    stringsAsFactors = FALSE
  ) |>
    dplyr::filter(!is.na(.data$classe_derivada))

  if (!incluir_variaveis_geograficas_derivadas) {
    out <- out |>
      dplyr::filter(!variavel_geografica_derivada(.data$variavel))
  }

  out
}

mapa_bases_variaveis_derivadas <- lapply(names(bases_derivadas), function(nome_base) {
  df <- bases_derivadas[[nome_base]]
  mapa <- identificar_variaveis_derivadas_base(df, nome_base)
  if (nrow(mapa) == 0) return(data.frame())
  mapa$linhas_base <- nrow(df)
  mapa$colunas_base <- ncol(df)
  partes <- strsplit(nome_base, "__", fixed = TRUE)[[1]]
  mapa$tema_origem <- partes[1]
  mapa$objeto_base_origem <- ifelse(length(partes) > 1, paste(partes[-1], collapse = "__"), nome_base)
  mapa
}) |>
  dplyr::bind_rows() |>
  dplyr::select(
    .data$tema_origem, .data$objeto_base_origem, .data$nome_base,
    .data$linhas_base, .data$colunas_base, .data$variavel, .data$classe_derivada
  ) |>
  dplyr::arrange(.data$tema_origem, .data$objeto_base_origem, .data$classe_derivada, .data$variavel)

if (nrow(mapa_bases_variaveis_derivadas) == 0) {
  stop(
    "Nenhuma variável derivada foi identificada nas bases extraídas. ",
    "Verifique se os scripts temáticos geraram colunas FLAG_*, GRUPO_* ou *_INDICADOR.",
    call. = FALSE
  )
}

# ============================================================
# 8. Gerar frequências e resumos por variável derivada
# ============================================================

inferir_tipo_coluna <- function(x) {
  if (is.logical(x)) return("logical")
  if (is.numeric(x)) return("numeric")
  if (inherits(x, "Date")) return("date")
  if (inherits(x, "POSIXct") || inherits(x, "POSIXlt")) return("datetime")
  "character"
}

resumir_numerico <- function(x) {
  xn <- como_numero_44(x)
  data.frame(
    minimo = suppressWarnings(min(xn, na.rm = TRUE)),
    p25 = suppressWarnings(as.numeric(stats::quantile(xn, 0.25, na.rm = TRUE, names = FALSE))),
    media = suppressWarnings(mean(xn, na.rm = TRUE)),
    mediana = suppressWarnings(stats::median(xn, na.rm = TRUE)),
    p75 = suppressWarnings(as.numeric(stats::quantile(xn, 0.75, na.rm = TRUE, names = FALSE))),
    maximo = suppressWarnings(max(xn, na.rm = TRUE)),
    stringsAsFactors = FALSE
  ) |>
    corrigir_inf_nan_44()
}

padronizar_valor_freq <- function(x) {
  if (is.logical(x)) {
    y <- ifelse(is.na(x), NA_character_, ifelse(x, "TRUE", "FALSE"))
    return(y)
  }
  y <- as.character(x)
  y <- trimws(y)
  y[y == "" | is.na(y)] <- NA_character_
  y
}

gerar_frequencia_variavel_derivada <- function(df, meta) {
  variavel <- meta$variavel[1]
  nome_base <- meta$nome_base[1]
  x <- df[[variavel]]

  n_total <- length(x)
  x_txt <- padronizar_valor_freq(x)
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
      tema_origem = meta$tema_origem[1],
      objeto_base_origem = meta$objeto_base_origem[1],
      nome_base = nome_base,
      variavel = variavel,
      classe_derivada = meta$classe_derivada[1],
      linhas_base = n_total,
      validos = n_valido,
      ausentes = n_ausente,
      distintos_validos = n_distintos_validos,
      alta_cardinalidade = alta_cardinalidade,
      status_frequencia = status_frequencia,
      percentual_total = safe_div(.data$frequencia, n_total, 100),
      percentual_validos = dplyr::if_else(.data$valor == "<VAZIO/NA>", NA_real_, safe_div(.data$frequencia, n_valido, 100)),
      valor_ausente = .data$valor == "<VAZIO/NA>",
      categoria = dplyr::case_when(
        .data$valor == "<VAZIO/NA>" ~ "Vazio/NA",
        .data$valor == "<DEMAIS_VALORES_AGRUPADOS>" ~ "Demais valores agrupados",
        TRUE ~ .data$valor
      ),
      tipo_resultado = "Frequência preliminar de variável derivada - não oficial"
    ) |>
    dplyr::select(
      .data$tema_origem, .data$objeto_base_origem, .data$nome_base,
      .data$variavel, .data$classe_derivada, .data$valor, .data$categoria,
      .data$frequencia, .data$percentual_total, .data$percentual_validos,
      .data$linhas_base, .data$validos, .data$ausentes, .data$distintos_validos,
      .data$alta_cardinalidade, .data$status_frequencia, .data$valor_ausente,
      .data$tipo_resultado
    ) |>
    corrigir_inf_nan_44()

  resumo_num <- resumir_numerico(x)
  tipo_inferido <- inferir_tipo_coluna(x)
  prop_ausentes <- safe_div(n_ausente, n_total, 100)
  prop_distintos_validos <- safe_div(n_distintos_validos, n_valido, 100)

  freq_sem_na <- freq |>
    dplyr::filter(!.data$valor_ausente, .data$valor != "<DEMAIS_VALORES_AGRUPADOS>")

  moda_valor <- if (nrow(freq_sem_na) == 0) NA_character_ else freq_sem_na$valor[1]
  moda_freq <- if (nrow(freq_sem_na) == 0) NA_real_ else freq_sem_na$frequencia[1]
  moda_percentual_validos <- if (nrow(freq_sem_na) == 0) NA_real_ else freq_sem_na$percentual_validos[1]

  valores_validos_upper <- toupper(unique(x_txt[!flag_ausente]))
  flag_logica_binaria <- all(valores_validos_upper %in% c("TRUE", "FALSE", "SIM", "NÃO", "NAO", "1", "0", "YES", "NO")) && n_distintos_validos <= 2

  freq_true <- sum(toupper(x_txt) %in% c("TRUE", "SIM", "1", "YES"), na.rm = TRUE)
  freq_false <- sum(toupper(x_txt) %in% c("FALSE", "NÃO", "NAO", "0", "NO"), na.rm = TRUE)

  resumo <- data.frame(
    tema_origem = meta$tema_origem[1],
    objeto_base_origem = meta$objeto_base_origem[1],
    nome_base = nome_base,
    variavel = variavel,
    classe_derivada = meta$classe_derivada[1],
    tipo_inferido = tipo_inferido,
    linhas_base = n_total,
    validos = n_valido,
    ausentes = n_ausente,
    percentual_ausentes = prop_ausentes,
    distintos_validos = n_distintos_validos,
    percentual_distintos_validos = prop_distintos_validos,
    alta_cardinalidade = alta_cardinalidade,
    status_frequencia = status_frequencia,
    variavel_constante = n_distintos_validos <= 1,
    variavel_totalmente_vazia = n_valido == 0,
    flag_logica_binaria = flag_logica_binaria,
    freq_true_sim_1 = freq_true,
    freq_false_nao_0 = freq_false,
    percentual_true_sim_1_validos = safe_div(freq_true, n_valido, 100),
    percentual_false_nao_0_validos = safe_div(freq_false, n_valido, 100),
    moda_valor = moda_valor,
    moda_freq = moda_freq,
    moda_percentual_validos = moda_percentual_validos,
    minimo = resumo_num$minimo[1],
    p25 = resumo_num$p25[1],
    media = resumo_num$media[1],
    mediana = resumo_num$mediana[1],
    p75 = resumo_num$p75[1],
    maximo = resumo_num$maximo[1],
    stringsAsFactors = FALSE
  ) |>
    corrigir_inf_nan_44()

  list(frequencia = freq, resumo = resumo)
}

frequencias_lista <- list()
resumos_lista <- list()

for (nome_base in unique(mapa_bases_variaveis_derivadas$nome_base)) {
  df <- as.data.frame(bases_derivadas[[nome_base]], stringsAsFactors = FALSE)
  mapa_base <- mapa_bases_variaveis_derivadas |>
    dplyr::filter(.data$nome_base == nome_base)

  cat("Gerando frequências para base derivada:", nome_base, "-", nrow(mapa_base), "variáveis\n")

  for (i in seq_len(nrow(mapa_base))) {
    meta <- mapa_base[i, ]
    resultado <- gerar_frequencia_variavel_derivada(df, meta)
    chave <- paste(nome_base, meta$variavel[1], sep = "__")
    frequencias_lista[[chave]] <- resultado$frequencia
    resumos_lista[[chave]] <- resultado$resumo
  }
}

frequencias_variaveis_derivadas_indicadores <- dplyr::bind_rows(frequencias_lista)
resumo_variaveis_derivadas_indicadores <- dplyr::bind_rows(resumos_lista)

# ============================================================
# 9. Diagnósticos consolidados
# ============================================================

resumo_bases_derivadas <- resumo_variaveis_derivadas_indicadores |>
  dplyr::group_by(.data$tema_origem, .data$objeto_base_origem, .data$nome_base) |>
  dplyr::summarise(
    variaveis_derivadas = dplyr::n(),
    variaveis_flag = sum(.data$classe_derivada == "flag", na.rm = TRUE),
    variaveis_grupo = sum(.data$classe_derivada == "grupo", na.rm = TRUE),
    variaveis_indicador_padronizado = sum(.data$classe_derivada == "indicador_padronizado", na.rm = TRUE),
    variaveis_validacao = sum(.data$classe_derivada %in% c("flag_validacao", "flag_informacao"), na.rm = TRUE),
    variaveis_constantes = sum(.data$variavel_constante, na.rm = TRUE),
    variaveis_totalmente_vazias = sum(.data$variavel_totalmente_vazia, na.rm = TRUE),
    variaveis_alta_cardinalidade = sum(.data$alta_cardinalidade, na.rm = TRUE),
    media_percentual_ausentes = mean(.data$percentual_ausentes, na.rm = TRUE),
    variaveis_com_mais_20pct_ausentes = sum(.data$percentual_ausentes >= 20, na.rm = TRUE),
    variaveis_com_mais_50pct_ausentes = sum(.data$percentual_ausentes >= 50, na.rm = TRUE),
    .groups = "drop"
  ) |>
  corrigir_inf_nan_44()

resumo_classes_derivadas <- resumo_variaveis_derivadas_indicadores |>
  dplyr::group_by(.data$classe_derivada) |>
  dplyr::summarise(
    variaveis = dplyr::n(),
    bases_distintas = dplyr::n_distinct(.data$nome_base),
    media_percentual_ausentes = mean(.data$percentual_ausentes, na.rm = TRUE),
    variaveis_constantes = sum(.data$variavel_constante, na.rm = TRUE),
    variaveis_totalmente_vazias = sum(.data$variavel_totalmente_vazia, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::arrange(dplyr::desc(.data$variaveis)) |>
  corrigir_inf_nan_44()

variaveis_derivadas_alta_ausencia <- resumo_variaveis_derivadas_indicadores |>
  dplyr::filter(.data$percentual_ausentes >= 20) |>
  dplyr::arrange(dplyr::desc(.data$percentual_ausentes), .data$tema_origem, .data$variavel)

variaveis_derivadas_alta_cardinalidade <- resumo_variaveis_derivadas_indicadores |>
  dplyr::filter(.data$alta_cardinalidade) |>
  dplyr::arrange(dplyr::desc(.data$distintos_validos), .data$tema_origem, .data$variavel)

variaveis_derivadas_constantes <- resumo_variaveis_derivadas_indicadores |>
  dplyr::filter(.data$variavel_constante) |>
  dplyr::arrange(.data$tema_origem, .data$objeto_base_origem, .data$variavel)

variaveis_derivadas_totalmente_vazias <- resumo_variaveis_derivadas_indicadores |>
  dplyr::filter(.data$variavel_totalmente_vazia) |>
  dplyr::arrange(.data$tema_origem, .data$objeto_base_origem, .data$variavel)

# Diagnóstico específico de flags: flags com valores diferentes de TRUE/FALSE ou 0/1/Sim/Não.
flags_com_valores_atipicos <- frequencias_variaveis_derivadas_indicadores |>
  dplyr::filter(.data$classe_derivada %in% c("flag", "flag_validacao", "flag_informacao")) |>
  dplyr::filter(!.data$valor_ausente, .data$valor != "<DEMAIS_VALORES_AGRUPADOS>") |>
  dplyr::mutate(valor_upper = toupper(.data$valor)) |>
  dplyr::filter(!.data$valor_upper %in% c("TRUE", "FALSE", "SIM", "NÃO", "NAO", "1", "0", "YES", "NO")) |>
  dplyr::select(-.data$valor_upper) |>
  dplyr::arrange(.data$tema_origem, .data$variavel, dplyr::desc(.data$frequencia))

resumo_completude_script_44 <- data.frame(
  indicador = c(
    "Produtos esperados",
    "Produtos carregados",
    "Produtos ausentes",
    "Produtos com erro",
    "Bases derivadas extraídas",
    "Variáveis derivadas analisadas",
    "Linhas na tabela longa de frequências",
    "Variáveis FLAG_*",
    "Variáveis GRUPO_*",
    "Variáveis *_INDICADOR",
    "Variáveis constantes",
    "Variáveis totalmente vazias",
    "Variáveis com alta cardinalidade",
    "Variáveis com 20% ou mais de ausência",
    "Variáveis com 50% ou mais de ausência",
    "Flags com valores atípicos"
  ),
  valor = c(
    nrow(catalogo_produtos_esperados),
    sum(diagnostico_produtos$status_produto == "carregado", na.rm = TRUE),
    sum(diagnostico_produtos$status_produto == "ausente", na.rm = TRUE),
    sum(diagnostico_produtos$status_produto == "erro", na.rm = TRUE),
    length(bases_derivadas),
    nrow(resumo_variaveis_derivadas_indicadores),
    nrow(frequencias_variaveis_derivadas_indicadores),
    sum(resumo_variaveis_derivadas_indicadores$classe_derivada == "flag", na.rm = TRUE),
    sum(resumo_variaveis_derivadas_indicadores$classe_derivada == "grupo", na.rm = TRUE),
    sum(resumo_variaveis_derivadas_indicadores$classe_derivada == "indicador_padronizado", na.rm = TRUE),
    nrow(variaveis_derivadas_constantes),
    nrow(variaveis_derivadas_totalmente_vazias),
    nrow(variaveis_derivadas_alta_cardinalidade),
    nrow(variaveis_derivadas_alta_ausencia),
    sum(resumo_variaveis_derivadas_indicadores$percentual_ausentes >= 50, na.rm = TRUE),
    nrow(flags_com_valores_atipicos)
  ),
  stringsAsFactors = FALSE
)

# ============================================================
# 10. Salvar produtos
# ============================================================

produtos_frequencias_variaveis_derivadas_indicadores <- list(
  catalogo_produtos_esperados = catalogo_produtos_esperados,
  diagnostico_produtos = diagnostico_produtos,
  mapa_bases_variaveis_derivadas = mapa_bases_variaveis_derivadas,
  frequencias_variaveis_derivadas_indicadores = frequencias_variaveis_derivadas_indicadores,
  resumo_variaveis_derivadas_indicadores = resumo_variaveis_derivadas_indicadores,
  resumo_bases_derivadas = resumo_bases_derivadas,
  resumo_classes_derivadas = resumo_classes_derivadas,
  variaveis_derivadas_alta_ausencia = variaveis_derivadas_alta_ausencia,
  variaveis_derivadas_alta_cardinalidade = variaveis_derivadas_alta_cardinalidade,
  variaveis_derivadas_constantes = variaveis_derivadas_constantes,
  variaveis_derivadas_totalmente_vazias = variaveis_derivadas_totalmente_vazias,
  flags_com_valores_atipicos = flags_com_valores_atipicos,
  resumo_completude_script_44 = resumo_completude_script_44,
  parametros = list(
    limite_categorias_completo = limite_categorias_completo,
    top_n_alta_cardinalidade = top_n_alta_cardinalidade,
    limite_linhas_csv_frequencias = limite_linhas_csv_frequencias,
    incluir_variaveis_geograficas_derivadas = incluir_variaveis_geograficas_derivadas,
    incluir_variaveis_numericas_sinteticas = incluir_variaveis_numericas_sinteticas
  )
)

arquivo_produtos_44_rds <- file.path(pasta_frequencias_44, paste0("produtos_frequencias_variaveis_derivadas_indicadores_", id_execucao_indicadores, ".rds"))
arquivo_produtos_44_atual_rds <- file.path(pasta_frequencias_44, "produtos_frequencias_variaveis_derivadas_indicadores_atual.rds")

salvar_rds_seguro(produtos_frequencias_variaveis_derivadas_indicadores, arquivo_produtos_44_rds)
salvar_rds_seguro(produtos_frequencias_variaveis_derivadas_indicadores, arquivo_produtos_44_atual_rds)

tabelas_csv <- list(
  resumo_completude_script_44 = resumo_completude_script_44,
  diagnostico_produtos = diagnostico_produtos,
  mapa_bases_variaveis_derivadas = mapa_bases_variaveis_derivadas,
  resumo_bases_derivadas = resumo_bases_derivadas,
  resumo_classes_derivadas = resumo_classes_derivadas,
  resumo_variaveis_derivadas_indicadores = resumo_variaveis_derivadas_indicadores,
  variaveis_derivadas_alta_ausencia = variaveis_derivadas_alta_ausencia,
  variaveis_derivadas_alta_cardinalidade = variaveis_derivadas_alta_cardinalidade,
  variaveis_derivadas_constantes = variaveis_derivadas_constantes,
  variaveis_derivadas_totalmente_vazias = variaveis_derivadas_totalmente_vazias,
  flags_com_valores_atipicos = flags_com_valores_atipicos
)

frequencias_csv <- if (nrow(frequencias_variaveis_derivadas_indicadores) > limite_linhas_csv_frequencias) {
  utils::head(frequencias_variaveis_derivadas_indicadores, limite_linhas_csv_frequencias)
} else {
  frequencias_variaveis_derivadas_indicadores
}

tabelas_csv$frequencias_variaveis_derivadas_indicadores <- frequencias_csv

arquivos_csv_gerados <- list()
for (nm in names(tabelas_csv)) {
  arq <- file.path(pasta_frequencias_44, paste0(nm, "_", id_execucao_indicadores, ".csv"))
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

# Salvar CSV separado por base derivada para facilitar consulta operacional.
arquivos_csv_bases <- list()
for (base_nm in unique(frequencias_variaveis_derivadas_indicadores$nome_base)) {
  df_base <- frequencias_variaveis_derivadas_indicadores |>
    dplyr::filter(.data$nome_base == base_nm)

  nome_limpo <- normalizar_nome_44(base_nm)
  arq_base <- file.path(pasta_frequencias_44, paste0("frequencias_derivadas_", nome_limpo, "_", id_execucao_indicadores, ".csv"))
  salvar_csv_seguro(df_base, arq_base)

  arquivos_csv_bases[[base_nm]] <- data.frame(
    produto = paste0("frequencias_derivadas_", base_nm),
    tipo = "csv",
    arquivo = arq_base,
    linhas = nrow(df_base),
    colunas = ncol(df_base),
    stringsAsFactors = FALSE
  )
}

arquivos_csv_gerados <- dplyr::bind_rows(arquivos_csv_gerados, dplyr::bind_rows(arquivos_csv_bases))

# ============================================================
# 11. Gráficos básicos
# ============================================================

arquivos_graficos <- data.frame(grafico = character(), arquivo = character(), status = character(), stringsAsFactors = FALSE)

registrar_grafico <- function(nome_grafico, arquivo, status) {
  data.frame(grafico = nome_grafico, arquivo = arquivo, status = status, stringsAsFactors = FALSE)
}

if (usar_ggplot2) {
  grafico_variaveis_base <- file.path(pasta_graficos_44, paste0("grafico_variaveis_derivadas_por_base_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- resumo_bases_derivadas |>
      dplyr::mutate(base_plot = stats::reorder(as.character(.data$nome_base), .data$variaveis_derivadas))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$base_plot, y = .data$variaveis_derivadas)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Variáveis derivadas analisadas por base", x = NULL, y = "Variáveis") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_variaveis_base, p, width = 11, height = 7, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Variáveis derivadas por base", grafico_variaveis_base, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Variáveis derivadas por base", grafico_variaveis_base, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Variáveis derivadas por base", grafico_variaveis_base, paste("erro:", conditionMessage(e))))
  })

  grafico_classes <- file.path(pasta_graficos_44, paste0("grafico_classes_variaveis_derivadas_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- resumo_classes_derivadas |>
      dplyr::mutate(classe_plot = stats::reorder(as.character(.data$classe_derivada), .data$variaveis))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$classe_plot, y = .data$variaveis)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Classes das variáveis derivadas", x = NULL, y = "Variáveis") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_classes, p, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Classes das variáveis derivadas", grafico_classes, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Classes das variáveis derivadas", grafico_classes, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Classes das variáveis derivadas", grafico_classes, paste("erro:", conditionMessage(e))))
  })

  grafico_ausencia <- file.path(pasta_graficos_44, paste0("grafico_top_variaveis_derivadas_ausentes_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- resumo_variaveis_derivadas_indicadores |>
      dplyr::arrange(dplyr::desc(.data$percentual_ausentes)) |>
      dplyr::slice_head(n = 30) |>
      dplyr::mutate(var_plot = stats::reorder(paste(.data$tema_origem, .data$variavel, sep = " - "), .data$percentual_ausentes))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$var_plot, y = .data$percentual_ausentes)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Top 30 variáveis derivadas por percentual de ausência", x = NULL, y = "Ausentes (%)") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_ausencia, p, width = 11, height = 8, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Top variáveis derivadas ausentes", grafico_ausencia, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Top variáveis derivadas ausentes", grafico_ausencia, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Top variáveis derivadas ausentes", grafico_ausencia, paste("erro:", conditionMessage(e))))
  })
} else {
  arquivos_graficos <- data.frame(
    grafico = c("Variáveis derivadas por base", "Classes das variáveis derivadas", "Top variáveis derivadas ausentes"),
    arquivo = NA_character_,
    status = "não gerado: pacote ggplot2 ausente",
    stringsAsFactors = FALSE
  )
}

salvar_csv_seguro(
  arquivos_graficos,
  file.path(pasta_frequencias_44, paste0("graficos_frequencias_variaveis_derivadas_indicadores_", id_execucao_indicadores, ".csv"))
)

# ============================================================
# 12. Relatório HTML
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

frequencias_amostra_html <- frequencias_variaveis_derivadas_indicadores |>
  dplyr::group_by(.data$nome_base, .data$variavel) |>
  dplyr::slice_head(n = 10) |>
  dplyr::ungroup() |>
  dplyr::select(
    .data$tema_origem, .data$nome_base, .data$variavel, .data$classe_derivada,
    .data$categoria, .data$frequencia, .data$percentual_total,
    .data$percentual_validos, .data$status_frequencia
  )

arquivos_gerados_html <- dplyr::bind_rows(
  data.frame(produto = "produtos_frequencias_variaveis_derivadas_indicadores_rds", tipo = "rds", arquivo = arquivo_produtos_44_rds, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE),
  arquivos_csv_gerados,
  data.frame(produto = arquivos_graficos$grafico, tipo = "png", arquivo = arquivos_graficos$arquivo, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE)
)

corpo_relatorio_44 <- paste0(
  "<h1>RGPH4 - Frequências das variáveis derivadas dos indicadores</h1>",
  "<p><strong>ID da execução:</strong> <span class='mono'>", esc_html(id_execucao_indicadores), "</span></p>",
  "<p><strong>Data/hora:</strong> ", esc_html(format(Sys.time(), "%Y-%m-%d %H:%M:%S")), "</p>",
  "<p><strong>Pasta analisada:</strong> <span class='mono'>", esc_html(pasta_saida_indicadores_44), "</span></p>",
  "<div class='nota'><strong>Aviso metodológico:</strong> Frequências preliminares e internas. Este relatório analisa variáveis derivadas criadas pelos scripts temáticos de indicadores, especialmente flags, grupos, variáveis padronizadas *_INDICADOR e medidas derivadas. Variáveis de alta cardinalidade são truncadas para as principais categorias e o restante é agrupado.</div>",
  "<h2>1. Resumo de completude do script 44</h2>", criar_tabela_html(resumo_completude_script_44),
  "<h2>2. Diagnóstico dos produtos temáticos carregados</h2>", criar_tabela_html(diagnostico_produtos),
  "<h2>3. Resumo por base derivada</h2>", criar_tabela_html(resumo_bases_derivadas),
  "<h2>4. Resumo por classe de variável derivada</h2>", criar_tabela_html(resumo_classes_derivadas),
  "<h2>5. Resumo das variáveis derivadas</h2>", criar_tabela_html(resumo_variaveis_derivadas_indicadores, max_linhas = 300),
  "<h2>6. Amostra das frequências geradas</h2>", criar_tabela_html(frequencias_amostra_html, max_linhas = 500),
  "<h2>7. Variáveis derivadas com alta ausência</h2>", criar_tabela_html(variaveis_derivadas_alta_ausencia, max_linhas = 300),
  "<h2>8. Variáveis derivadas com alta cardinalidade</h2>", criar_tabela_html(variaveis_derivadas_alta_cardinalidade, max_linhas = 300),
  "<h2>9. Variáveis derivadas constantes</h2>", criar_tabela_html(variaveis_derivadas_constantes, max_linhas = 300),
  "<h2>10. Variáveis derivadas totalmente vazias</h2>", criar_tabela_html(variaveis_derivadas_totalmente_vazias, max_linhas = 300),
  "<h2>11. Flags com valores atípicos</h2>", criar_tabela_html(flags_com_valores_atipicos, max_linhas = 300),
  "<h2>12. Gráficos exploratórios</h2>", html_graficos,
  "<h2>13. Arquivos gerados</h2>", criar_tabela_html(arquivos_gerados_html, max_linhas = 500),
  "<div class='rodape'>Relatório gerado automaticamente pelo script 44_gerar_frequencias_variaveis_derivadas_indicadores.R.</div>"
)

arquivo_relatorio_44 <- file.path(pasta_frequencias_44, paste0("relatorio_frequencias_variaveis_derivadas_indicadores_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Frequências das variáveis derivadas dos indicadores", corpo_relatorio_44, arquivo_relatorio_44)

arquivo_relatorio_44_relatorios <- file.path(pasta_relatorios_44, paste0("relatorio_frequencias_variaveis_derivadas_indicadores_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Frequências das variáveis derivadas dos indicadores", corpo_relatorio_44, arquivo_relatorio_44_relatorios)

# ============================================================
# 13. Resumo final
# ============================================================

fim_script_44 <- Sys.time()
duracao_script_44 <- difftime(fim_script_44, inicio_script_44, units = "secs")

resumo_execucao_script_44 <- data.frame(
  id_execucao_indicadores = id_execucao_indicadores,
  script = "44_gerar_frequencias_variaveis_derivadas_indicadores.R",
  inicio = format(inicio_script_44, "%Y-%m-%d %H:%M:%S"),
  fim = format(fim_script_44, "%Y-%m-%d %H:%M:%S"),
  duracao_segundos = as.numeric(duracao_script_44),
  produtos_esperados = nrow(catalogo_produtos_esperados),
  produtos_carregados = sum(diagnostico_produtos$status_produto == "carregado", na.rm = TRUE),
  produtos_ausentes = sum(diagnostico_produtos$status_produto == "ausente", na.rm = TRUE),
  bases_derivadas_extraidas = length(bases_derivadas),
  variaveis_derivadas_analisadas = nrow(resumo_variaveis_derivadas_indicadores),
  linhas_frequencias = nrow(frequencias_variaveis_derivadas_indicadores),
  variaveis_constantes = nrow(variaveis_derivadas_constantes),
  variaveis_totalmente_vazias = nrow(variaveis_derivadas_totalmente_vazias),
  variaveis_alta_cardinalidade = nrow(variaveis_derivadas_alta_cardinalidade),
  variaveis_alta_ausencia = nrow(variaveis_derivadas_alta_ausencia),
  flags_com_valores_atipicos = nrow(flags_com_valores_atipicos),
  arquivo_produtos_rds = arquivo_produtos_44_rds,
  relatorio_html = arquivo_relatorio_44,
  stringsAsFactors = FALSE
)

salvar_csv_seguro(resumo_execucao_script_44, file.path(pasta_frequencias_44, paste0("resumo_execucao_script_44_", id_execucao_indicadores, ".csv")))
salvar_rds_seguro(resumo_execucao_script_44, file.path(pasta_frequencias_44, paste0("resumo_execucao_script_44_", id_execucao_indicadores, ".rds")))

cat("\nFrequências das variáveis derivadas dos indicadores geradas.\n")
cat("Produtos esperados:", nrow(catalogo_produtos_esperados), "\n")
cat("Produtos carregados:", sum(diagnostico_produtos$status_produto == "carregado", na.rm = TRUE), "\n")
cat("Produtos ausentes:", sum(diagnostico_produtos$status_produto == "ausente", na.rm = TRUE), "\n")
cat("Bases derivadas extraídas:", length(bases_derivadas), "\n")
cat("Variáveis derivadas analisadas:", nrow(resumo_variaveis_derivadas_indicadores), "\n")
cat("Linhas na tabela de frequências:", nrow(frequencias_variaveis_derivadas_indicadores), "\n")
cat("Variáveis constantes:", nrow(variaveis_derivadas_constantes), "\n")
cat("Variáveis totalmente vazias:", nrow(variaveis_derivadas_totalmente_vazias), "\n")
cat("Flags com valores atípicos:", nrow(flags_com_valores_atipicos), "\n")
cat("Produtos RDS:", arquivo_produtos_44_rds, "\n")
cat("Relatório HTML:", arquivo_relatorio_44, "\n")
cat("Duração:", round(as.numeric(duracao_script_44), 2), "segundos\n")
cat("============================================================\n")
