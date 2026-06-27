# ============================================================
# 100_executar_validacao_regras_consolidada.R
# RGPH4 - Executor e consolidador de regras de validacao
# ============================================================
# Objetivo:
# - Executar, em sequencia local, a validacao formal e/ou plausibilidade;
# - Consolidar falhas formais, incoerencias e alertas de valores improvaveis;
# - Atribuir identificadores de regra quando a saida original nao tiver ID;
# - Gerar frequencias por regra, modulo, gravidade e recortes territoriais;
# - Gerar relatorio HTML sintese para a primeira etapa de diagnostico.
#
# Uso recomendado:
#   source("100_executar_validacao_regras_consolidada.R")
#
# Opcoes que podem ser definidas antes do source:
#   executar_validacao_formal_100 <- TRUE
#   executar_plausibilidade_100 <- TRUE
#   consolidar_saidas_existentes_100 <- TRUE
#   parar_em_erro_100 <- TRUE
#
# Para apenas consolidar resultados ja gerados:
#   executar_validacao_formal_100 <- FALSE
#   executar_plausibilidade_100 <- FALSE
#   consolidar_saidas_existentes_100 <- TRUE
#   source("100_executar_validacao_regras_consolidada.R")
# ============================================================

options(stringsAsFactors = FALSE)
options(scipen = 999)

inicio_100 <- Sys.time()

if (!exists("executar_validacao_formal_100")) executar_validacao_formal_100 <- TRUE
if (!exists("executar_plausibilidade_100")) executar_plausibilidade_100 <- TRUE
if (!exists("consolidar_saidas_existentes_100")) consolidar_saidas_existentes_100 <- TRUE
if (!exists("parar_em_erro_100")) parar_em_erro_100 <- TRUE
if (!exists("limite_linhas_html_100")) limite_linhas_html_100 <- 200L
if (!exists("usar_pasta_raiz_local_100")) usar_pasta_raiz_local_100 <- TRUE

obter_diretorio_script_100 <- function() {
  ofile <- tryCatch(sys.frame(1)$ofile, error = function(e) NA_character_)
  if (length(ofile) == 1 && !is.na(ofile) && nzchar(ofile)) {
    return(dirname(normalizePath(ofile, winslash = "/", mustWork = FALSE)))
  }
  normalizePath(getwd(), winslash = "/", mustWork = TRUE)
}

diretorio_scripts_100 <- obter_diretorio_script_100()

if (!exists("pasta_raiz_100")) {
  pasta_raiz_100 <- normalizePath(file.path(diretorio_scripts_100, "..", ".."), winslash = "/", mustWork = FALSE)
}

if (!exists("id_execucao")) id_execucao <- format(inicio_100, "%Y%m%d_%H%M%S")
if (!exists("data_hora_execucao")) data_hora_execucao <- inicio_100
if (!exists("id_execucao_plausibilidade")) id_execucao_plausibilidade <- id_execucao
if (!exists("data_hora_execucao_plausibilidade")) data_hora_execucao_plausibilidade <- data_hora_execucao

mensagem_100 <- function(...) {
  cat(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), ..., "\n")
}

campo_vazio_100 <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

escapar_html_100 <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x
}

normalizar_chave_100 <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT")
  x <- toupper(x)
  x <- gsub("[^A-Z0-9]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  x
}

carregar_pacote_100 <- function(pacote) {
  if (!requireNamespace(pacote, quietly = TRUE)) {
    stop(paste0("Pacote necessario ausente: ", pacote))
  }
  suppressPackageStartupMessages(
    library(pacote, character.only = TRUE)
  )
}

carregar_pacote_100("dplyr")
carregar_pacote_100("readr")

source_script_100 <- function(script_nome) {
  caminho <- file.path(diretorio_scripts_100, script_nome)
  inicio <- Sys.time()
  resultado <- data.frame(
    script = script_nome,
    inicio = as.character(inicio),
    fim = NA_character_,
    duracao_segundos = NA_real_,
    status = "Nao executado",
    mensagem = "",
    stringsAsFactors = FALSE
  )

  if (!file.exists(caminho)) {
    resultado$fim <- as.character(Sys.time())
    resultado$status <- "Ausente"
    resultado$mensagem <- paste0("Arquivo nao encontrado: ", caminho)
    if (isTRUE(parar_em_erro_100)) stop(resultado$mensagem)
    return(resultado)
  }

  mensagem_100("Executando", script_nome)

  execucao <- tryCatch(
    {
      source(caminho, local = .GlobalEnv, echo = FALSE, encoding = "UTF-8")
      NULL
    },
    error = function(e) e
  )

  fim <- Sys.time()
  resultado$fim <- as.character(fim)
  resultado$duracao_segundos <- as.numeric(difftime(fim, inicio, units = "secs"))

  if (inherits(execucao, "error")) {
    resultado$status <- "Erro"
    resultado$mensagem <- conditionMessage(execucao)
    if (isTRUE(parar_em_erro_100)) stop(resultado$mensagem)
  } else {
    resultado$status <- "OK"
  }

  resultado
}

aplicar_caminhos_locais_100 <- function() {
  if (!isTRUE(usar_pasta_raiz_local_100)) return(invisible(NULL))

  pasta_raiz <<- normalizePath(pasta_raiz_100, winslash = "/", mustWork = FALSE)
  pasta_bases <<- file.path(pasta_raiz, "Bases", "Bases RGPH4")
  pasta_scripts <<- diretorio_scripts_100
  pasta_dicionarios <<- file.path(pasta_raiz, "Dicionarios")

  if (!dir.exists(pasta_dicionarios)) {
    pasta_dicionarios <<- file.path(pasta_raiz, paste0("Dicion", intToUtf8(225), "rios"))
  }

  pasta_output <<- file.path(pasta_raiz, "output_validacao_rgph4")
  pasta_logs <<- file.path(pasta_output, "logs")
  pasta_falhas <<- file.path(pasta_output, "falhas")
  pasta_resumos <<- file.path(pasta_output, "resumos")
  pasta_relatorios <<- file.path(pasta_output, "relatorios")
  pasta_bases_validacao <<- file.path(pasta_output, "bases_validacao")
  pasta_dicionarios_validacao <<- file.path(pasta_output, "dicionarios_validacao")

  arquivos_csv <<- list(
    edificio = file.path(pasta_bases, "edificio.csv"),
    alojamento = file.path(pasta_bases, "alojamento.csv"),
    agregado = file.path(pasta_bases, "agregado.csv"),
    individuo = file.path(pasta_bases, "individuo.csv"),
    agregado_emigracao = file.path(pasta_bases, "agregado_emigracao.csv"),
    agregado_mortalidade = file.path(pasta_bases, "agregado_mortalidade.csv")
  )

  arquivo_dicionario <<- file.path(pasta_dicionarios, "SAR RGPH.xlsx")

  for (p in c(pasta_logs, pasta_falhas, pasta_resumos, pasta_relatorios, pasta_bases_validacao, pasta_dicionarios_validacao)) {
    if (!dir.exists(p)) dir.create(p, recursive = TRUE, showWarnings = FALSE)
  }

  invisible(NULL)
}

scripts_validacao_formal_100 <- c(
  "01_configuracao.R",
  "02_ler_dicionario.R",
  "03_ler_dados_brutos.R",
  "04_auditar_estrutura_tabelas.R",
  "05_preparar_bases_derivadas.R",
  "10_validar_edificio.R",
  "11_validar_alojamento.R",
  "12_validar_agregado.R",
  "13_validar_listagem_no_individuo.R",
  "14_validar_questionario_individuo.R",
  "15_validar_agregado_emigracao.R",
  "16_validar_agregado_mortalidade.R",
  "17_consolidar_relatorio_operacional.R"
)

scripts_plausibilidade_100 <- c(
  "20_configuracao_plausibilidade.R",
  "21_preparar_base_validos_plausibilidade.R",
  "22_criar_variaveis_derivadas_plausibilidade.R",
  "22b_criar_indicador_idade_presumida.R",
  "23_analisar_nao_declarados_elegiveis.R",
  "24_detectar_atipicos_univariados.R",
  "24b_regras_univariadas_documento.R",
  "25_detectar_combinacoes_estranhas.R",
  "25b_detectar_combinacoes_estranhas_parte2.R",
  "26_analisar_concentracao_alertas_plausibilidade.R",
  "27_gerar_relatorio_diario_plausibilidade.R",
  "28_preparar_insumos_dashboard_plausibilidade.R"
)

log_execucao_100 <- data.frame(
  script = character(),
  inicio = character(),
  fim = character(),
  duracao_segundos = numeric(),
  status = character(),
  mensagem = character(),
  stringsAsFactors = FALSE
)

if (isTRUE(executar_validacao_formal_100)) {
  for (script in scripts_validacao_formal_100) {
    resultado_script_100 <- source_script_100(script)
    log_execucao_100 <- dplyr::bind_rows(log_execucao_100, resultado_script_100)
    if (isTRUE(usar_pasta_raiz_local_100)) {
      aplicar_caminhos_locais_100()
      if (identical(script, "01_configuracao.R")) {
        mensagem_100("Caminhos ativos ajustados para:", pasta_raiz)
      }
    }
  }
}

if (isTRUE(executar_plausibilidade_100)) {
  aplicar_caminhos_locais_100()
  for (script in scripts_plausibilidade_100) {
    log_execucao_100 <- dplyr::bind_rows(log_execucao_100, source_script_100(script))
  }
}

if (!exists("pasta_resumos")) {
  pasta_resumos <- file.path(diretorio_scripts_100, "output_validacao_rgph4", "resumos")
}
if (!exists("pasta_falhas")) {
  pasta_falhas <- file.path(diretorio_scripts_100, "output_validacao_rgph4", "falhas")
}
if (!exists("pasta_relatorios")) {
  pasta_relatorios <- file.path(diretorio_scripts_100, "output_validacao_rgph4", "relatorios")
}
if (!exists("pasta_output_plausibilidade")) {
  pasta_output_plausibilidade <- file.path(diretorio_scripts_100, "output_plausibilidade_rgph4")
}

pasta_consolidado_100 <- file.path(dirname(pasta_resumos), "consolidado_regras")
if (!dir.exists(pasta_consolidado_100)) dir.create(pasta_consolidado_100, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(pasta_relatorios)) dir.create(pasta_relatorios, recursive = TRUE, showWarnings = FALSE)

ler_csv2_100 <- function(arquivo) {
  if (is.na(arquivo) || !file.exists(arquivo)) return(data.frame())
  readr::read_csv2(arquivo, show_col_types = FALSE, col_types = readr::cols(.default = readr::col_character()))
}

primeiro_existente_100 <- function(arquivos) {
  arquivos <- arquivos[file.exists(arquivos)]
  if (length(arquivos) == 0) return(NA_character_)
  arquivos[which.max(file.info(arquivos)$mtime)]
}

padronizar_frequencia_formal_100 <- function(df) {
  colunas <- c("tipo_regra", "id_regra", "modulo", "variavel", "descricao_regra", "detalhe",
               "gravidade", "ocorrencias", "fonte", "grupo")
  if (is.null(df) || nrow(df) == 0) {
    return(as.data.frame(setNames(replicate(length(colunas), character(0), simplify = FALSE), colunas)))
  }

  df <- as.data.frame(df, stringsAsFactors = FALSE)
  for (nm in c("modulo", "variavel", "regra", "detalhe", "gravidade", "ocorrencias", "id_regra", "regra_descricao")) {
    if (!(nm %in% names(df))) df[[nm]] <- ""
  }

  regra_txt <- as.character(df$regra)
  id_extraido <- sub("^([A-Z0-9_\\.-]+)\\s+-\\s+.*$", "\\1", regra_txt)
  id_extraido[!grepl("^([A-Z0-9_\\.-]+)\\s+-\\s+.*$", regra_txt)] <- ""

  id <- as.character(df$id_regra)
  id[campo_vazio_100(id)] <- id_extraido[campo_vazio_100(id)]

  desc <- as.character(df$regra_descricao)
  desc[campo_vazio_100(desc)] <- sub("^[A-Z0-9_\\.-]+\\s+-\\s+", "", regra_txt[campo_vazio_100(desc)])
  desc[campo_vazio_100(desc)] <- regra_txt[campo_vazio_100(desc)]

  chave <- paste("VALIDACAO_FORMAL", df$modulo, df$variavel, desc, df$detalhe, df$gravidade, sep = "|")
  id[campo_vazio_100(id)] <- paste0("VF-", sprintf("%04d", match(chave[campo_vazio_100(id)], unique(chave))))

  out <- data.frame(
    tipo_regra = "validacao_formal",
    id_regra = id,
    modulo = as.character(df$modulo),
    variavel = as.character(df$variavel),
    descricao_regra = desc,
    detalhe = as.character(df$detalhe),
    gravidade = as.character(df$gravidade),
    ocorrencias = suppressWarnings(as.integer(df$ocorrencias)),
    fonte = "resumo_falhas_consolidadas.csv",
    grupo = "Falha formal XML/CAPI",
    stringsAsFactors = FALSE
  )
  out$ocorrencias[is.na(out$ocorrencias)] <- 0L
  out
}

padronizar_resumo_plausibilidade_100 <- function(df, fonte, grupo) {
  colunas <- c("tipo_regra", "id_regra", "modulo", "variavel", "descricao_regra", "detalhe",
               "gravidade", "ocorrencias", "fonte", "grupo")
  if (is.null(df) || nrow(df) == 0) {
    return(as.data.frame(setNames(replicate(length(colunas), character(0), simplify = FALSE), colunas)))
  }

  df <- as.data.frame(df, stringsAsFactors = FALSE)
  for (nm in c("modulo", "nome_controle", "variavel_concernida", "gravidade_plausibilidade", "alertas", "prioridade")) {
    if (!(nm %in% names(df))) df[[nm]] <- ""
  }

  chave <- paste(grupo, df$modulo, df$nome_controle, df$variavel_concernida, df$gravidade_plausibilidade, sep = "|")
  ids <- paste0("PL-", sprintf("%04d", match(chave, unique(chave))))

  out <- data.frame(
    tipo_regra = "plausibilidade",
    id_regra = ids,
    modulo = as.character(df$modulo),
    variavel = as.character(df$variavel_concernida),
    descricao_regra = as.character(df$nome_controle),
    detalhe = paste0("prioridade=", as.character(df$prioridade)),
    gravidade = as.character(df$gravidade_plausibilidade),
    ocorrencias = suppressWarnings(as.integer(df$alertas)),
    fonte = fonte,
    grupo = grupo,
    stringsAsFactors = FALSE
  )
  out$ocorrencias[is.na(out$ocorrencias)] <- 0L
  out
}

resumos_formais_100 <- data.frame()
if (isTRUE(consolidar_saidas_existentes_100)) {
  arquivo_resumo_formal_100 <- primeiro_existente_100(file.path(pasta_resumos, "resumo_falhas_consolidadas.csv"))
  resumos_formais_100 <- padronizar_frequencia_formal_100(ler_csv2_100(arquivo_resumo_formal_100))
} else if (exists("resumo_falhas_consolidadas")) {
  resumos_formais_100 <- padronizar_frequencia_formal_100(resumo_falhas_consolidadas)
}

arquivos_resumos_plaus_100 <- list(
  "Nao declarados elegiveis" = file.path(pasta_output_plausibilidade, "04_alertas_plausibilidade", "nao_declarados", "resumo_nao_declarados.csv"),
  "Atipicos univariados" = file.path(pasta_output_plausibilidade, "04_alertas_plausibilidade", "atipicos_univariados", "resumo_atipicos_univariados.csv"),
  "Regras univariadas documento" = file.path(pasta_output_plausibilidade, "04_alertas_plausibilidade", "atipicos_univariados", "resumo_univariadas_documento.csv"),
  "Combinacoes estranhas parte 1" = file.path(pasta_output_plausibilidade, "04_alertas_plausibilidade", "combinacoes_estranhas", "resumo_combinacoes_estranhas.csv"),
  "Combinacoes estranhas parte 2" = file.path(pasta_output_plausibilidade, "04_alertas_plausibilidade", "combinacoes_estranhas", "resumo_combinacoes_estranhas_25b.csv")
)

resumos_plaus_100 <- data.frame()
for (grupo in names(arquivos_resumos_plaus_100)) {
  arquivo <- arquivos_resumos_plaus_100[[grupo]]
  obj <- switch(
    grupo,
    "Nao declarados elegiveis" = if (exists("resumo_nao_declarados")) resumo_nao_declarados else NULL,
    "Atipicos univariados" = if (exists("resumo_atipicos_univariados")) resumo_atipicos_univariados else NULL,
    "Regras univariadas documento" = if (exists("resumo_univariadas_documento")) resumo_univariadas_documento else NULL,
    "Combinacoes estranhas parte 1" = if (exists("resumo_combinacoes_estranhas")) resumo_combinacoes_estranhas else NULL,
    "Combinacoes estranhas parte 2" = if (exists("resumo_combinacoes_25b")) resumo_combinacoes_25b else NULL,
    NULL
  )

  df_grupo <- if (!is.null(obj)) obj else ler_csv2_100(arquivo)
  resumos_plaus_100 <- dplyr::bind_rows(
    resumos_plaus_100,
    padronizar_resumo_plausibilidade_100(df_grupo, basename(arquivo), grupo)
  )
}

frequencia_regras_100 <- dplyr::bind_rows(resumos_formais_100, resumos_plaus_100) %>%
  dplyr::mutate(
    id_regra = ifelse(campo_vazio_100(id_regra), paste0("REG-", sprintf("%04d", dplyr::row_number())), id_regra),
    gravidade = ifelse(campo_vazio_100(gravidade), "Sem classificacao", gravidade),
    descricao_regra = ifelse(campo_vazio_100(descricao_regra), detalhe, descricao_regra)
  )

if (nrow(frequencia_regras_100) > 0 && any(frequencia_regras_100$tipo_regra == "plausibilidade", na.rm = TRUE)) {
  chave_plaus_100 <- paste(
    frequencia_regras_100$grupo,
    frequencia_regras_100$modulo,
    frequencia_regras_100$variavel,
    frequencia_regras_100$descricao_regra,
    frequencia_regras_100$gravidade,
    sep = "|"
  )
  idx_plaus_100 <- frequencia_regras_100$tipo_regra == "plausibilidade"
  frequencia_regras_100$id_regra[idx_plaus_100] <- paste0(
    "PL-",
    sprintf("%04d", match(chave_plaus_100[idx_plaus_100], unique(chave_plaus_100[idx_plaus_100])))
  )
}

frequencia_regras_100 <- frequencia_regras_100 %>%
  dplyr::group_by(tipo_regra, id_regra, grupo, modulo, variavel, descricao_regra, detalhe, gravidade, fonte) %>%
  dplyr::summarise(ocorrencias = sum(ocorrencias, na.rm = TRUE), .groups = "drop") %>%
  dplyr::arrange(dplyr::desc(ocorrencias), tipo_regra, id_regra)

catalogo_regras_100 <- frequencia_regras_100 %>%
  dplyr::group_by(tipo_regra, id_regra, grupo, modulo, variavel, descricao_regra, detalhe, gravidade, fonte) %>%
  dplyr::summarise(ocorrencias_total = sum(ocorrencias, na.rm = TRUE), .groups = "drop") %>%
  dplyr::arrange(tipo_regra, id_regra)

resumo_por_modulo_100 <- frequencia_regras_100 %>%
  dplyr::group_by(tipo_regra, grupo, modulo, gravidade) %>%
  dplyr::summarise(regras_com_ocorrencia = dplyr::n_distinct(id_regra), ocorrencias = sum(ocorrencias, na.rm = TRUE), .groups = "drop") %>%
  dplyr::arrange(dplyr::desc(ocorrencias), tipo_regra, modulo)

resumo_por_gravidade_100 <- frequencia_regras_100 %>%
  dplyr::group_by(tipo_regra, gravidade) %>%
  dplyr::summarise(regras_com_ocorrencia = dplyr::n_distinct(id_regra), ocorrencias = sum(ocorrencias, na.rm = TRUE), .groups = "drop") %>%
  dplyr::arrange(dplyr::desc(ocorrencias), tipo_regra)

arquivo_frequencia_100 <- file.path(pasta_consolidado_100, "frequencia_violacoes_regras.csv")
arquivo_catalogo_100 <- file.path(pasta_consolidado_100, "catalogo_regras_consolidado.csv")
arquivo_modulo_100 <- file.path(pasta_consolidado_100, "frequencia_violacoes_por_modulo.csv")
arquivo_gravidade_100 <- file.path(pasta_consolidado_100, "frequencia_violacoes_por_gravidade.csv")
arquivo_log_100 <- file.path(pasta_consolidado_100, "log_execucao_validacao_regras_consolidada.csv")
arquivo_html_100 <- file.path(pasta_consolidado_100, "relatorio_frequencia_violacoes_regras.html")

readr::write_csv2(frequencia_regras_100, arquivo_frequencia_100)
readr::write_csv2(catalogo_regras_100, arquivo_catalogo_100)
readr::write_csv2(resumo_por_modulo_100, arquivo_modulo_100)
readr::write_csv2(resumo_por_gravidade_100, arquivo_gravidade_100)
readr::write_csv2(log_execucao_100, arquivo_log_100)

gerar_linhas_tabela_html_100 <- function(df, colunas, mensagem_vazia = "Nenhum registro encontrado.") {
  if (is.null(df) || nrow(df) == 0) {
    return(paste0("<tr><td colspan='", length(colunas), "' class='vazio'>", mensagem_vazia, "</td></tr>"))
  }
  colunas <- colunas[colunas %in% names(df)]
  linhas <- apply(df[, colunas, drop = FALSE], 1, function(linha) {
    paste0("<tr>", paste0("<td>", escapar_html_100(linha), "</td>", collapse = ""), "</tr>")
  })
  paste(linhas, collapse = "\n")
}

total_ocorrencias_100 <- sum(frequencia_regras_100$ocorrencias, na.rm = TRUE)
total_regras_100 <- dplyr::n_distinct(frequencia_regras_100$id_regra)
total_formais_100 <- sum(frequencia_regras_100$ocorrencias[frequencia_regras_100$tipo_regra == "validacao_formal"], na.rm = TRUE)
total_plaus_100 <- sum(frequencia_regras_100$ocorrencias[frequencia_regras_100$tipo_regra == "plausibilidade"], na.rm = TRUE)
duracao_total_100 <- as.numeric(difftime(Sys.time(), inicio_100, units = "secs"))

top_regras_100 <- head(frequencia_regras_100, limite_linhas_html_100)
top_modulos_100 <- head(resumo_por_modulo_100, 50)

html_100 <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Frequencia de violacoes de regras - RGPH4</title>
<style>
body{font-family:Arial,Helvetica,sans-serif;margin:28px;background:#f5f7fb;color:#222;}
h1{color:#12355b;margin-bottom:4px;} h2{color:#12355b;margin-top:28px;border-bottom:2px solid #d8e2ef;padding-bottom:6px;}
.subtitulo{color:#555;margin-top:0;margin-bottom:20px;}.cards{display:flex;gap:14px;flex-wrap:wrap;margin-bottom:20px;}
.card{background:white;border-radius:8px;padding:15px 18px;box-shadow:0 2px 8px rgba(0,0,0,.08);min-width:190px;border-left:6px solid #2f5f98;}
.card.alerta{border-left-color:#b8860b;}.card.problema{border-left-color:#b00020;}.numero{font-size:28px;font-weight:bold;color:#12355b;}.rotulo{font-size:13px;color:#666;margin-top:4px;}
table{border-collapse:collapse;width:100%;background:white;box-shadow:0 2px 8px rgba(0,0,0,.06);border-radius:8px;overflow:hidden;margin-bottom:24px;}
th{background:#12355b;color:white;text-align:left;padding:8px;font-size:12px;}td{border-bottom:1px solid #e6e9ef;padding:7px;font-size:12px;vertical-align:top;}
tr:nth-child(even) td{background:#f9fbfe;}.vazio{text-align:center;padding:18px;color:#237a35;font-weight:bold;}
.nota{background:#fff8e5;border-left:6px solid #d49b00;padding:12px 14px;border-radius:8px;margin-bottom:20px;font-size:13px;}
.rodape{color:#666;font-size:12px;margin-top:30px;}
</style>
</head>
<body>
<h1>Frequencia de violacoes de regras - RGPH4</h1>
<p class='subtitulo'>ID da execucao: ", escapar_html_100(id_execucao), " | Gerado em: ", escapar_html_100(as.character(Sys.time())), "</p>
<div class='cards'>
  <div class='card problema'><div class='numero'>", total_ocorrencias_100, "</div><div class='rotulo'>Violacoes/alertas encontrados</div></div>
  <div class='card'><div class='numero'>", total_regras_100, "</div><div class='rotulo'>Regras com ocorrencia</div></div>
  <div class='card alerta'><div class='numero'>", total_formais_100, "</div><div class='rotulo'>Falhas formais</div></div>
  <div class='card alerta'><div class='numero'>", total_plaus_100, "</div><div class='rotulo'>Alertas de plausibilidade</div></div>
  <div class='card'><div class='numero'>", round(duracao_total_100, 1), "s</div><div class='rotulo'>Tempo total do script 100</div></div>
</div>
<div class='nota'>
Este relatorio consolida as saidas existentes ou geradas pelos scripts 10-17 e 23-25b. Para a primeira etapa, o foco e contar quantas violacoes ocorreram por ID e descricao de regra, sem listar todos os registros violados no HTML.
</div>
<h2>Ranking de regras violadas</h2>
<table>
<tr><th>Tipo</th><th>ID</th><th>Grupo</th><th>Modulo</th><th>Variavel</th><th>Descricao</th><th>Gravidade</th><th>Ocorrencias</th></tr>",
  gerar_linhas_tabela_html_100(
    top_regras_100,
    c("tipo_regra", "id_regra", "grupo", "modulo", "variavel", "descricao_regra", "gravidade", "ocorrencias"),
    "Nenhuma violacao encontrada."
  ),
"</table>
<h2>Resumo por modulo</h2>
<table>
<tr><th>Tipo</th><th>Grupo</th><th>Modulo</th><th>Gravidade</th><th>Regras</th><th>Ocorrencias</th></tr>",
  gerar_linhas_tabela_html_100(
    top_modulos_100,
    c("tipo_regra", "grupo", "modulo", "gravidade", "regras_com_ocorrencia", "ocorrencias"),
    "Nenhum resumo por modulo."
  ),
"</table>
<h2>Resumo por gravidade</h2>
<table>
<tr><th>Tipo</th><th>Gravidade</th><th>Regras</th><th>Ocorrencias</th></tr>",
  gerar_linhas_tabela_html_100(
    resumo_por_gravidade_100,
    c("tipo_regra", "gravidade", "regras_com_ocorrencia", "ocorrencias"),
    "Nenhum resumo por gravidade."
  ),
"</table>
<h2>Produtos gerados</h2>
<table>
<tr><th>Produto</th><th>Arquivo</th></tr>
<tr><td>Frequencia por regra</td><td>", escapar_html_100(arquivo_frequencia_100), "</td></tr>
<tr><td>Catalogo consolidado de regras</td><td>", escapar_html_100(arquivo_catalogo_100), "</td></tr>
<tr><td>Frequencia por modulo</td><td>", escapar_html_100(arquivo_modulo_100), "</td></tr>
<tr><td>Frequencia por gravidade</td><td>", escapar_html_100(arquivo_gravidade_100), "</td></tr>
<tr><td>Log do executor</td><td>", escapar_html_100(arquivo_log_100), "</td></tr>
</table>
<p class='rodape'>Relatorio gerado por 100_executar_validacao_regras_consolidada.R.</p>
</body>
</html>"
)

writeLines(html_100, arquivo_html_100, useBytes = TRUE)

mensagem_100("Consolidacao concluida.")
mensagem_100("Frequencia por regra:", arquivo_frequencia_100)
mensagem_100("Catalogo de regras:", arquivo_catalogo_100)
mensagem_100("Relatorio HTML:", arquivo_html_100)
