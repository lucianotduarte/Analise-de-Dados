# ============================================================
# 30_executar_pipeline_plausibilidade.R
# RGPH4 - Executor geral da rotina de plausibilidade
# ============================================================
# Objetivo:
# - Executar, em sequência controlada, os scripts de plausibilidade do RGPH4;
# - Registrar tempo de execução, status, erros e avisos por script;
# - Gerar log, resumo CSV/RDS e relatório HTML da execução;
# - Evitar sobrescrita de saídas por meio do id_execucao_plausibilidade,
#   normalmente baseado em data e hora;
# - Não executar automaticamente o dashboard Shiny, pois o script 29 é
#   interativo e bloqueia a sessão.
#
# Sequência executada por padrão:
#   20_configuracao_plausibilidade.R
#   21_preparar_base_validos_plausibilidade.R
#   22_criar_variaveis_derivadas_plausibilidade.R
#   22b_criar_indicador_idade_presumida.R
#   23_analisar_nao_declarados_elegiveis.R
#   24_detectar_atipicos_univariados.R
#   24b_regras_univariadas_documento.R
#   25_detectar_combinacoes_estranhas.R
#   25b_detectar_combinacoes_estranhas_parte2.R
#   26_analisar_concentracao_alertas_plausibilidade.R
#   27_gerar_relatorio_diario_plausibilidade.R
#   28_preparar_insumos_dashboard_plausibilidade.R
#
# Observações:
# - O script 29_dashboard_plausibilidade_shiny.R deve ser executado
#   separadamente, apenas quando a equipe quiser abrir o painel interativo.
# - O script 25_item13_relatorio_html.R é opcional. Se desejar executá-lo,
#   altere executar_relatorio_html_25_separado para TRUE.
# ============================================================


# ------------------------------------------------------------
# 1. Parâmetros principais
# ------------------------------------------------------------

parar_em_erro <- TRUE
executar_relatorio_html_25_separado <- FALSE
mostrar_saida_scripts_no_console <- TRUE

# Pasta onde estão os scripts de plausibilidade.
# Caminho correto informado:
# C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/Scripts/scripts_plausibilidade_rgph4
#
# IMPORTANTE: não usar getwd() como primeira opção, porque o script 30 pode ser
# chamado a partir de outra pasta.

pasta_scripts_plausibilidade_padrao <- "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/Scripts/scripts_plausibilidade_rgph4"

# Por padrão, o script 30 deve FORÇAR o uso da pasta de plausibilidade.
# Isto evita que um objeto antigo no ambiente global, como
# pasta_scripts_plausibilidade apontando para scripts_validacao_rgph4,
# seja reaproveitado indevidamente.
#
# Se algum dia for necessário usar outra pasta manualmente, defina antes:
# usar_pasta_scripts_plausibilidade_manual <- TRUE
# pasta_scripts_plausibilidade <- "C:/caminho/alternativo"

if (!exists("usar_pasta_scripts_plausibilidade_manual")) {
  usar_pasta_scripts_plausibilidade_manual <- FALSE
}

if (isTRUE(usar_pasta_scripts_plausibilidade_manual)) {
  if (!exists("pasta_scripts_plausibilidade") || is.na(pasta_scripts_plausibilidade) || !dir.exists(pasta_scripts_plausibilidade)) {
    stop("Uso manual ativado, mas 'pasta_scripts_plausibilidade' não existe ou não é uma pasta válida.")
  }
} else {
  pasta_scripts_plausibilidade <- pasta_scripts_plausibilidade_padrao
}

if (!dir.exists(pasta_scripts_plausibilidade)) {
  stop(paste0(
    "Pasta de scripts de plausibilidade não encontrada: ",
    pasta_scripts_plausibilidade,
    "\nVerifique se os scripts 20 a 28 foram salvos em Scripts/scripts_plausibilidade_rgph4."
  ))
}

pasta_scripts_plausibilidade <- normalizePath(pasta_scripts_plausibilidade, winslash = "/", mustWork = TRUE)

scripts_pipeline_plausibilidade <- c(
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

if (isTRUE(executar_relatorio_html_25_separado)) {
  scripts_pipeline_plausibilidade <- append(
    scripts_pipeline_plausibilidade,
    "25_item13_relatorio_html.R",
    after = which(scripts_pipeline_plausibilidade == "25_detectar_combinacoes_estranhas.R")
  )
}

# Conferência preliminar da pasta de scripts.
# Se algum script estiver ausente, o pipeline será interrompido antes de iniciar.
caminhos_scripts_pipeline <- file.path(pasta_scripts_plausibilidade, scripts_pipeline_plausibilidade)
scripts_ausentes_pipeline <- scripts_pipeline_plausibilidade[!file.exists(caminhos_scripts_pipeline)]

cat("============================================================
")
cat("Conferência da pasta de scripts da plausibilidade
")
cat("Pasta usada:", pasta_scripts_plausibilidade, "
")
cat("Scripts esperados:", length(scripts_pipeline_plausibilidade), "
")
cat("Scripts encontrados:", sum(file.exists(caminhos_scripts_pipeline)), "
")
cat("Scripts ausentes:", length(scripts_ausentes_pipeline), "
")
cat("============================================================
")

if (length(scripts_ausentes_pipeline) > 0) {
  cat("Scripts ausentes na pasta informada:
")
  print(scripts_ausentes_pipeline)
  stop("Pipeline interrompido: há scripts ausentes na pasta de scripts da plausibilidade.")
}


# ------------------------------------------------------------
# 2. Identificador da execução
# ------------------------------------------------------------

if (!exists("data_hora_execucao_plausibilidade")) {
  data_hora_execucao_plausibilidade <- Sys.time()
}

if (!exists("id_execucao_plausibilidade")) {
  id_execucao_plausibilidade <- format(data_hora_execucao_plausibilidade, "%Y%m%d_%H%M%S")
}

id_execucao_pipeline_30 <- id_execucao_plausibilidade


# ------------------------------------------------------------
# 3. Funções auxiliares
# ------------------------------------------------------------

campo_vazio_pipeline <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

escapar_html_pipeline <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  return(x)
}

gerar_linhas_tabela_html_pipeline <- function(df, colunas, mensagem_vazia = "Nenhum registro encontrado.") {
  
  if (is.null(df) || nrow(df) == 0) {
    return(paste0(
      "<tr><td colspan='", length(colunas), "' class='sem-registros'>",
      mensagem_vazia,
      "</td></tr>"
    ))
  }
  
  colunas_existentes <- colunas[colunas %in% names(df)]
  
  if (length(colunas_existentes) == 0) {
    return(paste0(
      "<tr><td colspan='", length(colunas), "' class='sem-registros'>",
      mensagem_vazia,
      "</td></tr>"
    ))
  }
  
  linhas <- apply(df[, colunas_existentes, drop = FALSE], 1, function(linha) {
    celulas <- paste0("<td>", escapar_html_pipeline(linha), "</td>", collapse = "")
    paste0("<tr>", celulas, "</tr>")
  })
  
  paste(linhas, collapse = "\n")
}

criar_nome_arquivo_pipeline <- function(pasta, prefixo, extensao = "csv") {
  file.path(pasta, paste0(prefixo, "_", id_execucao_pipeline_30, ".", extensao))
}

salvar_csv_pipeline <- function(df, arquivo) {
  if (!dir.exists(dirname(arquivo))) {
    dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
  }
  readr::write_csv(df, arquivo)
  return(arquivo)
}

salvar_rds_pipeline <- function(objeto, arquivo) {
  if (!dir.exists(dirname(arquivo))) {
    dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
  }
  saveRDS(objeto, arquivo)
  return(arquivo)
}

registrar_linha_log <- function(texto) {
  linha <- paste0("[", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "] ", texto)
  cat(linha, "\n")
  if (exists("conexao_log_pipeline") && isOpen(conexao_log_pipeline)) {
    writeLines(linha, conexao_log_pipeline)
  }
}

executar_script_pipeline <- function(script_nome) {
  
  caminho_script <- file.path(pasta_scripts_plausibilidade, script_nome)
  inicio <- Sys.time()
  
  resultado <- list(
    script = script_nome,
    caminho = caminho_script,
    inicio = as.character(inicio),
    fim = NA_character_,
    duracao_segundos = NA_real_,
    status = "Não executado",
    erro = "",
    avisos = "",
    linhas_saida = 0L
  )
  
  if (!file.exists(caminho_script)) {
    fim <- Sys.time()
    resultado$fim <- as.character(fim)
    resultado$duracao_segundos <- as.numeric(difftime(fim, inicio, units = "secs"))
    resultado$status <- "Erro"
    resultado$erro <- paste0("Arquivo não encontrado: ", caminho_script)
    registrar_linha_log(paste0("ERRO - ", script_nome, " - arquivo não encontrado."))
    return(resultado)
  }
  
  registrar_linha_log(paste0("Iniciando script: ", script_nome))
  
  avisos_coletados <- character(0)
  saida_coletada <- character(0)
  
  execucao <- tryCatch(
    {
      saida_coletada <- capture.output(
        withCallingHandlers(
          source(caminho_script, local = .GlobalEnv, echo = FALSE, encoding = "UTF-8"),
          warning = function(w) {
            avisos_coletados <<- c(avisos_coletados, conditionMessage(w))
            invokeRestart("muffleWarning")
          }
        ),
        type = "output"
      )
      list(ok = TRUE, erro = "")
    },
    error = function(e) {
      list(ok = FALSE, erro = conditionMessage(e))
    }
  )
  
  if (length(saida_coletada) > 0) {
    if (isTRUE(mostrar_saida_scripts_no_console)) {
      for (linha in saida_coletada) {
        registrar_linha_log(paste0("  ", linha))
      }
    } else {
      for (linha in saida_coletada) {
        if (exists("conexao_log_pipeline") && isOpen(conexao_log_pipeline)) {
          writeLines(paste0("  ", linha), conexao_log_pipeline)
        }
      }
    }
  }
  
  fim <- Sys.time()
  resultado$fim <- as.character(fim)
  resultado$duracao_segundos <- as.numeric(difftime(fim, inicio, units = "secs"))
  resultado$linhas_saida <- length(saida_coletada)
  resultado$avisos <- paste(unique(avisos_coletados), collapse = " | ")
  
  if (isTRUE(execucao$ok)) {
    resultado$status <- ifelse(length(avisos_coletados) > 0, "Executado com aviso", "Executado")
    registrar_linha_log(paste0("Concluído script: ", script_nome, " em ", round(resultado$duracao_segundos, 2), " segundos."))
  } else {
    resultado$status <- "Erro"
    resultado$erro <- execucao$erro
    registrar_linha_log(paste0("ERRO no script: ", script_nome, " | ", execucao$erro))
  }
  
  return(resultado)
}

obter_pasta_saida_pipeline <- function() {
  if (exists("pasta_saida_plausibilidade")) {
    return(file.path(pasta_saida_plausibilidade, "execucao_pipeline"))
  }
  if (exists("pasta_output_plausibilidade")) {
    return(file.path(pasta_output_plausibilidade, "execucao_pipeline"))
  }
  file.path(getwd(), "output_plausibilidade_rgph4", "execucao_pipeline")
}

localizar_arquivo_mais_recente <- function(pasta, padrao) {
  if (!dir.exists(pasta)) return(NA_character_)
  arquivos <- list.files(pasta, pattern = padrao, full.names = TRUE)
  if (length(arquivos) == 0) return(NA_character_)
  arquivos[which.max(file.info(arquivos)$mtime)]
}


# ------------------------------------------------------------
# 4. Preparar log provisório
# ------------------------------------------------------------
# Antes do script 20, ainda pode não existir a pasta principal de saída.
# Por isso, o log inicial fica em pasta local provisória. No final, ele é
# copiado para a pasta oficial de execução do pipeline.

pasta_log_provisorio <- file.path(getwd(), "logs_execucao_pipeline_plausibilidade")
if (!dir.exists(pasta_log_provisorio)) {
  dir.create(pasta_log_provisorio, recursive = TRUE, showWarnings = FALSE)
}

arquivo_log_provisorio <- file.path(
  pasta_log_provisorio,
  paste0("log_execucao_pipeline_plausibilidade_", id_execucao_pipeline_30, ".txt")
)

conexao_log_pipeline <- file(arquivo_log_provisorio, open = "wt", encoding = "UTF-8")

on.exit({
  if (exists("conexao_log_pipeline") && isOpen(conexao_log_pipeline)) {
    close(conexao_log_pipeline)
  }
}, add = TRUE)


# ------------------------------------------------------------
# 5. Executar scripts
# ------------------------------------------------------------

registrar_linha_log("============================================================")
registrar_linha_log("Início da execução geral da rotina de plausibilidade")
registrar_linha_log(paste0("ID da execução: ", id_execucao_pipeline_30))
registrar_linha_log(paste0("Pasta dos scripts: ", pasta_scripts_plausibilidade))
registrar_linha_log("============================================================")

resultados_execucao <- list()

for (script_nome in scripts_pipeline_plausibilidade) {
  
  resultado_script <- executar_script_pipeline(script_nome)
  resultados_execucao[[script_nome]] <- resultado_script
  
  if (resultado_script$status == "Erro" && isTRUE(parar_em_erro)) {
    registrar_linha_log(paste0("Pipeline interrompido por erro em: ", script_nome))
    break
  }
}

resumo_execucao_pipeline <- bind_rows(lapply(resultados_execucao, as.data.frame, stringsAsFactors = FALSE))

if (nrow(resumo_execucao_pipeline) == 0) {
  resumo_execucao_pipeline <- data.frame(
    script = character(),
    caminho = character(),
    inicio = character(),
    fim = character(),
    duracao_segundos = numeric(),
    status = character(),
    erro = character(),
    avisos = character(),
    linhas_saida = integer(),
    stringsAsFactors = FALSE
  )
}

resumo_execucao_pipeline <- resumo_execucao_pipeline %>%
  mutate(
    ordem = row_number(),
    id_execucao = id_execucao_pipeline_30,
    data_execucao_pipeline = as.character(data_hora_execucao_plausibilidade)
  ) %>%
  select(
    id_execucao, data_execucao_pipeline, ordem, script, caminho,
    inicio, fim, duracao_segundos, status, erro, avisos, linhas_saida
  )

registrar_linha_log("============================================================")
registrar_linha_log("Fim da execução dos scripts do pipeline")
registrar_linha_log("============================================================")


# ------------------------------------------------------------
# 6. Preparar pasta oficial de saída da execução
# ------------------------------------------------------------

pasta_execucao_pipeline <- obter_pasta_saida_pipeline()
if (!dir.exists(pasta_execucao_pipeline)) {
  dir.create(pasta_execucao_pipeline, recursive = TRUE, showWarnings = FALSE)
}

arquivo_resumo_pipeline_csv <- criar_nome_arquivo_pipeline(
  pasta_execucao_pipeline,
  "resumo_execucao_pipeline_plausibilidade",
  "csv"
)

arquivo_resumo_pipeline_rds <- criar_nome_arquivo_pipeline(
  pasta_execucao_pipeline,
  "resumo_execucao_pipeline_plausibilidade",
  "rds"
)

arquivo_html_pipeline <- criar_nome_arquivo_pipeline(
  pasta_execucao_pipeline,
  "relatorio_execucao_pipeline_plausibilidade",
  "html"
)

arquivo_log_pipeline <- criar_nome_arquivo_pipeline(
  pasta_execucao_pipeline,
  "log_execucao_pipeline_plausibilidade",
  "txt"
)

salvar_csv_pipeline(resumo_execucao_pipeline, arquivo_resumo_pipeline_csv)
salvar_rds_pipeline(resumo_execucao_pipeline, arquivo_resumo_pipeline_rds)

# Fecha o log provisório antes de copiar para a pasta oficial.
if (exists("conexao_log_pipeline") && isOpen(conexao_log_pipeline)) {
  close(conexao_log_pipeline)
}

file.copy(arquivo_log_provisorio, arquivo_log_pipeline, overwrite = TRUE)


# ------------------------------------------------------------
# 7. Verificar principais produtos gerados
# ------------------------------------------------------------

pasta_saida_base <- if (exists("pasta_saida_plausibilidade")) {
  pasta_saida_plausibilidade
} else if (exists("pasta_output_plausibilidade")) {
  pasta_output_plausibilidade
} else {
  file.path(getwd(), "output_plausibilidade_rgph4")
}

produtos_esperados <- data.frame(
  etapa = c(
    "23_nao_declarados",
    "24_atipicos_univariados",
    "24b_univariadas_documento",
    "25_combinacoes_parte1",
    "25b_combinacoes_parte2",
    "26_concentracao_alertas",
    "27_relatorio_diario",
    "28_insumos_dashboard"
  ),
  pasta = c(
    if (exists("pasta_nao_declarados")) pasta_nao_declarados else file.path(pasta_saida_base, "nao_declarados"),
    if (exists("pasta_atipicos_univariados")) pasta_atipicos_univariados else file.path(pasta_saida_base, "atipicos_univariados"),
    if (exists("pasta_atipicos_univariados")) pasta_atipicos_univariados else file.path(pasta_saida_base, "atipicos_univariados"),
    if (exists("pasta_combinacoes_estranhas")) pasta_combinacoes_estranhas else file.path(pasta_saida_base, "combinacoes_estranhas"),
    if (exists("pasta_combinacoes_estranhas")) pasta_combinacoes_estranhas else file.path(pasta_saida_base, "combinacoes_estranhas"),
    if (exists("pasta_concentracao_alertas")) pasta_concentracao_alertas else file.path(pasta_saida_base, "concentracao_alertas"),
    if (exists("pasta_relatorio_diario")) pasta_relatorio_diario else file.path(pasta_saida_base, "relatorio_diario"),
    if (exists("pasta_dashboard_plausibilidade")) pasta_dashboard_plausibilidade else file.path(pasta_saida_base, "dashboard")
  ),
  padrao = c(
    "^relatorio_nao_declarados_.*\\.html$",
    "^relatorio_atipicos_univariados_.*\\.html$",
    "^relatorio_univariadas_documento_.*\\.html$",
    "^relatorio_combinacoes_estranhas_.*\\.html$",
    "^relatorio_combinacoes_estranhas_25b_.*\\.html$",
    "^relatorio_concentracao_alertas_.*\\.html$",
    "^relatorio_diario_plausibilidade_.*\\.html$",
    "^relatorio_insumos_dashboard_.*\\.html$"
  ),
  stringsAsFactors = FALSE
)

produtos_esperados$arquivo_mais_recente <- mapply(
  localizar_arquivo_mais_recente,
  produtos_esperados$pasta,
  produtos_esperados$padrao,
  USE.NAMES = FALSE
)

produtos_esperados$existe <- !is.na(produtos_esperados$arquivo_mais_recente) & file.exists(produtos_esperados$arquivo_mais_recente)

arquivo_produtos_esperados_csv <- criar_nome_arquivo_pipeline(
  pasta_execucao_pipeline,
  "produtos_gerados_pipeline_plausibilidade",
  "csv"
)

salvar_csv_pipeline(produtos_esperados, arquivo_produtos_esperados_csv)


# ------------------------------------------------------------
# 8. Indicadores de execução
# ------------------------------------------------------------

total_scripts_planejados <- length(scripts_pipeline_plausibilidade)
total_scripts_executados <- sum(resumo_execucao_pipeline$status %in% c("Executado", "Executado com aviso"), na.rm = TRUE)
total_scripts_com_aviso <- sum(resumo_execucao_pipeline$status == "Executado com aviso", na.rm = TRUE)
total_scripts_com_erro <- sum(resumo_execucao_pipeline$status == "Erro", na.rm = TRUE)
tempo_total_segundos <- sum(as.numeric(resumo_execucao_pipeline$duracao_segundos), na.rm = TRUE)
status_final_pipeline <- ifelse(total_scripts_com_erro > 0, "Concluído com erro", "Concluído")

resumo_final_pipeline <- data.frame(
  indicador = c(
    "status_final_pipeline",
    "scripts_planejados",
    "scripts_executados",
    "scripts_com_aviso",
    "scripts_com_erro",
    "tempo_total_segundos",
    "produtos_html_esperados",
    "produtos_html_encontrados"
  ),
  valor = c(
    status_final_pipeline,
    total_scripts_planejados,
    total_scripts_executados,
    total_scripts_com_aviso,
    total_scripts_com_erro,
    round(tempo_total_segundos, 2),
    nrow(produtos_esperados),
    sum(produtos_esperados$existe, na.rm = TRUE)
  ),
  stringsAsFactors = FALSE
)

arquivo_resumo_final_csv <- criar_nome_arquivo_pipeline(
  pasta_execucao_pipeline,
  "sumario_final_execucao_pipeline_plausibilidade",
  "csv"
)

salvar_csv_pipeline(resumo_final_pipeline, arquivo_resumo_final_csv)


# ------------------------------------------------------------
# 9. Relatório HTML da execução
# ------------------------------------------------------------

estilo_html_pipeline <- "
<style>
  body { font-family: Arial, Helvetica, sans-serif; margin: 28px; background: #f5f7fb; color: #1f2933; }
  h1 { color: #12355b; margin-bottom: 4px; }
  h2 { color: #12355b; margin-top: 28px; border-bottom: 2px solid #d9e2ec; padding-bottom: 6px; }
  .subtitulo { color: #52606d; margin-top: 0; }
  .cards { display: grid; grid-template-columns: repeat(auto-fit, minmax(180px, 1fr)); gap: 14px; margin: 22px 0; }
  .card { background: white; border-radius: 10px; padding: 16px; box-shadow: 0 1px 5px rgba(0,0,0,0.08); border-left: 6px solid #486581; }
  .card.problema { border-left-color: #c0392b; }
  .card.alerta { border-left-color: #f39c12; }
  .card.ok { border-left-color: #27ae60; }
  .card.operacional { border-left-color: #2f80ed; }
  .numero { font-size: 26px; font-weight: bold; margin-bottom: 4px; }
  .rotulo { color: #52606d; font-size: 13px; }
  .nota { background: #fff7e6; border-left: 5px solid #f39c12; padding: 12px 14px; margin: 18px 0; border-radius: 8px; }
  table { border-collapse: collapse; width: 100%; background: white; margin-top: 10px; box-shadow: 0 1px 4px rgba(0,0,0,0.05); }
  th, td { border: 1px solid #d9e2ec; padding: 7px 8px; font-size: 12px; vertical-align: top; }
  th { background: #12355b; color: white; text-align: left; }
  tr:nth-child(even) td { background: #f8fafc; }
  .sem-registros { text-align: center; color: #52606d; font-style: italic; }
  .rodape { margin-top: 28px; color: #52606d; font-size: 12px; }
</style>"

classe_status <- ifelse(total_scripts_com_erro > 0, "problema", ifelse(total_scripts_com_aviso > 0, "alerta", "ok"))

html_pipeline <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Execução do Pipeline de Plausibilidade - RGPH4</title>
", estilo_html_pipeline, "
</head>
<body>

<h1>Execução do Pipeline de Plausibilidade - RGPH4</h1>
<p class='subtitulo'>Execução: ", escapar_html_pipeline(as.character(data_hora_execucao_plausibilidade)), " | ID: ", escapar_html_pipeline(id_execucao_pipeline_30), "</p>

<div class='cards'>
  <div class='card ", classe_status, "'><div class='numero'>", escapar_html_pipeline(status_final_pipeline), "</div><div class='rotulo'>Status final</div></div>
  <div class='card operacional'><div class='numero'>", total_scripts_planejados, "</div><div class='rotulo'>Scripts planejados</div></div>
  <div class='card ok'><div class='numero'>", total_scripts_executados, "</div><div class='rotulo'>Scripts executados</div></div>
  <div class='card alerta'><div class='numero'>", total_scripts_com_aviso, "</div><div class='rotulo'>Scripts com aviso</div></div>
  <div class='card problema'><div class='numero'>", total_scripts_com_erro, "</div><div class='rotulo'>Scripts com erro</div></div>
  <div class='card operacional'><div class='numero'>", round(tempo_total_segundos, 1), "</div><div class='rotulo'>Tempo total em segundos</div></div>
  <div class='card operacional'><div class='numero'>", sum(produtos_esperados$existe, na.rm = TRUE), " / ", nrow(produtos_esperados), "</div><div class='rotulo'>Produtos HTML encontrados</div></div>
</div>

<div class='nota'>
Este relatório documenta a execução automática da rotina de plausibilidade. O dashboard Shiny não é aberto por este script; para abrir o painel, execute separadamente o script 29_dashboard_plausibilidade_shiny.R.
</div>

<h2>Sumário final</h2>
<table>
  <tr><th>Indicador</th><th>Valor</th></tr>
  ", gerar_linhas_tabela_html_pipeline(
    resumo_final_pipeline,
    c("indicador", "valor"),
    "Nenhum indicador final."
  ), "
</table>

<h2>Status por script</h2>
<table>
  <tr><th>Ordem</th><th>Script</th><th>Status</th><th>Duração segundos</th><th>Erro</th><th>Avisos</th></tr>
  ", gerar_linhas_tabela_html_pipeline(
    resumo_execucao_pipeline,
    c("ordem", "script", "status", "duracao_segundos", "erro", "avisos"),
    "Nenhum script registrado."
  ), "
</table>

<h2>Produtos HTML principais encontrados</h2>
<table>
  <tr><th>Etapa</th><th>Existe</th><th>Arquivo mais recente</th></tr>
  ", gerar_linhas_tabela_html_pipeline(
    produtos_esperados,
    c("etapa", "existe", "arquivo_mais_recente"),
    "Nenhum produto esperado registrado."
  ), "
</table>

<h2>Arquivos gerados pelo executor</h2>
<table>
  <tr><th>Produto</th><th>Arquivo</th></tr>
  <tr><td>Resumo da execução CSV</td><td>", escapar_html_pipeline(arquivo_resumo_pipeline_csv), "</td></tr>
  <tr><td>Resumo da execução RDS</td><td>", escapar_html_pipeline(arquivo_resumo_pipeline_rds), "</td></tr>
  <tr><td>Sumário final CSV</td><td>", escapar_html_pipeline(arquivo_resumo_final_csv), "</td></tr>
  <tr><td>Produtos esperados CSV</td><td>", escapar_html_pipeline(arquivo_produtos_esperados_csv), "</td></tr>
  <tr><td>Log TXT</td><td>", escapar_html_pipeline(arquivo_log_pipeline), "</td></tr>
  <tr><td>Relatório HTML</td><td>", escapar_html_pipeline(arquivo_html_pipeline), "</td></tr>
</table>

<p class='rodape'>
Relatório gerado pela rotina 30_executar_pipeline_plausibilidade.R.
</p>

</body>
</html>"
)

writeLines(html_pipeline, arquivo_html_pipeline, useBytes = TRUE)


# ------------------------------------------------------------
# 10. Mensagem final
# ------------------------------------------------------------

cat("============================================================\n")
cat("Executor geral da plausibilidade concluído\n")
cat("ID da execução:", id_execucao_pipeline_30, "\n")
cat("Status final:", status_final_pipeline, "\n")
cat("Scripts planejados:", total_scripts_planejados, "\n")
cat("Scripts executados:", total_scripts_executados, "\n")
cat("Scripts com aviso:", total_scripts_com_aviso, "\n")
cat("Scripts com erro:", total_scripts_com_erro, "\n")
cat("Tempo total em segundos:", round(tempo_total_segundos, 2), "\n")
cat("Resumo CSV:", arquivo_resumo_pipeline_csv, "\n")
cat("Log TXT:", arquivo_log_pipeline, "\n")
cat("Relatório HTML:", arquivo_html_pipeline, "\n")
cat("============================================================\n")

if (total_scripts_com_erro > 0 && isTRUE(parar_em_erro)) {
  stop("Pipeline concluído com erro. Verifique o relatório HTML e o log TXT gerados pelo script 30.")
}
