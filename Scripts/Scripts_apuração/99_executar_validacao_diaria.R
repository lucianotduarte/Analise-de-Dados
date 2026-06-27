# ============================================================
# 99_executar_validacao_diaria.R
# RGPH4 - Execução completa da rotina diária de validação
# ============================================================
# Este script executa, em sequência, todos os scripts da rotina diária
# de validação dos dados transmitidos ao servidor central do RGPH4.
#
# Objetivo:
# - Garantir execução padronizada dos scripts;
# - Usar o mesmo id_execucao em todos os produtos;
# - Registrar tempo de execução por etapa;
# - Interromper a rotina em caso de erro crítico;
# - Gerar log em CSV e HTML ao final.
#
# Como usar:
# 1) Salvar este script na mesma pasta dos demais scripts R.
# 2) Abrir o R/RStudio nessa pasta ou definir o diretório de trabalho para ela.
# 3) Executar:
#      source("99_executar_validacao_diaria.R")
#
# Observação:
# - O script 01_configuracao.R deve ser o primeiro a rodar.
# - Os scripts seguintes dependem dos objetos criados pelos anteriores.
# ============================================================


# ------------------------------------------------------------
# 1. Configurações iniciais do executor
# ------------------------------------------------------------

options(stringsAsFactors = FALSE)

inicio_rotina_99 <- Sys.time()

# Diretório onde estão os scripts.
# Caminho padrão informado para a rotina de validação.
# O uso de getwd() como primeira opção foi evitado para impedir que
# o executor procure scripts em pasta errada.
diretorio_scripts_padrao <- "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/Scripts/scripts_validacao_rgph4"

if (!exists("usar_diretorio_scripts_manual")) {
  usar_diretorio_scripts_manual <- FALSE
}

if (isTRUE(usar_diretorio_scripts_manual)) {
  if (!exists("diretorio_scripts") || is.na(diretorio_scripts) || !dir.exists(diretorio_scripts)) {
    stop("Uso manual ativado, mas 'diretorio_scripts' não existe ou não é uma pasta válida.")
  }
} else {
  diretorio_scripts <- diretorio_scripts_padrao
}

if (!dir.exists(diretorio_scripts)) {
  stop(paste0("Diretório dos scripts não encontrado: ", diretorio_scripts))
}

diretorio_scripts <- normalizePath(diretorio_scripts, winslash = "/", mustWork = TRUE)

cat("============================================================\n")
cat("RGPH4 - Execução completa da validação diária\n")
cat("Início:", as.character(inicio_rotina_99), "\n")
cat("Diretório dos scripts:", diretorio_scripts, "\n")
cat("============================================================\n")


# ------------------------------------------------------------
# 2. Lista de scripts a executar
# ------------------------------------------------------------

scripts_validacao <- data.frame(
  ordem = c(
    1, 2, 3, 4, 5,
    10, 11, 12, 13, 14, 15, 16, 17
  ),
  script = c(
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
  ),
  etapa = c(
    "Configuração geral",
    "Leitura do dicionário",
    "Leitura dos dados brutos",
    "Auditoria estrutural das tabelas",
    "Preparação de variáveis derivadas",
    "Validação do módulo Edifício",
    "Validação do módulo Alojamento",
    "Validação do módulo Agregado Familiar",
    "Validação da listagem em individuo.csv",
    "Validação do questionário individual completo",
    "Validação de emigração internacional",
    "Validação de mortalidade",
    "Consolidação, relatório executivo e validação operacional"
  ),
  obrigatorio = TRUE,
  stringsAsFactors = FALSE
)

scripts_validacao$arquivo <- file.path(diretorio_scripts, scripts_validacao$script)


# ------------------------------------------------------------
# 3. Verificar existência dos scripts antes de iniciar
# ------------------------------------------------------------

scripts_ausentes <- scripts_validacao[!file.exists(scripts_validacao$arquivo), ]

if (nrow(scripts_ausentes) > 0) {
  cat("\nERRO: os seguintes scripts obrigatórios não foram encontrados:\n")
  print(scripts_ausentes[, c("ordem", "script", "arquivo")])
  stop("Execução interrompida. Verifique se todos os scripts estão salvos na pasta correta.")
}


# ------------------------------------------------------------
# 4. Funções auxiliares do executor
# ------------------------------------------------------------

formatar_tempo <- function(segundos) {
  segundos <- as.numeric(segundos)
  if (is.na(segundos)) return("")
  
  horas <- floor(segundos / 3600)
  minutos <- floor((segundos %% 3600) / 60)
  seg <- round(segundos %% 60, 1)
  
  sprintf("%02dh %02dm %04.1fs", horas, minutos, seg)
}

escapar_html <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  return(x)
}

gerar_linhas_tabela <- function(df, colunas, mensagem_vazia = "Nenhum registro encontrado.") {
  
  if (is.null(df) || nrow(df) == 0) {
    return(paste0(
      "<tr><td colspan='", length(colunas), "' class='sem-registros'>",
      mensagem_vazia,
      "</td></tr>"
    ))
  }
  
  linhas <- apply(df[, colunas, drop = FALSE], 1, function(linha) {
    celulas <- paste0("<td>", escapar_html(linha), "</td>", collapse = "")
    paste0("<tr>", celulas, "</tr>")
  })
  
  paste(linhas, collapse = "\n")
}

salvar_log_execucao <- function(log_execucao, erro_final = FALSE) {
  
  # Se 01_configuracao.R já rodou, usa as pastas da configuração.
  # Caso contrário, cria uma pasta temporária de logs dentro do diretório dos scripts.
  if (exists("pasta_resumos", envir = .GlobalEnv) && exists("pasta_relatorios", envir = .GlobalEnv)) {
    pasta_log_csv <- get("pasta_resumos", envir = .GlobalEnv)
    pasta_log_html <- get("pasta_relatorios", envir = .GlobalEnv)
  } else {
    pasta_log_csv <- file.path(diretorio_scripts, "logs_validacao_rgph4")
    pasta_log_html <- file.path(diretorio_scripts, "logs_validacao_rgph4")
  }
  
  if (!dir.exists(pasta_log_csv)) dir.create(pasta_log_csv, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(pasta_log_html)) dir.create(pasta_log_html, recursive = TRUE, showWarnings = FALSE)
  
  id_execucao_log <- if (exists("id_execucao", envir = .GlobalEnv)) {
    get("id_execucao", envir = .GlobalEnv)
  } else {
    format(Sys.time(), "%Y%m%d_%H%M%S")
  }
  
  arquivo_log_csv <- file.path(
    pasta_log_csv,
    paste0("log_execucao_validacao_diaria_", id_execucao_log, ".csv")
  )
  
  arquivo_log_html <- file.path(
    pasta_log_html,
    paste0("log_execucao_validacao_diaria_", id_execucao_log, ".html")
  )
  
  if (requireNamespace("readr", quietly = TRUE)) {
    readr::write_csv2(log_execucao, arquivo_log_csv)
  } else {
    write.csv(log_execucao, arquivo_log_csv, row.names = FALSE, fileEncoding = "UTF-8")
  }
  
  total_scripts <- nrow(log_execucao)
  total_ok <- sum(log_execucao$status == "OK", na.rm = TRUE)
  total_erro <- sum(log_execucao$status == "ERRO", na.rm = TRUE)
  total_pendente <- sum(log_execucao$status == "PENDENTE", na.rm = TRUE)
  tempo_total <- difftime(Sys.time(), inicio_rotina_99, units = "secs")
  
  html_log <- paste0(
    "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Log da Execução da Validação Diária - RGPH4</title>
<style>
  body { font-family: Arial, Helvetica, sans-serif; margin: 28px; background-color: #f5f7fb; color: #222; }
  h1 { color: #12355b; margin-bottom: 4px; }
  h2 { color: #12355b; margin-top: 28px; border-bottom: 2px solid #d8e2ef; padding-bottom: 6px; }
  .subtitulo { color: #555; margin-top: 0; margin-bottom: 22px; }
  .cards { display: flex; gap: 14px; flex-wrap: wrap; margin-bottom: 20px; }
  .card { background: white; border-radius: 10px; padding: 16px 18px; box-shadow: 0 2px 8px rgba(0,0,0,0.08); min-width: 180px; border-left: 6px solid #2f5f98; }
  .card.ok { border-left-color: #237a35; }
  .card.erro { border-left-color: #b00020; }
  .card.alerta { border-left-color: #b8860b; }
  .card .numero { font-size: 28px; font-weight: bold; color: #12355b; }
  .card .rotulo { font-size: 13px; color: #666; margin-top: 4px; }
  table { border-collapse: collapse; width: 100%; background: white; box-shadow: 0 2px 8px rgba(0,0,0,0.06); border-radius: 8px; overflow: hidden; margin-bottom: 24px; }
  th { background: #12355b; color: white; text-align: left; padding: 9px; font-size: 13px; }
  td { border-bottom: 1px solid #e6e9ef; padding: 8px; font-size: 12px; vertical-align: top; }
  tr:nth-child(even) td { background: #f9fbfe; }
  .sem-registros { text-align: center; padding: 18px; color: #237a35; font-weight: bold; }
  .nota { background: #fff8e5; border-left: 6px solid #d49b00; padding: 12px 14px; border-radius: 8px; margin-bottom: 20px; font-size: 13px; }
  .rodape { color: #666; font-size: 12px; margin-top: 30px; }
</style>
</head>
<body>

<h1>Log da Execução da Validação Diária - RGPH4</h1>
<p class='subtitulo'>ID da execução: ", escapar_html(id_execucao_log), " | Início: ", escapar_html(as.character(inicio_rotina_99)), " | Atualização: ", escapar_html(as.character(Sys.time())), "</p>

<div class='cards'>
  <div class='card'><div class='numero'>", total_scripts, "</div><div class='rotulo'>Scripts programados</div></div>
  <div class='card ok'><div class='numero'>", total_ok, "</div><div class='rotulo'>Scripts concluídos</div></div>
  <div class='card erro'><div class='numero'>", total_erro, "</div><div class='rotulo'>Scripts com erro</div></div>
  <div class='card alerta'><div class='numero'>", total_pendente, "</div><div class='rotulo'>Scripts pendentes</div></div>
  <div class='card'><div class='numero'>", escapar_html(formatar_tempo(tempo_total)), "</div><div class='rotulo'>Tempo total</div></div>
</div>

<div class='nota'>
Este log registra a execução sequencial dos scripts da validação diária. Se houver erro, a rotina é interrompida e os scripts restantes permanecem como pendentes.
</div>

<h2>Detalhamento da execução</h2>
<table>
  <tr>
    <th>Ordem</th><th>Script</th><th>Etapa</th><th>Status</th><th>Início</th><th>Fim</th><th>Duração</th><th>Mensagem</th>
  </tr>
  ", gerar_linhas_tabela(
    log_execucao,
    c("ordem", "script", "etapa", "status", "inicio", "fim", "duracao", "mensagem"),
    "Nenhum script executado."
  ), "
</table>

<p class='rodape'>
CSV do log: ", escapar_html(arquivo_log_csv), "<br>
HTML do log: ", escapar_html(arquivo_log_html), "
</p>

</body>
</html>"
  )
  
  writeLines(html_log, arquivo_log_html, useBytes = TRUE)
  
  return(list(csv = arquivo_log_csv, html = arquivo_log_html))
}


# ------------------------------------------------------------
# 5. Inicializar log da execução
# ------------------------------------------------------------

log_execucao <- scripts_validacao[, c("ordem", "script", "etapa")]
log_execucao$status <- "PENDENTE"
log_execucao$inicio <- ""
log_execucao$fim <- ""
log_execucao$duracao <- ""
log_execucao$mensagem <- ""
log_execucao$arquivo <- scripts_validacao$arquivo


# ------------------------------------------------------------
# 6. Executar scripts na ordem definida
# ------------------------------------------------------------
# Atenção técnica:
# os scripts chamados por source(..., local = .GlobalEnv) podem criar ou alterar
# objetos no ambiente global, inclusive objetos com nomes simples como i,
# resultado, status etc. Para evitar que isso corrompa o executor, o índice da
# etapa e os nomes da etapa são guardados em um ambiente privado antes de cada
# source().

.estado_executor_validacao_99 <- new.env(parent = emptyenv())

for (idx_execucao_validacao_99 in seq_len(nrow(scripts_validacao))) {
  
  .estado_executor_validacao_99$idx <- idx_execucao_validacao_99
  .estado_executor_validacao_99$script_atual <- scripts_validacao$script[idx_execucao_validacao_99]
  .estado_executor_validacao_99$arquivo_atual <- scripts_validacao$arquivo[idx_execucao_validacao_99]
  .estado_executor_validacao_99$etapa_atual <- scripts_validacao$etapa[idx_execucao_validacao_99]
  .estado_executor_validacao_99$ordem_atual <- scripts_validacao$ordem[idx_execucao_validacao_99]
  
  cat("\n------------------------------------------------------------\n")
  cat("Executando etapa", .estado_executor_validacao_99$ordem_atual, "-", .estado_executor_validacao_99$etapa_atual, "\n")
  cat("Script:", .estado_executor_validacao_99$script_atual, "\n")
  cat("------------------------------------------------------------\n")
  
  .estado_executor_validacao_99$inicio_script <- Sys.time()
  
  log_execucao$status[.estado_executor_validacao_99$idx] <- "EM EXECUÇÃO"
  log_execucao$inicio[.estado_executor_validacao_99$idx] <- as.character(.estado_executor_validacao_99$inicio_script)
  
  .avisos_executor_validacao_99 <- new.env(parent = emptyenv())
  .avisos_executor_validacao_99$avisos <- character(0)
  
  resultado_execucao_99 <- tryCatch(
    {
      withCallingHandlers(
        {
          source(.estado_executor_validacao_99$arquivo_atual, encoding = "UTF-8", local = .GlobalEnv)
        },
        warning = function(w) {
          .avisos_executor_validacao_99$avisos <- c(
            .avisos_executor_validacao_99$avisos,
            conditionMessage(w)
          )
          invokeRestart("muffleWarning")
        }
      )
      
      if (length(.avisos_executor_validacao_99$avisos) > 0) {
        list(
          status = "OK",
          mensagem = paste0(
            "Executado com sucesso, com ",
            length(unique(.avisos_executor_validacao_99$avisos)),
            " aviso(s): ",
            paste(unique(.avisos_executor_validacao_99$avisos), collapse = " | ")
          )
        )
      } else {
        list(status = "OK", mensagem = "Executado com sucesso.")
      }
    },
    error = function(e) {
      list(status = "ERRO", mensagem = conditionMessage(e))
    }
  )
  
  .estado_executor_validacao_99$fim_script <- Sys.time()
  .estado_executor_validacao_99$duracao_script <- difftime(
    .estado_executor_validacao_99$fim_script,
    .estado_executor_validacao_99$inicio_script,
    units = "secs"
  )
  
  idx_log_99 <- .estado_executor_validacao_99$idx
  
  log_execucao$status[idx_log_99] <- resultado_execucao_99$status[1]
  log_execucao$fim[idx_log_99] <- as.character(.estado_executor_validacao_99$fim_script)
  log_execucao$duracao[idx_log_99] <- formatar_tempo(.estado_executor_validacao_99$duracao_script)
  log_execucao$mensagem[idx_log_99] <- resultado_execucao_99$mensagem[1]
  
  if (resultado_execucao_99$status[1] == "OK") {
    cat("Etapa concluída com sucesso:", .estado_executor_validacao_99$script_atual, "\n")
    cat("Duração:", formatar_tempo(.estado_executor_validacao_99$duracao_script), "\n")
  }
  
  if (resultado_execucao_99$status[1] == "ERRO") {
    cat("\nERRO na etapa:", .estado_executor_validacao_99$etapa_atual, "\n")
    cat("Script:", .estado_executor_validacao_99$script_atual, "\n")
    cat("Mensagem:", resultado_execucao_99$mensagem[1], "\n")
    
    arquivos_log <- salvar_log_execucao(log_execucao, erro_final = TRUE)
    
    cat("\nLog CSV:", arquivos_log$csv, "\n")
    cat("Log HTML:", arquivos_log$html, "\n")
    cat("\nExecução interrompida. Corrija o erro e execute novamente o script 99.\n")
    
    stop(paste0(
      "Execução interrompida no script ",
      .estado_executor_validacao_99$script_atual,
      ": ",
      resultado_execucao_99$mensagem[1]
    ))
  }
}


# ------------------------------------------------------------
# 7. Salvar log final da execução
# ------------------------------------------------------------

fim_rotina_99 <- Sys.time()
tempo_total_99 <- difftime(fim_rotina_99, inicio_rotina_99, units = "secs")

arquivos_log <- salvar_log_execucao(log_execucao, erro_final = FALSE)


# ------------------------------------------------------------
# 8. Mensagem final
# ------------------------------------------------------------

cat("\n============================================================\n")
cat("RGPH4 - Validação diária concluída\n")
cat("Início:", as.character(inicio_rotina_99), "\n")
cat("Fim:", as.character(fim_rotina_99), "\n")
cat("Tempo total:", formatar_tempo(tempo_total_99), "\n")
cat("Scripts executados com sucesso:", sum(log_execucao$status == "OK", na.rm = TRUE), "de", nrow(log_execucao), "\n")
cat("Log CSV:", arquivos_log$csv, "\n")
cat("Log HTML:", arquivos_log$html, "\n")

if (exists("arquivo_html_executivo", envir = .GlobalEnv)) {
  cat("Relatório executivo:", get("arquivo_html_executivo", envir = .GlobalEnv), "\n")
}

if (exists("arquivo_falhas_consolidadas", envir = .GlobalEnv)) {
  cat("Falhas consolidadas:", get("arquivo_falhas_consolidadas", envir = .GlobalEnv), "\n")
}

cat("============================================================\n")
