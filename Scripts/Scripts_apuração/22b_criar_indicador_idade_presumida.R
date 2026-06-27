# ============================================================
# 22b_criar_indicador_idade_presumida.R
# RGPH4 - Indicador da forma de obtenção da idade
# ============================================================
# Objetivo:
# - Criar indicadores específicos para identificar se a idade foi obtida por:
#     1) data de nascimento;
#     2) idade declarada em anos;
#     3) idade declarada em meses;
#     9) idade não determinada.
# - Criar também um indicador binário de idade presumida/declarada.
#
# Conceito operacional:
# - Idade por data de nascimento: quando a idade pode ser calculada a partir
#   de IND0071, IND0072 e IND0073, mesmo com aproximações para dia ou mês.
# - Idade declarada/presumida em anos: quando não há data suficiente, mas há IND0082.
# - Idade declarada/presumida em meses: quando não há data suficiente nem IND0082,
#   mas há IND0081 entre 0 e 11 meses.
#
# Deve ser executado depois de:
#   20_configuracao_plausibilidade.R
#   21_preparar_base_validos_plausibilidade.R
#   22_criar_variaveis_derivadas_plausibilidade.R
#
# Saídas:
# - Base indivíduo atualizada em RDS;
# - Lista de bases derivadas atualizada em RDS;
# - Resumo CSV;
# - Relatório HTML.
# ============================================================


# ------------------------------------------------------------
# 1. Pacotes necessários
# ------------------------------------------------------------

library(dplyr)
library(readr)
library(stringr)


# ------------------------------------------------------------
# 2. Verificações iniciais
# ------------------------------------------------------------

if (!exists("id_execucao_plausibilidade")) {
  stop("Objeto 'id_execucao_plausibilidade' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("pasta_variaveis_derivadas")) {
  stop("Objeto 'pasta_variaveis_derivadas' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("pasta_bases_analiticas")) {
  stop("Objeto 'pasta_bases_analiticas' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("pasta_relatorios_plausibilidade")) {
  stop("Objeto 'pasta_relatorios_plausibilidade' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("pasta_bases_plausibilidade")) {
  pasta_bases_plausibilidade <- pasta_variaveis_derivadas
}

pasta_bases_recodificadas_plausibilidade <- file.path(
  pasta_bases_plausibilidade,
  "bases_recodificadas"
)

if (!exists("data_hora_execucao_plausibilidade")) {
  data_hora_execucao_plausibilidade <- Sys.time()
}

if (!exists("data_referencia_idade")) {
  data_referencia_idade <- as.Date("2026-06-01")
}

if (!dir.exists(pasta_variaveis_derivadas)) {
  dir.create(pasta_variaveis_derivadas, recursive = TRUE, showWarnings = FALSE)
}

if (!dir.exists(pasta_relatorios_plausibilidade)) {
  dir.create(pasta_relatorios_plausibilidade, recursive = TRUE, showWarnings = FALSE)
}

if (!exists("estilo_html_plausibilidade")) {
  estilo_html_plausibilidade <- "<style>body{font-family:Arial;margin:28px;} table{border-collapse:collapse;width:100%;} th,td{border:1px solid #ddd;padding:6px;} th{background:#12355b;color:white;}</style>"
}

if (!exists("opcoes_plausibilidade")) {
  opcoes_plausibilidade <- list(mostrar_mensagens_console = TRUE)
}


# ------------------------------------------------------------
# 3. Funções auxiliares
# ------------------------------------------------------------

if (!exists("campo_vazio")) {
  campo_vazio <- function(x) {
    is.na(x) | trimws(as.character(x)) == ""
  }
}

converter_numero_local <- function(x) {
  x <- trimws(as.character(x))
  x[campo_vazio(x)] <- NA
  x <- gsub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

escapar_html_local <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  return(x)
}

gerar_linhas_tabela_html_local <- function(df, colunas, mensagem_vazia = "Nenhum registro encontrado.") {
  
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
    celulas <- paste0("<td>", escapar_html_local(linha), "</td>", collapse = "")
    paste0("<tr>", celulas, "</tr>")
  })
  
  paste(linhas, collapse = "\n")
}

criar_nome_arquivo_local <- function(pasta, prefixo, extensao = "csv") {
  file.path(
    pasta,
    paste0(prefixo, "_", id_execucao_plausibilidade, ".", extensao)
  )
}

salvar_csv_seguro_local <- function(df, arquivo) {
  if (!dir.exists(dirname(arquivo))) {
    dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
  }
  readr::write_csv2(df, arquivo)
  return(arquivo)
}

salvar_rds_seguro_local <- function(objeto, arquivo) {
  if (!dir.exists(dirname(arquivo))) {
    dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
  }
  saveRDS(objeto, arquivo)
  return(arquivo)
}

obter_arquivo_mais_recente_local <- function(pasta, padrao) {
  arquivos <- list.files(path = pasta, pattern = padrao, full.names = TRUE)
  if (length(arquivos) == 0) return(NA_character_)
  arquivos[which.max(file.info(arquivos)$mtime)]
}

get_chr_local <- function(df, coluna) {
  if (is.null(df) || nrow(df) == 0) return(character(0))
  if (coluna %in% names(df)) return(as.character(df[[coluna]]))
  rep(NA_character_, nrow(df))
}

get_num_local <- function(df, coluna) {
  converter_numero_local(get_chr_local(df, coluna))
}

idade_em_anos_local <- function(data_nascimento, data_referencia) {
  
  resultado <- rep(NA_real_, length(data_nascimento))
  idx <- !is.na(data_nascimento) & !is.na(data_referencia)
  
  if (!any(idx)) return(resultado)
  
  ano_ref <- as.integer(format(data_referencia, "%Y"))
  mesdia_ref <- as.integer(format(data_referencia, "%m%d"))
  
  ano_nasc <- as.integer(format(data_nascimento[idx], "%Y"))
  mesdia_nasc <- as.integer(format(data_nascimento[idx], "%m%d"))
  
  idade <- ano_ref - ano_nasc
  idade <- idade - ifelse(mesdia_ref < mesdia_nasc, 1, 0)
  
  resultado[idx] <- idade
  return(resultado)
}

criar_data_nascimento_plausibilidade_local <- function(df) {
  
  if (is.null(df) || nrow(df) == 0) return(as.Date(character(0)))
  
  dia <- get_num_local(df, "IND0071")
  mes <- get_num_local(df, "IND0072")
  ano <- get_num_local(df, "IND0073")
  
  dia_calc <- dia
  mes_calc <- mes
  
  # Se existe mês e ano, mas falta dia, usar dia 15.
  idx_sem_dia <- is.na(dia_calc) & !is.na(mes_calc) & !is.na(ano)
  dia_calc[idx_sem_dia] <- 15
  
  # Se existe apenas ano, usar 01/07 do ano informado.
  idx_so_ano <- is.na(dia_calc) & is.na(mes_calc) & !is.na(ano)
  dia_calc[idx_so_ano] <- 1
  mes_calc[idx_so_ano] <- 7
  
  data_txt <- ifelse(
    is.na(dia_calc) | is.na(mes_calc) | is.na(ano),
    NA_character_,
    sprintf("%04d-%02d-%02d", as.integer(ano), as.integer(mes_calc), as.integer(dia_calc))
  )
  
  suppressWarnings(as.Date(data_txt))
}


# ------------------------------------------------------------
# 4. Carregar base indivíduo derivada
# ------------------------------------------------------------
# Estrutura oficial definida no script 20:
#   - Bases derivadas/plausibilidade: output_plausibilidade_rgph4/02_bases_plausibilidade
#   - Bases recodificadas do script 21: output_plausibilidade_rgph4/02_bases_plausibilidade/bases_recodificadas
#   - Relatórios: output_plausibilidade_rgph4/05_relatorios
#
# Prioridade de leitura:
#   1) objeto bases_plausibilidade_derivadas já existente na sessão;
#   2) lista derivada gerada pelo script 22 em 02_bases_plausibilidade;
#   3) base indivíduo derivada gerada pelo script 22 em 02_bases_plausibilidade;
#   4) fallback: base indivíduo recodificada pelo script 21.
# ------------------------------------------------------------

if (exists("bases_plausibilidade_derivadas")) {
  
  bases_derivadas_idade <- bases_plausibilidade_derivadas
  individuo_idade <- bases_derivadas_idade$individuo
  fonte_individuo_idade <- "objeto_em_memoria:bases_plausibilidade_derivadas"
  
} else {
  
  # 1) Preferir a lista de bases derivadas gerada pelo script 22.
  arquivo_bases_derivadas <- file.path(
    pasta_variaveis_derivadas,
    paste0("bases_plausibilidade_derivadas_lista_", id_execucao_plausibilidade, ".rds")
  )
  
  if (!file.exists(arquivo_bases_derivadas)) {
    arquivo_bases_derivadas <- obter_arquivo_mais_recente_local(
      pasta_variaveis_derivadas,
      "^bases_plausibilidade_derivadas_lista_.*\\.rds$"
    )
  }
  
  if (!is.na(arquivo_bases_derivadas) && file.exists(arquivo_bases_derivadas)) {
    bases_derivadas_idade <- readRDS(arquivo_bases_derivadas)
    individuo_idade <- bases_derivadas_idade$individuo
    fonte_individuo_idade <- arquivo_bases_derivadas
    
  } else {
    
    # 2) Se a lista não existir, buscar a base indivíduo derivada gerada pelo script 22.
    arquivo_individuo <- file.path(
      pasta_variaveis_derivadas,
      paste0("base_individuo_derivada_plausibilidade_", id_execucao_plausibilidade, ".rds")
    )
    
    if (!file.exists(arquivo_individuo)) {
      arquivo_individuo <- obter_arquivo_mais_recente_local(
        pasta_variaveis_derivadas,
        "^base_individuo_derivada_plausibilidade_.*\\.rds$"
      )
    }
    
    if (!is.na(arquivo_individuo) && file.exists(arquivo_individuo)) {
      individuo_idade <- readRDS(arquivo_individuo)
      bases_derivadas_idade <- list(individuo = individuo_idade, individuo_contexto = individuo_idade)
      fonte_individuo_idade <- arquivo_individuo
      
    } else {
      
      # 3) Fallback controlado: base recodificada pelo script 21.
      #    Este fallback permite executar o 22b mesmo que o script 22 ainda não tenha
      #    gravado a lista derivada, mas deve ser usado apenas quando necessário.
      arquivo_individuo_recodificado <- file.path(
        pasta_bases_recodificadas_plausibilidade,
        "individuo_validacao_recodificada_plausibilidade.rds"
      )
      
      if (is.na(arquivo_individuo_recodificado) || !file.exists(arquivo_individuo_recodificado)) {
        stop(
          "Base de indivíduo não encontrada. Execute antes o script 22_criar_variaveis_derivadas_plausibilidade.R ",
          "ou confirme a existência da base recodificada em: ",
          arquivo_individuo_recodificado,
          call. = FALSE
        )
      }
      
      individuo_idade <- readRDS(arquivo_individuo_recodificado)
      bases_derivadas_idade <- list(individuo = individuo_idade, individuo_contexto = individuo_idade)
      fonte_individuo_idade <- arquivo_individuo_recodificado
    }
  }
}

individuo_idade <- as.data.frame(individuo_idade, stringsAsFactors = FALSE)

if (nrow(individuo_idade) == 0) {
  stop("A base de indivíduos está vazia. Não há registros para criar o indicador de idade presumida.")
}

# ------------------------------------------------------------
# 5. Criar indicadores de origem da idade
# ------------------------------------------------------------

idade_meses <- get_num_local(individuo_idade, "IND0081")
idade_anos_declarada <- get_num_local(individuo_idade, "IND0082")

# Preferir a idade por data já calculada no script 22, se existir.
# Caso contrário, recalcular aqui a partir dos componentes da data de nascimento.
if ("IDADE_POR_DATA_PLAUSIBILIDADE" %in% names(individuo_idade)) {
  idade_por_data <- get_num_local(individuo_idade, "IDADE_POR_DATA_PLAUSIBILIDADE")
} else {
  data_nasc_plaus <- criar_data_nascimento_plausibilidade_local(individuo_idade)
  idade_por_data <- idade_em_anos_local(data_nasc_plaus, data_referencia_idade)
  individuo_idade$DATA_NASCIMENTO_PLAUSIBILIDADE <- as.character(data_nasc_plaus)
  individuo_idade$IDADE_POR_DATA_PLAUSIBILIDADE <- idade_por_data
}

# Código de origem substantiva da idade:
# 1 = data de nascimento
# 2 = idade declarada em anos
# 3 = idade declarada em meses
# 9 = idade não determinada
origem_idade_codigo <- rep(9L, nrow(individuo_idade))
origem_idade_rotulo <- rep("Idade não determinada", nrow(individuo_idade))
origem_idade_curta <- rep("IDADE_NAO_DETERMINADA", nrow(individuo_idade))

idx_data <- !is.na(idade_por_data)
origem_idade_codigo[idx_data] <- 1L
origem_idade_rotulo[idx_data] <- "Data de nascimento"
origem_idade_curta[idx_data] <- "DATA_NASCIMENTO"

idx_anos <- !idx_data & !is.na(idade_anos_declarada)
origem_idade_codigo[idx_anos] <- 2L
origem_idade_rotulo[idx_anos] <- "Idade declarada em anos"
origem_idade_curta[idx_anos] <- "IDADE_DECLARADA_ANOS"

idx_meses <- !idx_data & is.na(idade_anos_declarada) & !is.na(idade_meses) & idade_meses >= 0 & idade_meses <= 11
origem_idade_codigo[idx_meses] <- 3L
origem_idade_rotulo[idx_meses] <- "Idade declarada em meses"
origem_idade_curta[idx_meses] <- "IDADE_DECLARADA_MESES"

# Indicadores finais.
individuo_idade$TIPO_OBTENCAO_IDADE_PLAUSIBILIDADE <- origem_idade_codigo
individuo_idade$TIPO_OBTENCAO_IDADE_PLAUSIBILIDADE_ROTULO <- origem_idade_rotulo
individuo_idade$ORIGEM_IDADE_PLAUSIBILIDADE <- origem_idade_curta
individuo_idade$INDICADOR_IDADE_OBTIDA_POR <- origem_idade_rotulo

# Indicador binário de idade presumida/declarada.
# Considera idade presumida quando a idade não veio da data de nascimento,
# mas sim de IND0082 ou IND0081.
individuo_idade$FLAG_IDADE_PRESUMIDA_PLAUSIBILIDADE <- ifelse(origem_idade_codigo %in% c(2L, 3L), 1L, 0L)
individuo_idade$FLAG_IDADE_OBTIDA_POR_DATA_NASCIMENTO <- ifelse(origem_idade_codigo == 1L, 1L, 0L)
individuo_idade$FLAG_IDADE_DECLARADA_EM_ANOS <- ifelse(origem_idade_codigo == 2L, 1L, 0L)
individuo_idade$FLAG_IDADE_DECLARADA_EM_MESES <- ifelse(origem_idade_codigo == 3L, 1L, 0L)
individuo_idade$FLAG_IDADE_NAO_DETERMINADA_ORIGEM <- ifelse(origem_idade_codigo == 9L, 1L, 0L)


# ------------------------------------------------------------
# 6. Atualizar lista de bases derivadas
# ------------------------------------------------------------

bases_derivadas_idade$individuo <- individuo_idade
bases_derivadas_idade$individuo_contexto <- individuo_idade

# Atualiza também o objeto global, para que os scripts seguintes possam usar
# a base já atualizada se forem executados na mesma sessão.
bases_plausibilidade_derivadas <- bases_derivadas_idade
individuo_derivado <- individuo_idade


# ------------------------------------------------------------
# 7. Resumos
# ------------------------------------------------------------

resumo_origem_idade <- individuo_idade %>%
  count(
    TIPO_OBTENCAO_IDADE_PLAUSIBILIDADE,
    INDICADOR_IDADE_OBTIDA_POR,
    ORIGEM_IDADE_PLAUSIBILIDADE,
    name = "registros"
  ) %>%
  mutate(
    percentual = round(100 * registros / sum(registros), 2)
  ) %>%
  arrange(TIPO_OBTENCAO_IDADE_PLAUSIBILIDADE)

resumo_idade_presumida <- data.frame(
  indicador = c(
    "total_individuos",
    "idade_obtida_por_data_nascimento",
    "idade_presumida_total",
    "idade_presumida_em_anos",
    "idade_presumida_em_meses",
    "idade_nao_determinada"
  ),
  valor = c(
    nrow(individuo_idade),
    sum(individuo_idade$FLAG_IDADE_OBTIDA_POR_DATA_NASCIMENTO == 1, na.rm = TRUE),
    sum(individuo_idade$FLAG_IDADE_PRESUMIDA_PLAUSIBILIDADE == 1, na.rm = TRUE),
    sum(individuo_idade$FLAG_IDADE_DECLARADA_EM_ANOS == 1, na.rm = TRUE),
    sum(individuo_idade$FLAG_IDADE_DECLARADA_EM_MESES == 1, na.rm = TRUE),
    sum(individuo_idade$FLAG_IDADE_NAO_DETERMINADA_ORIGEM == 1, na.rm = TRUE)
  ),
  stringsAsFactors = FALSE
) %>%
  mutate(
    percentual = round(100 * valor / nrow(individuo_idade), 2)
  )

# Resumo territorial, se houver COD_REGIAO.
if ("COD_REGIAO" %in% names(individuo_idade)) {
  resumo_origem_idade_regiao <- individuo_idade %>%
    group_by(COD_REGIAO, INDICADOR_IDADE_OBTIDA_POR) %>%
    summarise(registros = n(), .groups = "drop") %>%
    group_by(COD_REGIAO) %>%
    mutate(percentual = round(100 * registros / sum(registros), 2)) %>%
    ungroup() %>%
    arrange(COD_REGIAO, INDICADOR_IDADE_OBTIDA_POR)
} else {
  resumo_origem_idade_regiao <- data.frame(
    COD_REGIAO = character(),
    INDICADOR_IDADE_OBTIDA_POR = character(),
    registros = integer(),
    percentual = numeric(),
    stringsAsFactors = FALSE
  )
}


# ------------------------------------------------------------
# 8. Salvar saídas
# ------------------------------------------------------------

arquivo_individuo_idade <- criar_nome_arquivo_local(
  pasta_variaveis_derivadas,
  "base_individuo_derivada_com_indicador_idade_presumida",
  "rds"
)

arquivo_bases_derivadas_idade <- criar_nome_arquivo_local(
  pasta_variaveis_derivadas,
  "bases_plausibilidade_derivadas_com_indicador_idade_presumida_lista",
  "rds"
)

arquivo_resumo_origem_idade <- criar_nome_arquivo_local(
  pasta_variaveis_derivadas,
  "resumo_origem_idade_plausibilidade",
  "csv"
)

arquivo_resumo_idade_presumida <- criar_nome_arquivo_local(
  pasta_variaveis_derivadas,
  "resumo_idade_presumida_plausibilidade",
  "csv"
)

arquivo_resumo_origem_idade_regiao <- criar_nome_arquivo_local(
  pasta_variaveis_derivadas,
  "resumo_origem_idade_por_regiao_plausibilidade",
  "csv"
)

arquivo_html_idade_presumida <- criar_nome_arquivo_local(
  pasta_relatorios_plausibilidade,
  "relatorio_indicador_idade_presumida_plausibilidade",
  "html"
)

salvar_rds_seguro_local(individuo_idade, arquivo_individuo_idade)
salvar_rds_seguro_local(bases_derivadas_idade, arquivo_bases_derivadas_idade)
salvar_csv_seguro_local(resumo_origem_idade, arquivo_resumo_origem_idade)
salvar_csv_seguro_local(resumo_idade_presumida, arquivo_resumo_idade_presumida)
salvar_csv_seguro_local(resumo_origem_idade_regiao, arquivo_resumo_origem_idade_regiao)


# ------------------------------------------------------------
# 9. Relatório HTML
# ------------------------------------------------------------

total_individuos <- nrow(individuo_idade)
total_data <- sum(individuo_idade$FLAG_IDADE_OBTIDA_POR_DATA_NASCIMENTO == 1, na.rm = TRUE)
total_presumida <- sum(individuo_idade$FLAG_IDADE_PRESUMIDA_PLAUSIBILIDADE == 1, na.rm = TRUE)
total_anos <- sum(individuo_idade$FLAG_IDADE_DECLARADA_EM_ANOS == 1, na.rm = TRUE)
total_meses <- sum(individuo_idade$FLAG_IDADE_DECLARADA_EM_MESES == 1, na.rm = TRUE)
total_nao_determinada <- sum(individuo_idade$FLAG_IDADE_NAO_DETERMINADA_ORIGEM == 1, na.rm = TRUE)

html_idade_presumida <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Indicador de Idade Presumida - RGPH4</title>
", estilo_html_plausibilidade, "
</head>
<body>

<h1>Indicador de Origem da Idade / Idade Presumida - RGPH4</h1>
<p class='subtitulo'>Execução: ", escapar_html_local(as.character(data_hora_execucao_plausibilidade)), " | ID: ", escapar_html_local(id_execucao_plausibilidade), "</p>

<div class='cards'>
  <div class='card'><div class='numero'>", total_individuos, "</div><div class='rotulo'>Indivíduos analisados</div></div>
  <div class='card ok'><div class='numero'>", total_data, "</div><div class='rotulo'>Idade por data de nascimento</div></div>
  <div class='card alerta'><div class='numero'>", total_presumida, "</div><div class='rotulo'>Idade presumida/declarada</div></div>
  <div class='card'><div class='numero'>", total_anos, "</div><div class='rotulo'>Idade declarada em anos</div></div>
  <div class='card'><div class='numero'>", total_meses, "</div><div class='rotulo'>Idade declarada em meses</div></div>
  <div class='card problema'><div class='numero'>", total_nao_determinada, "</div><div class='rotulo'>Idade não determinada</div></div>
</div>

<div class='nota'>
Este relatório cria o indicador de origem da idade. A variável principal para uso em relatórios e no dashboard é <b>INDICADOR_IDADE_OBTIDA_POR</b>. O indicador binário <b>FLAG_IDADE_PRESUMIDA_PLAUSIBILIDADE</b> recebe valor 1 quando a idade foi obtida por idade declarada em anos ou meses, e valor 0 quando foi obtida por data de nascimento ou não foi determinada.
</div>

<h2>Resumo por origem da idade</h2>
<table>
  <tr><th>Código</th><th>Origem da idade</th><th>Origem curta</th><th>Registros</th><th>%</th></tr>
  ", gerar_linhas_tabela_html_local(
    resumo_origem_idade,
    c("TIPO_OBTENCAO_IDADE_PLAUSIBILIDADE", "INDICADOR_IDADE_OBTIDA_POR", "ORIGEM_IDADE_PLAUSIBILIDADE", "registros", "percentual"),
    "Nenhum registro de origem da idade."
  ), "
</table>

<h2>Resumo dos indicadores binários</h2>
<table>
  <tr><th>Indicador</th><th>Valor</th><th>%</th></tr>
  ", gerar_linhas_tabela_html_local(
    resumo_idade_presumida,
    c("indicador", "valor", "percentual"),
    "Nenhum indicador calculado."
  ), "
</table>

<h2>Resumo por região</h2>
<table>
  <tr><th>Região</th><th>Origem da idade</th><th>Registros</th><th>% na região</th></tr>
  ", gerar_linhas_tabela_html_local(
    resumo_origem_idade_regiao,
    c("COD_REGIAO", "INDICADOR_IDADE_OBTIDA_POR", "registros", "percentual"),
    "Nenhum resumo por região disponível."
  ), "
</table>

<h2>Arquivos gerados</h2>
<table>
  <tr><th>Produto</th><th>Arquivo</th></tr>
  <tr><td>Fonte da base indivíduo</td><td>", escapar_html_local(fonte_individuo_idade), "</td></tr>
  <tr><td>Base indivíduo com indicador RDS</td><td>", escapar_html_local(arquivo_individuo_idade), "</td></tr>
  <tr><td>Lista de bases derivadas com indicador RDS</td><td>", escapar_html_local(arquivo_bases_derivadas_idade), "</td></tr>
  <tr><td>Resumo origem idade CSV</td><td>", escapar_html_local(arquivo_resumo_origem_idade), "</td></tr>
  <tr><td>Resumo idade presumida CSV</td><td>", escapar_html_local(arquivo_resumo_idade_presumida), "</td></tr>
  <tr><td>Resumo por região CSV</td><td>", escapar_html_local(arquivo_resumo_origem_idade_regiao), "</td></tr>
  <tr><td>Relatório HTML</td><td>", escapar_html_local(arquivo_html_idade_presumida), "</td></tr>
</table>

<p class='rodape'>
Relatório gerado pela rotina 22b_criar_indicador_idade_presumida.R.
</p>

</body>
</html>"
)

writeLines(html_idade_presumida, arquivo_html_idade_presumida, useBytes = TRUE)


# ------------------------------------------------------------
# 10. Mensagem final
# ------------------------------------------------------------

if (isTRUE(opcoes_plausibilidade$mostrar_mensagens_console)) {
  cat("============================================================\n")
  cat("Indicador de idade presumida/origem da idade criado com sucesso\n")
  cat("ID da execução:", id_execucao_plausibilidade, "\n")
  cat("Total de indivíduos:", total_individuos, "\n")
  cat("Idade por data de nascimento:", total_data, "\n")
  cat("Idade presumida/declarada:", total_presumida, "\n")
  cat("  - em anos:", total_anos, "\n")
  cat("  - em meses:", total_meses, "\n")
  cat("Idade não determinada:", total_nao_determinada, "\n")
  cat("Base RDS:", arquivo_individuo_idade, "\n")
  cat("Resumo CSV:", arquivo_resumo_idade_presumida, "\n")
  cat("Relatório HTML:", arquivo_html_idade_presumida, "\n")
  cat("============================================================\n")
}
