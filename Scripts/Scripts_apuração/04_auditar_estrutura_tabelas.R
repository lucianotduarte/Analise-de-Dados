# ============================================================
# 04_auditar_estrutura_tabelas.R
# RGPH4 - Auditoria estrutural das tabelas lidas
# ============================================================
# Este script verifica se as bases CSV lidas têm uma estrutura mínima
# compatível com a rotina de validação diária.
#
# Deve ser executado depois de:
#   01_configuracao.R
#   02_ler_dicionario.R
#   03_ler_dados_brutos.R
#
# IMPORTANTE:
# - Este script ainda NÃO aplica regras do questionário.
# - Ele apenas verifica problemas estruturais das tabelas.
# - Campos vazios continuam preservados como vieram do servidor.
# - A interpretação de vazio como erro, salto legítimo ou não resposta
#   será feita somente nos scripts de validação por módulo.
#
# Objetos principais criados:
#   auditoria_estrutura_tabelas
#   auditoria_colunas_chave
#   auditoria_variaveis_ausentes
#   auditoria_variaveis_extras
#   auditoria_duplicidade_colunas
#   auditoria_campos_operacionais
#   auditoria_nomes_suspeitos
#   falhas_estrutura_tabelas
#   auditoria_resumo_estrutura
#
# Regra de saída:
# - As pastas são fixas: resumos, falhas e relatorios.
# - O identificador da execução, id_execucao, entra no nome dos
#   arquivos para evitar sobrescrever resultados anteriores.
# - O script gera saídas em CSV e também relatório HTML.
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

if (!exists("bases")) {
  stop("Objeto 'bases' não existe. Execute antes o script 03_ler_dados_brutos.R.")
}

if (!exists("modulos_esperados")) {
  stop("Objeto 'modulos_esperados' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("campos_identificacao")) {
  stop("Objeto 'campos_identificacao' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("pasta_resumos")) {
  stop("Objeto 'pasta_resumos' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("pasta_falhas")) {
  stop("Objeto 'pasta_falhas' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("pasta_relatorios")) {
  stop("Objeto 'pasta_relatorios' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("id_execucao")) {
  stop("Objeto 'id_execucao' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("data_hora_execucao")) {
  data_hora_execucao <- Sys.time()
}

if (!exists("campo_vazio")) {
  campo_vazio <- function(x) {
    is.na(x) | trimws(as.character(x)) == ""
  }
}

for (p in c(pasta_resumos, pasta_falhas, pasta_relatorios)) {
  if (!dir.exists(p)) {
    dir.create(p, recursive = TRUE, showWarnings = FALSE)
  }
}


# ------------------------------------------------------------
# 3. Criar objeto para registrar problemas estruturais
# ------------------------------------------------------------

falhas_estrutura_tabelas <- data.frame(
  modulo = character(),
  tipo_problema = character(),
  variavel = character(),
  detalhe = character(),
  gravidade = character(),
  stringsAsFactors = FALSE
)

registrar_falha_estrutura <- function(modulo, tipo_problema, variavel, detalhe, gravidade = "Alta") {
  
  nova <- data.frame(
    modulo = modulo,
    tipo_problema = tipo_problema,
    variavel = variavel,
    detalhe = detalhe,
    gravidade = gravidade,
    stringsAsFactors = FALSE
  )
  
  falhas_estrutura_tabelas <<- bind_rows(falhas_estrutura_tabelas, nova)
}


# ------------------------------------------------------------
# 4. Auditoria geral das tabelas lidas
# ------------------------------------------------------------

auditoria_estrutura_tabelas <- data.frame()

for (modulo in modulos_esperados) {
  
  existe_objeto <- modulo %in% names(bases)
  
  if (existe_objeto) {
    base_temp <- bases[[modulo]]
    qtd_linhas <- nrow(base_temp)
    qtd_colunas <- ncol(base_temp)
  } else {
    base_temp <- data.frame()
    qtd_linhas <- 0
    qtd_colunas <- 0
  }
  
  auditoria_estrutura_tabelas <- bind_rows(
    auditoria_estrutura_tabelas,
    data.frame(
      modulo = modulo,
      existe_na_lista_bases = existe_objeto,
      qtd_linhas = qtd_linhas,
      qtd_colunas = qtd_colunas,
      tabela_vazia = qtd_linhas == 0,
      sem_colunas = qtd_colunas == 0,
      stringsAsFactors = FALSE
    )
  )
  
  if (!existe_objeto) {
    registrar_falha_estrutura(
      modulo,
      "Tabela não encontrada no objeto bases",
      "",
      paste0("O módulo ", modulo, " não existe na lista de bases carregadas."),
      "Crítica"
    )
  }
  
  if (existe_objeto && qtd_colunas == 0) {
    registrar_falha_estrutura(
      modulo,
      "Tabela sem colunas",
      "",
      paste0("A tabela ", modulo, " foi criada, mas não possui colunas."),
      "Crítica"
    )
  }
  
  if (existe_objeto && qtd_linhas == 0) {
    registrar_falha_estrutura(
      modulo,
      "Tabela vazia",
      "",
      paste0("A tabela ", modulo, " foi lida, mas não possui registros."),
      "Alerta"
    )
  }
}


# ------------------------------------------------------------
# 5. Auditoria de colunas duplicadas
# ------------------------------------------------------------
# Após a padronização dos nomes para maiúsculas, não deve haver colunas duplicadas.

auditoria_duplicidade_colunas <- data.frame(
  modulo = character(),
  variavel = character(),
  tipo_alerta = character(),
  stringsAsFactors = FALSE
)

for (modulo in names(bases)) {
  
  base_temp <- bases[[modulo]]
  
  if (ncol(base_temp) > 0) {
    nomes_colunas <- names(base_temp)
    colunas_duplicadas <- nomes_colunas[duplicated(nomes_colunas)]
    
    if (length(colunas_duplicadas) > 0) {
      temp <- data.frame(
        modulo = modulo,
        variavel = unique(colunas_duplicadas),
        tipo_alerta = "Coluna duplicada na base após padronização dos nomes",
        stringsAsFactors = FALSE
      )
      
      auditoria_duplicidade_colunas <- bind_rows(auditoria_duplicidade_colunas, temp)
      
      for (v in unique(colunas_duplicadas)) {
        registrar_falha_estrutura(
          modulo,
          "Coluna duplicada",
          v,
          paste0("A variável ", v, " aparece mais de uma vez na tabela ", modulo, "."),
          "Crítica"
        )
      }
    }
  }
}


# ------------------------------------------------------------
# 6. Auditoria de campos de identificação por módulo
# ------------------------------------------------------------
# Verifica se as variáveis-chave esperadas existem em cada tabela.
# Esta etapa não avalia se estão vazias; apenas se as colunas existem.

auditoria_colunas_chave <- data.frame()

for (modulo in names(campos_identificacao)) {
  
  if (modulo %in% names(bases)) {
    base_temp <- bases[[modulo]]
    vars_observadas <- names(base_temp)
  } else {
    vars_observadas <- character(0)
  }
  
  vars_chave <- campos_identificacao[[modulo]]
  
  for (v in vars_chave) {
    
    existe_coluna <- v %in% vars_observadas
    
    auditoria_colunas_chave <- bind_rows(
      auditoria_colunas_chave,
      data.frame(
        modulo = modulo,
        variavel = v,
        existe_na_base = existe_coluna,
        stringsAsFactors = FALSE
      )
    )
    
    if (!existe_coluna) {
      registrar_falha_estrutura(
        modulo,
        "Variável-chave ausente",
        v,
        paste0("A variável-chave ", v, " não foi encontrada na tabela ", modulo, "."),
        "Crítica"
      )
    }
  }
}


# ------------------------------------------------------------
# 7. Auditoria das variáveis esperadas pelo dicionário
# ------------------------------------------------------------
# Usa os relatórios criados no script 03, se existirem.
# Caso contrário, cria data.frames vazios.

if (exists("relatorio_variaveis_ausentes")) {
  auditoria_variaveis_ausentes <- relatorio_variaveis_ausentes
} else {
  auditoria_variaveis_ausentes <- data.frame(
    modulo = character(),
    variavel = character(),
    tipo_alerta = character(),
    stringsAsFactors = FALSE
  )
}

if (exists("relatorio_variaveis_extras")) {
  auditoria_variaveis_extras <- relatorio_variaveis_extras
} else {
  auditoria_variaveis_extras <- data.frame(
    modulo = character(),
    variavel = character(),
    tipo_alerta = character(),
    stringsAsFactors = FALSE
  )
}

# Registrar variáveis ausentes como falha estrutural.
if (nrow(auditoria_variaveis_ausentes) > 0) {
  for (i in seq_len(nrow(auditoria_variaveis_ausentes))) {
    registrar_falha_estrutura(
      auditoria_variaveis_ausentes$modulo[i],
      "Variável do dicionário ausente na base",
      auditoria_variaveis_ausentes$variavel[i],
      "Variável prevista no dicionário, mas não encontrada no CSV correspondente.",
      "Alta"
    )
  }
}

# Variáveis extras não são erro crítico, pois podem ser variáveis técnicas do servidor.
# Serão registradas como alerta.
if (nrow(auditoria_variaveis_extras) > 0) {
  for (i in seq_len(nrow(auditoria_variaveis_extras))) {
    registrar_falha_estrutura(
      auditoria_variaveis_extras$modulo[i],
      "Variável extra na base",
      auditoria_variaveis_extras$variavel[i],
      "Variável encontrada no CSV, mas não prevista no dicionário do módulo. Pode ser variável técnica do servidor.",
      "Alerta"
    )
  }
}


# ------------------------------------------------------------
# 8. Auditoria de campos operacionais
# ------------------------------------------------------------
# Verifica se existe pelo menos algum campo operacional que permita
# análise por tablet, agente, controlador ou versão.

if (!exists("campos_operacionais")) {
  campos_operacionais <- character(0)
}

auditoria_campos_operacionais <- data.frame()

for (modulo in names(bases)) {
  
  base_temp <- bases[[modulo]]
  vars_observadas <- names(base_temp)
  
  campos_encontrados <- intersect(campos_operacionais, vars_observadas)
  
  auditoria_campos_operacionais <- bind_rows(
    auditoria_campos_operacionais,
    data.frame(
      modulo = modulo,
      campos_operacionais_encontrados = paste(campos_encontrados, collapse = "; "),
      qtd_campos_operacionais = length(campos_encontrados),
      stringsAsFactors = FALSE
    )
  )
  
  if (length(campos_encontrados) == 0) {
    registrar_falha_estrutura(
      modulo,
      "Sem campos operacionais identificados",
      "",
      "Não foram encontrados campos operacionais conhecidos para análise por tablet/agente/versão nesta tabela.",
      "Média"
    )
  }
}


# ------------------------------------------------------------
# 9. Auditoria de nomes de colunas com espaços ou caracteres suspeitos
# ------------------------------------------------------------
# Depois da padronização, idealmente os nomes não devem ter espaços.

auditoria_nomes_suspeitos <- data.frame(
  modulo = character(),
  variavel = character(),
  tipo_alerta = character(),
  stringsAsFactors = FALSE
)

for (modulo in names(bases)) {
  
  base_temp <- bases[[modulo]]
  vars_observadas <- names(base_temp)
  
  vars_suspeitas <- vars_observadas[
    grepl("\\s", vars_observadas) |
      grepl("[^A-Z0-9_ÇÁÉÍÓÚÀÈÌÒÙÂÊÎÔÛÃÕ]", vars_observadas)
  ]
  
  if (length(vars_suspeitas) > 0) {
    temp <- data.frame(
      modulo = modulo,
      variavel = vars_suspeitas,
      tipo_alerta = "Nome de coluna com espaço ou caractere suspeito",
      stringsAsFactors = FALSE
    )
    
    auditoria_nomes_suspeitos <- bind_rows(auditoria_nomes_suspeitos, temp)
    
    for (v in vars_suspeitas) {
      registrar_falha_estrutura(
        modulo,
        "Nome de coluna suspeito",
        v,
        "Nome da coluna contém espaço ou caractere não esperado.",
        "Média"
      )
    }
  }
}


# ------------------------------------------------------------
# 10. Consolidar resumo da auditoria estrutural
# ------------------------------------------------------------

auditoria_resumo_estrutura <- falhas_estrutura_tabelas %>%
  group_by(modulo, tipo_problema, gravidade) %>%
  summarise(ocorrencias = n(), .groups = "drop") %>%
  arrange(modulo, gravidade, desc(ocorrencias))

if (nrow(auditoria_resumo_estrutura) == 0) {
  auditoria_resumo_estrutura <- data.frame(
    modulo = character(),
    tipo_problema = character(),
    gravidade = character(),
    ocorrencias = integer(),
    stringsAsFactors = FALSE
  )
}

# Resumo por gravidade
resumo_por_gravidade <- falhas_estrutura_tabelas %>%
  group_by(gravidade) %>%
  summarise(ocorrencias = n(), .groups = "drop") %>%
  arrange(desc(ocorrencias))

if (nrow(resumo_por_gravidade) == 0) {
  resumo_por_gravidade <- data.frame(
    gravidade = character(),
    ocorrencias = integer(),
    stringsAsFactors = FALSE
  )
}


# ------------------------------------------------------------
# 11. Salvar saídas da auditoria estrutural em CSV
# ------------------------------------------------------------
# Todos os arquivos recebem id_execucao no nome para evitar sobrescrita.

arquivo_auditoria_estrutura_tabelas <- file.path(
  pasta_resumos,
  paste0("auditoria_estrutura_tabelas_", id_execucao, ".csv")
)

arquivo_auditoria_colunas_chave <- file.path(
  pasta_resumos,
  paste0("auditoria_colunas_chave_", id_execucao, ".csv")
)

arquivo_auditoria_duplicidade_colunas <- file.path(
  pasta_resumos,
  paste0("auditoria_duplicidade_colunas_", id_execucao, ".csv")
)

arquivo_auditoria_campos_operacionais <- file.path(
  pasta_resumos,
  paste0("auditoria_campos_operacionais_", id_execucao, ".csv")
)

arquivo_auditoria_nomes_suspeitos <- file.path(
  pasta_resumos,
  paste0("auditoria_nomes_suspeitos_", id_execucao, ".csv")
)

arquivo_falhas_estrutura <- file.path(
  pasta_falhas,
  paste0("falhas_estrutura_tabelas_", id_execucao, ".csv")
)

arquivo_resumo_estrutura <- file.path(
  pasta_resumos,
  paste0("resumo_auditoria_estrutura_", id_execucao, ".csv")
)

arquivo_html_estrutura <- file.path(
  pasta_relatorios,
  paste0("relatorio_auditoria_estrutura_tabelas_", id_execucao, ".html")
)

write_csv2(auditoria_estrutura_tabelas, arquivo_auditoria_estrutura_tabelas)
write_csv2(auditoria_colunas_chave, arquivo_auditoria_colunas_chave)
write_csv2(auditoria_duplicidade_colunas, arquivo_auditoria_duplicidade_colunas)
write_csv2(auditoria_campos_operacionais, arquivo_auditoria_campos_operacionais)
write_csv2(auditoria_nomes_suspeitos, arquivo_auditoria_nomes_suspeitos)
write_csv2(falhas_estrutura_tabelas, arquivo_falhas_estrutura)
write_csv2(auditoria_resumo_estrutura, arquivo_resumo_estrutura)


# ------------------------------------------------------------
# 12. Gerar relatório HTML da auditoria estrutural
# ------------------------------------------------------------
# O HTML facilita o acompanhamento visual pela sala de veille.
# Os CSVs continuam sendo salvos para processamento e consolidação.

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
  if (nrow(df) == 0) {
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

# Indicadores para cartões
qtd_tabelas_esperadas <- length(modulos_esperados)
qtd_tabelas_lidas <- sum(auditoria_estrutura_tabelas$existe_na_lista_bases, na.rm = TRUE)
qtd_tabelas_vazias <- sum(auditoria_estrutura_tabelas$tabela_vazia, na.rm = TRUE)
qtd_problemas_estrutura <- nrow(falhas_estrutura_tabelas)
qtd_problemas_criticos <- sum(falhas_estrutura_tabelas$gravidade == "Crítica", na.rm = TRUE)
qtd_variaveis_chave_ausentes <- sum(auditoria_colunas_chave$existe_na_base == FALSE, na.rm = TRUE)

# Limites para tabelas grandes no HTML
limite_linhas_html <- 1000
falhas_estrutura_html <- head(falhas_estrutura_tabelas, limite_linhas_html)
auditoria_colunas_chave_html <- head(auditoria_colunas_chave, limite_linhas_html)
auditoria_variaveis_ausentes_html <- head(auditoria_variaveis_ausentes, limite_linhas_html)
auditoria_variaveis_extras_html <- head(auditoria_variaveis_extras, limite_linhas_html)

html_estrutura <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Auditoria Estrutural das Tabelas - RGPH4</title>
<style>
  body {
    font-family: Arial, Helvetica, sans-serif;
    margin: 28px;
    background-color: #f5f7fb;
    color: #222;
  }
  h1 {
    color: #12355b;
    margin-bottom: 4px;
  }
  h2 {
    color: #12355b;
    margin-top: 28px;
    border-bottom: 2px solid #d8e2ef;
    padding-bottom: 6px;
  }
  .subtitulo {
    color: #555;
    margin-top: 0;
    margin-bottom: 22px;
  }
  .cards {
    display: flex;
    gap: 14px;
    flex-wrap: wrap;
    margin-bottom: 20px;
  }
  .card {
    background: white;
    border-radius: 10px;
    padding: 16px 18px;
    box-shadow: 0 2px 8px rgba(0,0,0,0.08);
    min-width: 180px;
    border-left: 6px solid #2f5f98;
  }
  .card.alerta { border-left-color: #b8860b; }
  .card.problema { border-left-color: #b00020; }
  .card.media { border-left-color: #d46b08; }
  .card .numero {
    font-size: 28px;
    font-weight: bold;
    color: #12355b;
  }
  .card .rotulo {
    font-size: 13px;
    color: #666;
    margin-top: 4px;
  }
  table {
    border-collapse: collapse;
    width: 100%;
    background: white;
    box-shadow: 0 2px 8px rgba(0,0,0,0.06);
    border-radius: 8px;
    overflow: hidden;
    margin-bottom: 24px;
  }
  th {
    background: #12355b;
    color: white;
    text-align: left;
    padding: 9px;
    font-size: 13px;
  }
  td {
    border-bottom: 1px solid #e6e9ef;
    padding: 8px;
    font-size: 12px;
    vertical-align: top;
  }
  tr:nth-child(even) td {
    background: #f9fbfe;
  }
  .sem-registros {
    text-align: center;
    padding: 18px;
    color: #237a35;
    font-weight: bold;
  }
  .nota {
    background: #fff8e5;
    border-left: 6px solid #d49b00;
    padding: 12px 14px;
    border-radius: 8px;
    margin-bottom: 20px;
    font-size: 13px;
  }
  .rodape {
    color: #666;
    font-size: 12px;
    margin-top: 30px;
  }
</style>
</head>
<body>

<h1>Auditoria Estrutural das Tabelas - RGPH4</h1>
<p class='subtitulo'>Execução: ", escapar_html(as.character(data_hora_execucao)), " | ID: ", escapar_html(id_execucao), "</p>

<div class='cards'>
  <div class='card'>
    <div class='numero'>", qtd_tabelas_esperadas, "</div>
    <div class='rotulo'>Tabelas esperadas</div>
  </div>
  <div class='card'>
    <div class='numero'>", qtd_tabelas_lidas, "</div>
    <div class='rotulo'>Tabelas lidas</div>
  </div>
  <div class='card alerta'>
    <div class='numero'>", qtd_tabelas_vazias, "</div>
    <div class='rotulo'>Tabelas vazias</div>
  </div>
  <div class='card problema'>
    <div class='numero'>", qtd_problemas_estrutura, "</div>
    <div class='rotulo'>Problemas estruturais</div>
  </div>
  <div class='card problema'>
    <div class='numero'>", qtd_problemas_criticos, "</div>
    <div class='rotulo'>Problemas críticos</div>
  </div>
  <div class='card media'>
    <div class='numero'>", qtd_variaveis_chave_ausentes, "</div>
    <div class='rotulo'>Variáveis-chave ausentes</div>
  </div>
</div>

<div class='nota'>
Esta auditoria verifica a estrutura das tabelas antes das regras de validação do questionário. Ela identifica tabelas vazias, colunas duplicadas, variáveis-chave ausentes, variáveis esperadas que não chegaram, variáveis extras e ausência de campos operacionais para monitoramento.
</div>

<h2>Estrutura geral das tabelas</h2>
<table>
  <tr>
    <th>Módulo</th>
    <th>Existe na lista de bases</th>
    <th>Linhas</th>
    <th>Colunas</th>
    <th>Tabela vazia</th>
    <th>Sem colunas</th>
  </tr>
  ", gerar_linhas_tabela(auditoria_estrutura_tabelas, c("modulo", "existe_na_lista_bases", "qtd_linhas", "qtd_colunas", "tabela_vazia", "sem_colunas")), "
</table>

<h2>Resumo dos problemas estruturais</h2>
<table>
  <tr>
    <th>Módulo</th>
    <th>Tipo de problema</th>
    <th>Gravidade</th>
    <th>Ocorrências</th>
  </tr>
  ", gerar_linhas_tabela(auditoria_resumo_estrutura, c("modulo", "tipo_problema", "gravidade", "ocorrencias"), "Nenhum problema estrutural registrado."), "
</table>

<h2>Resumo por gravidade</h2>
<table>
  <tr>
    <th>Gravidade</th>
    <th>Ocorrências</th>
  </tr>
  ", gerar_linhas_tabela(resumo_por_gravidade, c("gravidade", "ocorrencias"), "Nenhuma falha estrutural registrada."), "
</table>

<h2>Falhas estruturais detalhadas</h2>
<p class='subtitulo'>Mostrando no máximo ", limite_linhas_html, " linhas. Para a lista completa, usar o CSV detalhado.</p>
<table>
  <tr>
    <th>Módulo</th>
    <th>Tipo de problema</th>
    <th>Variável</th>
    <th>Detalhe</th>
    <th>Gravidade</th>
  </tr>
  ", gerar_linhas_tabela(falhas_estrutura_html, c("modulo", "tipo_problema", "variavel", "detalhe", "gravidade"), "Nenhuma falha estrutural detalhada."), "
</table>

<h2>Variáveis-chave esperadas</h2>
<p class='subtitulo'>Mostrando no máximo ", limite_linhas_html, " linhas.</p>
<table>
  <tr>
    <th>Módulo</th>
    <th>Variável</th>
    <th>Existe na base</th>
  </tr>
  ", gerar_linhas_tabela(auditoria_colunas_chave_html, c("modulo", "variavel", "existe_na_base")), "
</table>

<h2>Variáveis esperadas ausentes</h2>
<table>
  <tr>
    <th>Módulo</th>
    <th>Variável</th>
    <th>Tipo de alerta</th>
  </tr>
  ", gerar_linhas_tabela(auditoria_variaveis_ausentes_html, c("modulo", "variavel", "tipo_alerta"), "Nenhuma variável esperada ausente."), "
</table>

<h2>Variáveis extras encontradas</h2>
<table>
  <tr>
    <th>Módulo</th>
    <th>Variável</th>
    <th>Tipo de alerta</th>
  </tr>
  ", gerar_linhas_tabela(auditoria_variaveis_extras_html, c("modulo", "variavel", "tipo_alerta"), "Nenhuma variável extra encontrada."), "
</table>

<h2>Colunas duplicadas</h2>
<table>
  <tr>
    <th>Módulo</th>
    <th>Variável</th>
    <th>Tipo de alerta</th>
  </tr>
  ", gerar_linhas_tabela(auditoria_duplicidade_colunas, c("modulo", "variavel", "tipo_alerta"), "Nenhuma coluna duplicada encontrada."), "
</table>

<h2>Campos operacionais encontrados</h2>
<table>
  <tr>
    <th>Módulo</th>
    <th>Campos operacionais encontrados</th>
    <th>Quantidade</th>
  </tr>
  ", gerar_linhas_tabela(auditoria_campos_operacionais, c("modulo", "campos_operacionais_encontrados", "qtd_campos_operacionais")), "
</table>

<h2>Nomes de colunas suspeitos</h2>
<table>
  <tr>
    <th>Módulo</th>
    <th>Variável</th>
    <th>Tipo de alerta</th>
  </tr>
  ", gerar_linhas_tabela(auditoria_nomes_suspeitos, c("modulo", "variavel", "tipo_alerta"), "Nenhum nome de coluna suspeito encontrado."), "
</table>

<p class='rodape'>
Arquivos CSV gerados:<br>
", escapar_html(arquivo_auditoria_estrutura_tabelas), "<br>
", escapar_html(arquivo_auditoria_colunas_chave), "<br>
", escapar_html(arquivo_auditoria_duplicidade_colunas), "<br>
", escapar_html(arquivo_auditoria_campos_operacionais), "<br>
", escapar_html(arquivo_auditoria_nomes_suspeitos), "<br>
", escapar_html(arquivo_falhas_estrutura), "<br>
", escapar_html(arquivo_resumo_estrutura), "<br><br>
Relatório HTML: ", escapar_html(arquivo_html_estrutura), "
</p>

</body>
</html>"
)

writeLines(html_estrutura, arquivo_html_estrutura, useBytes = TRUE)


# ------------------------------------------------------------
# 13. Mensagem final
# ------------------------------------------------------------

if (exists("opcoes_execucao")) {
  mostrar_msg <- isTRUE(opcoes_execucao$mostrar_mensagens_console)
} else {
  mostrar_msg <- TRUE
}

if (mostrar_msg) {
  cat("============================================================\n")
  cat("Auditoria estrutural das tabelas concluída\n")
  cat("ID da execução nos arquivos:", id_execucao, "\n")
  cat("Total de problemas estruturais registrados:", nrow(falhas_estrutura_tabelas), "\n")
  cat("Resumo por tipo de problema:\n")
  print(auditoria_resumo_estrutura)
  cat("\nArquivos CSV gravados em:\n")
  cat("Falhas:", pasta_falhas, "\n")
  cat("Resumos:", pasta_resumos, "\n")
  cat("Relatório HTML:", arquivo_html_estrutura, "\n")
  cat("============================================================\n")
}
