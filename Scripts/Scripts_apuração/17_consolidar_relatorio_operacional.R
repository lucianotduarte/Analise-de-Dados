# ============================================================
# 17_consolidar_relatorio_operacional.R
# RGPH4 - Consolidação das falhas, relatório executivo e validação operacional
# ============================================================
# Este script reúne, em uma única rotina, os objetivos dos scripts:
#   17 - consolidar falhas;
#   18 - gerar relatório executivo diário;
#   19 - validar aspectos operacionais.
#
# Deve ser executado depois de:
#   01_configuracao.R
#   02_ler_dicionario.R
#   03_ler_dados_brutos.R
#   04_auditar_estrutura_tabelas.R
#   05_preparar_bases_derivadas.R
#   10_validar_edificio.R
#   11_validar_alojamento.R
#   12_validar_agregado.R
#   13_validar_listagem_no_individuo.R
#   14_validar_questionario_individuo.R
#   15_validar_agregado_emigracao.R
#   16_validar_agregado_mortalidade.R
#
# Produtos gerados:
#   - falhas_consolidadas.csv
#   - resumo_falhas_consolidadas.csv
#   - resumo_falhas_por_modulo.csv
#   - resumo_falhas_por_gravidade.csv
#   - ranking_regras_violadas.csv
#   - ranking_falhas_por_dr.csv
#   - ranking_falhas_por_operacional.csv
#   - auditoria_operacional_bases.csv
#   - relatorio_executivo_validacao_diaria.html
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

if (!exists("id_execucao")) {
  stop("Objeto 'id_execucao' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("pasta_falhas")) {
  stop("Objeto 'pasta_falhas' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("pasta_resumos")) {
  stop("Objeto 'pasta_resumos' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("pasta_relatorios")) {
  stop("Objeto 'pasta_relatorios' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("data_hora_execucao")) {
  data_hora_execucao <- Sys.time()
}

if (!exists("bases")) {
  bases <- list()
}

if (!exists("campo_vazio")) {
  campo_vazio <- function(x) {
    is.na(x) | trimws(as.character(x)) == ""
  }
}

for (p in c(pasta_falhas, pasta_resumos, pasta_relatorios)) {
  if (!dir.exists(p)) {
    dir.create(p, recursive = TRUE, showWarnings = FALSE)
  }
}


# ------------------------------------------------------------
# 3. Funções auxiliares gerais
# ------------------------------------------------------------

padronizar_colunas_falhas <- function(df, nome_objeto = "") {
  
  colunas_padrao <- c(
    "modulo", "id_registro", "COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC",
    "EDA000", "ALA000", "AFA000", "INA000", "IND0010",
    "EMA000", "MOA000",
    "variavel", "regra", "detalhe", "gravidade",
    "id_regra", "variavel_codigo", "variavel_descricao", "regra_descricao", "script"
  )
  
  if (is.null(df) || nrow(df) == 0) {
    
    df <- as.data.frame(
      setNames(
        replicate(length(colunas_padrao), character(0), simplify = FALSE),
        colunas_padrao
      ),
      stringsAsFactors = FALSE
    )
    
    df$origem_falha <- character(0)
    
    return(df)
  }
  
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  
  for (c in colunas_padrao) {
    if (!(c %in% names(df))) {
      df[[c]] <- rep("", nrow(df))
    }
  }
  
  df <- df[, colunas_padrao, drop = FALSE]
  
  for (c in names(df)) {
    df[[c]] <- as.character(df[[c]])
    df[[c]][is.na(df[[c]])] <- ""
  }
  
  df$origem_falha <- rep(as.character(nome_objeto), nrow(df))
  
  return(df)
}

ler_falha_csv_se_necessario <- function(nome_objeto, padrao_arquivo) {
  
  if (exists(nome_objeto, envir = .GlobalEnv)) {
    return(get(nome_objeto, envir = .GlobalEnv))
  }
  
  arquivos <- list.files(
    path = pasta_falhas,
    pattern = paste0(padrao_arquivo, "_\\.csv$"),
    full.names = TRUE
  )
  
  if (length(arquivos) == 0) {
    return(data.frame())
  }
  
  read_csv(arquivos[1], show_col_types = FALSE, col_types = cols(.default = col_character()))
}

normalizar_texto <- function(x) {
  x <- as.character(x)
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
  x <- toupper(x)
  x <- gsub("[^A-Z0-9_]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  return(x)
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
  
  colunas_existentes <- colunas[colunas %in% names(df)]
  
  if (length(colunas_existentes) == 0) {
    return(paste0(
      "<tr><td colspan='", length(colunas), "' class='sem-registros'>",
      mensagem_vazia,
      "</td></tr>"
    ))
  }
  
  linhas <- apply(df[, colunas_existentes, drop = FALSE], 1, function(linha) {
    celulas <- paste0("<td>", escapar_html(linha), "</td>", collapse = "")
    paste0("<tr>", celulas, "</tr>")
  })
  
  paste(linhas, collapse = "\n")
}


# ------------------------------------------------------------
# 4. Consolidar falhas dos módulos
# ------------------------------------------------------------

falhas_lista <- list(
  edificio = ler_falha_csv_se_necessario("falhas_edificio", "falhas_edificio"),
  alojamento = ler_falha_csv_se_necessario("falhas_alojamento", "falhas_alojamento"),
  agregado = ler_falha_csv_se_necessario("falhas_agregado", "falhas_agregado"),
  listagem_individuo = ler_falha_csv_se_necessario("falhas_listagem", "falhas_listagem_no_individuo"),
  questionario_individuo = ler_falha_csv_se_necessario("falhas_individuo", "falhas_questionario_individuo"),
  emigracao = ler_falha_csv_se_necessario("falhas_emigracao", "falhas_agregado_emigracao"),
  mortalidade = ler_falha_csv_se_necessario("falhas_mortalidade", "falhas_agregado_mortalidade")
)

falhas_consolidadas <- bind_rows(
  lapply(names(falhas_lista), function(nm) {
    padronizar_colunas_falhas(falhas_lista[[nm]], nm)
  })
)

if (nrow(falhas_consolidadas) == 0) {
  falhas_consolidadas <- data.frame(
    modulo = character(),
    id_registro = character(),
    COD_REGIAO = character(),
    COD_SETOR = character(),
    COD_DR = character(),
    COD_LOC = character(),
    EDA000 = character(),
    ALA000 = character(),
    AFA000 = character(),
    INA000 = character(),
    IND0010 = character(),
    EMA000 = character(),
    MOA000 = character(),
    variavel = character(),
    regra = character(),
    detalhe = character(),
    gravidade = character(),
    origem_falha = character(),
    stringsAsFactors = FALSE
  )
}

falhas_consolidadas <- falhas_consolidadas %>%
  mutate(
    id_execucao = id_execucao,
    data_hora_execucao = as.character(data_hora_execucao),
    gravidade = ifelse(campo_vazio(gravidade), "Sem classificação", gravidade),
    modulo = ifelse(campo_vazio(modulo), origem_falha, modulo)
  )


# ------------------------------------------------------------
# 5. Enriquecer falhas com campos operacionais, se existirem nas bases
# ------------------------------------------------------------

campos_operacionais_candidatos <- c(
  "TABLET", "ID_TABLET", "TABLET_ID", "DEVICE", "DEVICE_ID", "ID_DEVICE",
  "IMEI", "SERIAL", "SERIAL_NUMBER",
  "USER", "USERNAME", "UTILIZADOR", "USUARIO",
  "RECENSEADOR", "ID_RECENSEADOR", "COD_RECENSEADOR", "AGENTE", "ID_AGENTE",
  "CONTROLADOR", "ID_CONTROLADOR", "COD_CONTROLADOR",
  "SUPERVISOR", "ID_SUPERVISOR", "COD_SUPERVISOR",
  "APP_VERSION", "VERSAO_APP", "VERSAO_APK", "APK_VERSION",
  "XML_VERSION", "VERSAO_XML", "QUESTIONARIO_VERSION", "VERSAO_QUESTIONARIO",
  "DATA_SYNC", "DATA_SINCRONIZACAO", "DT_SYNC", "SYNC_DATE",
  "HORA_SYNC", "TIMESTAMP", "DATA_HORA", "CREATED_AT", "UPDATED_AT"
)

mapear_modulo_para_base <- function(origem_falha, modulo) {
  origem <- as.character(origem_falha)
  mod <- as.character(modulo)
  
  if (origem %in% c("edificio") || mod == "edificio") return("edificio")
  if (origem %in% c("alojamento") || mod == "alojamento") return("alojamento")
  if (origem %in% c("agregado") || mod == "agregado") return("agregado")
  if (origem %in% c("listagem_individuo", "questionario_individuo") || mod %in% c("individuo", "individuo_listagem")) return("individuo")
  if (origem %in% c("emigracao") || mod == "agregado_emigracao") return("agregado_emigracao")
  if (origem %in% c("mortalidade") || mod == "agregado_mortalidade") return("agregado_mortalidade")
  
  return(NA_character_)
}

falhas_consolidadas$base_origem <- mapply(
  mapear_modulo_para_base,
  falhas_consolidadas$origem_falha,
  falhas_consolidadas$modulo
)

# Criar colunas operacionais padronizadas vazias.
for (campo in campos_operacionais_candidatos) {
  if (!(campo %in% names(falhas_consolidadas))) {
    falhas_consolidadas[[campo]] <- ""
  }
}

# Enriquecer por base e id_registro, quando possível.
if (nrow(falhas_consolidadas) > 0 && length(bases) > 0) {
  
  for (base_nome in unique(na.omit(falhas_consolidadas$base_origem))) {
    
    if (!(base_nome %in% names(bases))) next
    if (nrow(bases[[base_nome]]) == 0) next
    
    base_temp <- bases[[base_nome]]
    names(base_temp) <- normalizar_texto(names(base_temp))
    
    campos_encontrados <- intersect(campos_operacionais_candidatos, names(base_temp))
    
    if (length(campos_encontrados) == 0) next
    
    idx_falhas <- which(falhas_consolidadas$base_origem == base_nome)
    linhas_base <- suppressWarnings(as.integer(falhas_consolidadas$id_registro[idx_falhas]))
    
    idx_validos <- which(!is.na(linhas_base) & linhas_base >= 1 & linhas_base <= nrow(base_temp))
    
    if (length(idx_validos) == 0) next
    
    for (campo in campos_encontrados) {
      falhas_consolidadas[[campo]][idx_falhas[idx_validos]] <- as.character(base_temp[[campo]][linhas_base[idx_validos]])
    }
  }
}


# ------------------------------------------------------------
# 6. Auditoria operacional das bases
# ------------------------------------------------------------

auditoria_operacional_bases <- data.frame()

if (length(bases) > 0) {
  
  for (nome_base in names(bases)) {
    
    base_temp <- bases[[nome_base]]
    
    if (ncol(base_temp) > 0) {
      nomes_norm <- normalizar_texto(names(base_temp))
      campos_encontrados <- intersect(campos_operacionais_candidatos, nomes_norm)
    } else {
      campos_encontrados <- character(0)
    }
    
    auditoria_operacional_bases <- bind_rows(
      auditoria_operacional_bases,
      data.frame(
        base = nome_base,
        qtd_linhas = nrow(base_temp),
        qtd_colunas = ncol(base_temp),
        campos_operacionais_encontrados = paste(campos_encontrados, collapse = "; "),
        qtd_campos_operacionais = length(campos_encontrados),
        possui_campo_tablet = any(campos_encontrados %in% c("TABLET", "ID_TABLET", "TABLET_ID", "DEVICE", "DEVICE_ID", "ID_DEVICE", "IMEI", "SERIAL", "SERIAL_NUMBER")),
        possui_campo_agente = any(campos_encontrados %in% c("RECENSEADOR", "ID_RECENSEADOR", "COD_RECENSEADOR", "AGENTE", "ID_AGENTE", "USER", "USERNAME", "UTILIZADOR", "USUARIO")),
        possui_campo_versao = any(campos_encontrados %in% c("APP_VERSION", "VERSAO_APP", "VERSAO_APK", "APK_VERSION", "XML_VERSION", "VERSAO_XML", "QUESTIONARIO_VERSION", "VERSAO_QUESTIONARIO")),
        possui_campo_sincronizacao = any(campos_encontrados %in% c("DATA_SYNC", "DATA_SINCRONIZACAO", "DT_SYNC", "SYNC_DATE", "HORA_SYNC", "TIMESTAMP", "DATA_HORA", "CREATED_AT", "UPDATED_AT")),
        stringsAsFactors = FALSE
      )
    )
  }
}

if (nrow(auditoria_operacional_bases) == 0) {
  auditoria_operacional_bases <- data.frame(
    base = character(),
    qtd_linhas = integer(),
    qtd_colunas = integer(),
    campos_operacionais_encontrados = character(),
    qtd_campos_operacionais = integer(),
    possui_campo_tablet = logical(),
    possui_campo_agente = logical(),
    possui_campo_versao = logical(),
    possui_campo_sincronizacao = logical(),
    stringsAsFactors = FALSE
  )
}

# Alertas operacionais derivados da auditoria.
alertas_operacionais <- auditoria_operacional_bases %>%
  mutate(
    alerta = case_when(
      qtd_linhas == 0 ~ "Base sem registros na execução atual",
      qtd_campos_operacionais == 0 ~ "Base sem campos operacionais identificados",
      !possui_campo_versao ~ "Base sem campo de versão do aplicativo/XML identificado",
      !possui_campo_sincronizacao ~ "Base sem campo de sincronização/data operacional identificado",
      TRUE ~ "Sem alerta operacional crítico"
    ),
    gravidade = case_when(
      qtd_linhas == 0 ~ "Alerta",
      qtd_campos_operacionais == 0 ~ "Média",
      !possui_campo_versao ~ "Média",
      !possui_campo_sincronizacao ~ "Média",
      TRUE ~ "Informativo"
    )
  )

# ============================================================
# SEÇÃO A INCORPORAR AO SCRIPT 17
# Validação de integridade hierárquica de registros
# ============================================================
# Onde inserir:
# No script 17_consolidar_relatorio_operacional.R, inserir esta seção
# logo depois da criação de falhas_lista e antes de:
#
#   falhas_consolidadas <- bind_rows(...)
#
# Depois desta seção, o objeto falhas_integridade_hierarquica será
# acrescentado à lista falhas_lista e entrará automaticamente na
# consolidação geral do script 17.
# ============================================================


# ------------------------------------------------------------
# 4.1 Validação de integridade hierárquica completa
# ------------------------------------------------------------
# Objetivo:
# Verificar se os registros filhos possuem registros pais correspondentes
# e se as chaves herdadas da hierarquia estão consistentes.
#
# Hierarquia esperada:
#   edifício -> alojamento -> agregado -> indivíduo
#                                    -> emigrante
#                                    -> óbito
#
# Verificações principais:
#   1. alojamento sem edifício pai;
#   2. agregado sem alojamento pai;
#   3. indivíduo sem agregado pai;
#   4. emigrante sem agregado pai;
#   5. óbito sem agregado pai;
#   6. campos herdados divergentes entre filho e pai;
#   7. agregado sem nenhum indivíduo associado.
# ------------------------------------------------------------

obter_base_integridade <- function(nome_base) {
   
   if (exists(nome_base, envir = .GlobalEnv)) {
      return(get(nome_base, envir = .GlobalEnv))
   }
   
   if (exists("bases", envir = .GlobalEnv)) {
      bases_temp <- get("bases", envir = .GlobalEnv)
      if (nome_base %in% names(bases_temp)) {
         return(bases_temp[[nome_base]])
      }
   }
   
   return(data.frame())
}

pegar_coluna_integridade <- function(df, coluna, ids) {
   if (coluna %in% names(df)) {
      return(as.character(df[[coluna]][ids]))
   } else {
      return(rep("", length(ids)))
   }
}

falhas_integridade_hierarquica <- data.frame(
   modulo = character(),
   id_registro = character(),
   COD_REGIAO = character(),
   COD_SETOR = character(),
   COD_DR = character(),
   COD_LOC = character(),
   EDA000 = character(),
   ALA000 = character(),
   AFA000 = character(),
   INA000 = character(),
   IND0010 = character(),
   EMA000 = character(),
   MOA000 = character(),
   variavel = character(),
   regra = character(),
   detalhe = character(),
   gravidade = character(),
   stringsAsFactors = FALSE
)

adicionar_falha_integridade <- function(df, ids, modulo_base, variavel, regra, detalhe, gravidade = "Crítica") {
   
   ids <- ids[!is.na(ids)]
   
   if (length(ids) == 0) {
      return(NULL)
   }
   
   novas <- data.frame(
      modulo = "integridade_hierarquica",
      id_registro = as.character(ids),
      COD_REGIAO = pegar_coluna_integridade(df, "COD_REGIAO", ids),
      COD_SETOR = pegar_coluna_integridade(df, "COD_SETOR", ids),
      COD_DR = pegar_coluna_integridade(df, "COD_DR", ids),
      COD_LOC = pegar_coluna_integridade(df, "COD_LOC", ids),
      EDA000 = pegar_coluna_integridade(df, "EDA000", ids),
      ALA000 = pegar_coluna_integridade(df, "ALA000", ids),
      AFA000 = pegar_coluna_integridade(df, "AFA000", ids),
      INA000 = pegar_coluna_integridade(df, "INA000", ids),
      IND0010 = pegar_coluna_integridade(df, "IND0010", ids),
      EMA000 = pegar_coluna_integridade(df, "EMA000", ids),
      MOA000 = pegar_coluna_integridade(df, "MOA000", ids),
      variavel = variavel,
      regra = regra,
      detalhe = detalhe,
      gravidade = gravidade,
      stringsAsFactors = FALSE
   )
   
   novas$base_origem_integridade <- modulo_base
   
   falhas_integridade_hierarquica <<- bind_rows(falhas_integridade_hierarquica, novas)
}

verificar_filho_sem_pai <- function(df_filho, df_pai, chave_filho, chave_pai, nome_filho, nome_pai) {
   
   if (nrow(df_filho) == 0 || nrow(df_pai) == 0) {
      return(NULL)
   }
   
   if (!(chave_filho %in% names(df_filho)) || !(chave_pai %in% names(df_pai))) {
      return(NULL)
   }
   
   chaves_pai <- unique(as.character(df_pai[[chave_pai]]))
   chaves_pai <- chaves_pai[!campo_vazio(chaves_pai)]
   
   ids <- which(
      !campo_vazio(df_filho[[chave_filho]]) &
         !(as.character(df_filho[[chave_filho]]) %in% chaves_pai)
   )
   
   adicionar_falha_integridade(
      df = df_filho,
      ids = ids,
      modulo_base = nome_filho,
      variavel = chave_filho,
      regra = paste0(nome_filho, " sem ", nome_pai, " pai"),
      detalhe = paste0(
         "O registro da base ", nome_filho,
         " possui ", chave_filho,
         " preenchida, mas esta chave não foi encontrada na base ", nome_pai, "."
      ),
      gravidade = "Crítica"
   )
}

verificar_chave_pai_vazia <- function(df_filho, chave_filho, nome_filho, nome_pai) {
   
   if (nrow(df_filho) == 0) {
      return(NULL)
   }
   
   if (!(chave_filho %in% names(df_filho))) {
      return(NULL)
   }
   
   ids <- which(campo_vazio(df_filho[[chave_filho]]))
   
   adicionar_falha_integridade(
      df = df_filho,
      ids = ids,
      modulo_base = nome_filho,
      variavel = chave_filho,
      regra = paste0("Chave do ", nome_pai, " pai vazia em ", nome_filho),
      detalhe = paste0(
         "O registro da base ", nome_filho,
         " não possui a chave ", chave_filho,
         " necessária para vinculação ao pai ", nome_pai, "."
      ),
      gravidade = "Crítica"
   )
}

verificar_campos_herdados <- function(df_filho, df_pai, chave_filho, chave_pai, campos_herdados, nome_filho, nome_pai) {
   
   if (nrow(df_filho) == 0 || nrow(df_pai) == 0) {
      return(NULL)
   }
   
   if (!(chave_filho %in% names(df_filho)) || !(chave_pai %in% names(df_pai))) {
      return(NULL)
   }
   
   idx_pai <- match(as.character(df_filho[[chave_filho]]), as.character(df_pai[[chave_pai]]))
   tem_pai <- !is.na(idx_pai)
   
   if (!any(tem_pai)) {
      return(NULL)
   }
   
   campos_existentes <- campos_herdados[
      campos_herdados %in% names(df_filho) & campos_herdados %in% names(df_pai)
   ]
   
   if (length(campos_existentes) == 0) {
      return(NULL)
   }
   
   for (campo in campos_existentes) {
      
      valor_filho <- as.character(df_filho[[campo]])
      valor_pai <- rep(NA_character_, nrow(df_filho))
      valor_pai[tem_pai] <- as.character(df_pai[[campo]][idx_pai[tem_pai]])
      
      ids <- which(
         tem_pai &
            !campo_vazio(valor_filho) &
            !campo_vazio(valor_pai) &
            valor_filho != valor_pai
      )
      
      adicionar_falha_integridade(
         df = df_filho,
         ids = ids,
         modulo_base = nome_filho,
         variavel = campo,
         regra = paste0("Campo herdado divergente entre ", nome_filho, " e ", nome_pai),
         detalhe = paste0(
            "O campo ", campo,
            " está diferente entre o registro filho da base ", nome_filho,
            " e o registro pai correspondente na base ", nome_pai,
            ". Verificar possível quebra de integridade hierárquica."
         ),
         gravidade = "Crítica"
      )
   }
}

verificar_pai_sem_filho <- function(df_pai, df_filho, chave_pai, chave_filho, nome_pai, nome_filho, regra_nome, detalhe_texto) {
   
   if (nrow(df_pai) == 0 || nrow(df_filho) == 0) {
      return(NULL)
   }
   
   if (!(chave_pai %in% names(df_pai)) || !(chave_filho %in% names(df_filho))) {
      return(NULL)
   }
   
   chaves_filho <- unique(as.character(df_filho[[chave_filho]]))
   chaves_filho <- chaves_filho[!campo_vazio(chaves_filho)]
   
   ids <- which(
      !campo_vazio(df_pai[[chave_pai]]) &
         !(as.character(df_pai[[chave_pai]]) %in% chaves_filho)
   )
   
   adicionar_falha_integridade(
      df = df_pai,
      ids = ids,
      modulo_base = nome_pai,
      variavel = chave_pai,
      regra = regra_nome,
      detalhe = detalhe_texto,
      gravidade = "Crítica"
   )
}


# ------------------------------------------------------------
# 4.1.1 Obter bases para verificação
# ------------------------------------------------------------

base_edificio <- obter_base_integridade("edificio")
base_alojamento <- obter_base_integridade("alojamento")
base_agregado <- obter_base_integridade("agregado")
base_individuo <- obter_base_integridade("individuo")
base_emigracao <- obter_base_integridade("agregado_emigracao")
base_mortalidade <- obter_base_integridade("agregado_mortalidade")

campos_hierarquia_comuns <- c(
   "COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC", "EDA000", "ALA000", "AFA000"
)


# ------------------------------------------------------------
# 4.1.2 Alojamento -> Edifício
# ------------------------------------------------------------

verificar_chave_pai_vazia(
   df_filho = base_alojamento,
   chave_filho = "EDA000",
   nome_filho = "alojamento",
   nome_pai = "edificio"
)

verificar_filho_sem_pai(
   df_filho = base_alojamento,
   df_pai = base_edificio,
   chave_filho = "EDA000",
   chave_pai = "EDA000",
   nome_filho = "alojamento",
   nome_pai = "edificio"
)

verificar_campos_herdados(
   df_filho = base_alojamento,
   df_pai = base_edificio,
   chave_filho = "EDA000",
   chave_pai = "EDA000",
   campos_herdados = c("COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC", "EDA000"),
   nome_filho = "alojamento",
   nome_pai = "edificio"
)


# ------------------------------------------------------------
# 4.1.3 Agregado -> Alojamento
# ------------------------------------------------------------

verificar_chave_pai_vazia(
   df_filho = base_agregado,
   chave_filho = "ALA000",
   nome_filho = "agregado",
   nome_pai = "alojamento"
)

verificar_filho_sem_pai(
   df_filho = base_agregado,
   df_pai = base_alojamento,
   chave_filho = "ALA000",
   chave_pai = "ALA000",
   nome_filho = "agregado",
   nome_pai = "alojamento"
)

verificar_campos_herdados(
   df_filho = base_agregado,
   df_pai = base_alojamento,
   chave_filho = "ALA000",
   chave_pai = "ALA000",
   campos_herdados = c("COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC", "EDA000", "ALA000"),
   nome_filho = "agregado",
   nome_pai = "alojamento"
)


# ------------------------------------------------------------
# 4.1.4 Indivíduo -> Agregado
# ------------------------------------------------------------

verificar_chave_pai_vazia(
   df_filho = base_individuo,
   chave_filho = "AFA000",
   nome_filho = "individuo",
   nome_pai = "agregado"
)

verificar_filho_sem_pai(
   df_filho = base_individuo,
   df_pai = base_agregado,
   chave_filho = "AFA000",
   chave_pai = "AFA000",
   nome_filho = "individuo",
   nome_pai = "agregado"
)

verificar_campos_herdados(
   df_filho = base_individuo,
   df_pai = base_agregado,
   chave_filho = "AFA000",
   chave_pai = "AFA000",
   campos_herdados = c("COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC", "EDA000", "ALA000", "AFA000"),
   nome_filho = "individuo",
   nome_pai = "agregado"
)


# ------------------------------------------------------------
# 4.1.5 Emigração -> Agregado
# ------------------------------------------------------------

verificar_chave_pai_vazia(
   df_filho = base_emigracao,
   chave_filho = "AFA000",
   nome_filho = "agregado_emigracao",
   nome_pai = "agregado"
)

verificar_filho_sem_pai(
   df_filho = base_emigracao,
   df_pai = base_agregado,
   chave_filho = "AFA000",
   chave_pai = "AFA000",
   nome_filho = "agregado_emigracao",
   nome_pai = "agregado"
)

verificar_campos_herdados(
   df_filho = base_emigracao,
   df_pai = base_agregado,
   chave_filho = "AFA000",
   chave_pai = "AFA000",
   campos_herdados = c("COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC", "EDA000", "ALA000", "AFA000"),
   nome_filho = "agregado_emigracao",
   nome_pai = "agregado"
)


# ------------------------------------------------------------
# 4.1.6 Mortalidade -> Agregado
# ------------------------------------------------------------

verificar_chave_pai_vazia(
   df_filho = base_mortalidade,
   chave_filho = "AFA000",
   nome_filho = "agregado_mortalidade",
   nome_pai = "agregado"
)

verificar_filho_sem_pai(
   df_filho = base_mortalidade,
   df_pai = base_agregado,
   chave_filho = "AFA000",
   chave_pai = "AFA000",
   nome_filho = "agregado_mortalidade",
   nome_pai = "agregado"
)

verificar_campos_herdados(
   df_filho = base_mortalidade,
   df_pai = base_agregado,
   chave_filho = "AFA000",
   chave_pai = "AFA000",
   campos_herdados = c("COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC", "EDA000", "ALA000", "AFA000"),
   nome_filho = "agregado_mortalidade",
   nome_pai = "agregado"
)


# ------------------------------------------------------------
# 4.1.7 Agregado sem indivíduo associado
# ------------------------------------------------------------
# Cada agregado familiar válido deve ter ao menos um indivíduo listado.

verificar_pai_sem_filho(
   df_pai = base_agregado,
   df_filho = base_individuo,
   chave_pai = "AFA000",
   chave_filho = "AFA000",
   nome_pai = "agregado",
   nome_filho = "individuo",
   regra_nome = "Agregado sem indivíduo associado",
   detalhe_texto = "O agregado possui AFA000 preenchido, mas não há nenhum indivíduo associado a este AFA000 na tabela individuo."
)


# ------------------------------------------------------------
# 4.1.8 Acrescentar as falhas de integridade à lista geral
# ------------------------------------------------------------

if (exists("padronizar_falhas_com_dicionario_regras")) {
  falhas_integridade_hierarquica <- padronizar_falhas_com_dicionario_regras(
    falhas_integridade_hierarquica,
    "integridade",
    "17_consolidar_relatorio_operacional.R"
  )
}

# Atualiza também as bases de validação com as falhas de integridade.
# A coluna base_origem_integridade indica qual base recebeu a falha.
if (exists("atualizar_base_com_falhas_validacao") && exists("gravar_base_validacao") &&
    "base_origem_integridade" %in% names(falhas_integridade_hierarquica)) {

  bases_afetadas_integridade <- unique(as.character(falhas_integridade_hierarquica$base_origem_integridade))
  bases_afetadas_integridade <- bases_afetadas_integridade[!is.na(bases_afetadas_integridade) & trimws(bases_afetadas_integridade) != ""]

  for (nome_base_integridade in bases_afetadas_integridade) {
    if (exists(nome_base_integridade, envir = .GlobalEnv)) {
      base_temp_integridade <- get(nome_base_integridade, envir = .GlobalEnv)
      falhas_temp_integridade <- falhas_integridade_hierarquica[
        falhas_integridade_hierarquica$base_origem_integridade == nome_base_integridade,
        ,
        drop = FALSE
      ]

      base_temp_integridade <- atualizar_base_com_falhas_validacao(
        base_temp_integridade,
        falhas_temp_integridade,
        nome_base_integridade
      )

      assign(nome_base_integridade, base_temp_integridade, envir = .GlobalEnv)
      gravar_base_validacao(base_temp_integridade, nome_base_integridade)
    }
  }
}

falhas_lista$integridade_hierarquica <- falhas_integridade_hierarquica

falhas_consolidadas <- bind_rows(
  lapply(names(falhas_lista), function(nm) {
    padronizar_colunas_falhas(falhas_lista[[nm]], nm)
  })
)

if (nrow(falhas_consolidadas) > 0) {
  falhas_consolidadas <- falhas_consolidadas %>%
    mutate(
      id_execucao = id_execucao,
      data_hora_execucao = as.character(data_hora_execucao),
      gravidade = ifelse(campo_vazio(gravidade), "Sem classificação", gravidade),
      modulo = ifelse(campo_vazio(modulo), origem_falha, modulo)
    )
}

cat("============================================================\n")
cat("Validação de integridade hierárquica concluída\n")
cat("Total de falhas de integridade registradas:", nrow(falhas_integridade_hierarquica), "\n")
cat("============================================================\n")

# ------------------------------------------------------------
# 7. Resumos e rankings consolidados
# ------------------------------------------------------------

resumo_falhas_consolidadas <- falhas_consolidadas %>%
  group_by(modulo, variavel, regra, detalhe, gravidade) %>%
  summarise(ocorrencias = n(), .groups = "drop") %>%
  arrange(desc(ocorrencias), modulo, variavel)

if (nrow(resumo_falhas_consolidadas) == 0) {
  resumo_falhas_consolidadas <- data.frame(
    modulo = character(), variavel = character(), regra = character(), detalhe = character(),
    gravidade = character(), ocorrencias = integer(), stringsAsFactors = FALSE
  )
}

resumo_falhas_por_modulo <- falhas_consolidadas %>%
  group_by(modulo, gravidade) %>%
  summarise(ocorrencias = n(), .groups = "drop") %>%
  arrange(modulo, desc(ocorrencias))

if (nrow(resumo_falhas_por_modulo) == 0) {
  resumo_falhas_por_modulo <- data.frame(modulo = character(), gravidade = character(), ocorrencias = integer(), stringsAsFactors = FALSE)
}

resumo_falhas_por_gravidade <- falhas_consolidadas %>%
  group_by(gravidade) %>%
  summarise(ocorrencias = n(), .groups = "drop") %>%
  arrange(desc(ocorrencias))

if (nrow(resumo_falhas_por_gravidade) == 0) {
  resumo_falhas_por_gravidade <- data.frame(gravidade = character(), ocorrencias = integer(), stringsAsFactors = FALSE)
}

ranking_regras_violadas <- falhas_consolidadas %>%
  group_by(regra, variavel, gravidade) %>%
  summarise(ocorrencias = n(), .groups = "drop") %>%
  arrange(desc(ocorrencias), regra)

if (nrow(ranking_regras_violadas) == 0) {
  ranking_regras_violadas <- data.frame(regra = character(), variavel = character(), gravidade = character(), ocorrencias = integer(), stringsAsFactors = FALSE)
}

ranking_falhas_por_dr <- falhas_consolidadas %>%
  filter(!campo_vazio(COD_DR)) %>%
  group_by(COD_REGIAO, COD_SETOR, COD_DR, gravidade) %>%
  summarise(ocorrencias = n(), .groups = "drop") %>%
  arrange(desc(ocorrencias), COD_REGIAO, COD_SETOR, COD_DR)

if (nrow(ranking_falhas_por_dr) == 0) {
  ranking_falhas_por_dr <- data.frame(COD_REGIAO = character(), COD_SETOR = character(), COD_DR = character(), gravidade = character(), ocorrencias = integer(), stringsAsFactors = FALSE)
}

# Ranking por campos operacionais quando existirem.
campos_operacionais_disponiveis_falhas <- campos_operacionais_candidatos[
  campos_operacionais_candidatos %in% names(falhas_consolidadas) &
    sapply(campos_operacionais_candidatos, function(c) any(!campo_vazio(falhas_consolidadas[[c]])))
]

ranking_falhas_por_operacional <- data.frame()

if (length(campos_operacionais_disponiveis_falhas) > 0 && nrow(falhas_consolidadas) > 0) {
  
  for (campo in campos_operacionais_disponiveis_falhas) {
    temp <- falhas_consolidadas %>%
      filter(!campo_vazio(.data[[campo]])) %>%
      group_by(valor_operacional = .data[[campo]], gravidade) %>%
      summarise(ocorrencias = n(), .groups = "drop") %>%
      mutate(campo_operacional = campo) %>%
      select(campo_operacional, valor_operacional, gravidade, ocorrencias)
    
    ranking_falhas_por_operacional <- bind_rows(ranking_falhas_por_operacional, temp)
  }
  
  ranking_falhas_por_operacional <- ranking_falhas_por_operacional %>%
    arrange(campo_operacional, desc(ocorrencias))
}

if (nrow(ranking_falhas_por_operacional) == 0) {
  ranking_falhas_por_operacional <- data.frame(
    campo_operacional = character(),
    valor_operacional = character(),
    gravidade = character(),
    ocorrencias = integer(),
    stringsAsFactors = FALSE
  )
}

# Resumo de registros por tabela.
resumo_registros_bases <- data.frame()
if (length(bases) > 0) {
  resumo_registros_bases <- data.frame(
    base = names(bases),
    qtd_linhas = sapply(bases, nrow),
    qtd_colunas = sapply(bases, ncol),
    stringsAsFactors = FALSE
  )
}

if (nrow(resumo_registros_bases) == 0) {
  resumo_registros_bases <- data.frame(base = character(), qtd_linhas = integer(), qtd_colunas = integer(), stringsAsFactors = FALSE)
}


# ------------------------------------------------------------
# 8. Salvar CSVs consolidados
# ------------------------------------------------------------

arquivo_falhas_consolidadas <- file.path(
  pasta_falhas,
  paste0("falhas_consolidadas.csv")
)

arquivo_resumo_consolidado <- file.path(
  pasta_resumos,
  paste0("resumo_falhas_consolidadas.csv")
)

arquivo_resumo_modulo <- file.path(
  pasta_resumos,
  paste0("resumo_falhas_por_modulo.csv")
)

arquivo_resumo_gravidade <- file.path(
  pasta_resumos,
  paste0("resumo_falhas_por_gravidade.csv")
)

arquivo_ranking_regras <- file.path(
  pasta_resumos,
  paste0("ranking_regras_violadas.csv")
)

arquivo_ranking_dr <- file.path(
  pasta_resumos,
  paste0("ranking_falhas_por_dr.csv")
)

arquivo_ranking_operacional <- file.path(
  pasta_resumos,
  paste0("ranking_falhas_por_operacional.csv")
)

arquivo_auditoria_operacional <- file.path(
  pasta_resumos,
  paste0("auditoria_operacional_bases.csv")
)

arquivo_alertas_operacionais <- file.path(
  pasta_resumos,
  paste0("alertas_operacionais.csv")
)

arquivo_resumo_registros_bases <- file.path(
  pasta_resumos,
  paste0("resumo_registros_bases.csv")
)

arquivo_html_executivo <- file.path(
  pasta_relatorios,
  paste0("relatorio_executivo_validacao_diaria.html")
)

write_csv2(falhas_consolidadas, arquivo_falhas_consolidadas)
write_csv2(resumo_falhas_consolidadas, arquivo_resumo_consolidado)
write_csv2(resumo_falhas_por_modulo, arquivo_resumo_modulo)
write_csv2(resumo_falhas_por_gravidade, arquivo_resumo_gravidade)
write_csv2(ranking_regras_violadas, arquivo_ranking_regras)
write_csv2(ranking_falhas_por_dr, arquivo_ranking_dr)
write_csv2(ranking_falhas_por_operacional, arquivo_ranking_operacional)
write_csv2(auditoria_operacional_bases, arquivo_auditoria_operacional)
write_csv2(alertas_operacionais, arquivo_alertas_operacionais)
write_csv2(resumo_registros_bases, arquivo_resumo_registros_bases)


# ------------------------------------------------------------
# 9. Gerar relatório executivo HTML
# ------------------------------------------------------------

limite_html <- 300

total_falhas <- nrow(falhas_consolidadas)
total_falhas_criticas <- sum(falhas_consolidadas$gravidade == "Crítica", na.rm = TRUE)
total_falhas_alta <- sum(falhas_consolidadas$gravidade == "Alta", na.rm = TRUE)
total_modulos_com_falha <- length(unique(falhas_consolidadas$modulo[!campo_vazio(falhas_consolidadas$modulo)]))
total_regras_violadas <- length(unique(falhas_consolidadas$regra[!campo_vazio(falhas_consolidadas$regra)]))
total_dr_com_falha <- length(unique(falhas_consolidadas$COD_DR[!campo_vazio(falhas_consolidadas$COD_DR)]))
total_bases <- nrow(resumo_registros_bases)
total_registros_lidos <- sum(resumo_registros_bases$qtd_linhas, na.rm = TRUE)

top_regras <- head(ranking_regras_violadas, 20)
top_dr <- head(ranking_falhas_por_dr, 20)
top_operacional <- head(ranking_falhas_por_operacional, 30)
top_falhas_detalhadas <- head(falhas_consolidadas, limite_html)

html_executivo <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Relatório Executivo de Validação Diária - RGPH4</title>
<style>
  body { font-family: Arial, Helvetica, sans-serif; margin: 28px; background-color: #f5f7fb; color: #222; }
  h1 { color: #12355b; margin-bottom: 4px; }
  h2 { color: #12355b; margin-top: 28px; border-bottom: 2px solid #d8e2ef; padding-bottom: 6px; }
  .subtitulo { color: #555; margin-top: 0; margin-bottom: 22px; }
  .cards { display: flex; gap: 14px; flex-wrap: wrap; margin-bottom: 20px; }
  .card { background: white; border-radius: 10px; padding: 16px 18px; box-shadow: 0 2px 8px rgba(0,0,0,0.08); min-width: 180px; border-left: 6px solid #2f5f98; }
  .card.problema { border-left-color: #b00020; }
  .card.alerta { border-left-color: #b8860b; }
  .card.operacional { border-left-color: #6f42c1; }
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

<h1>Relatório Executivo de Validação Diária - RGPH4</h1>
<p class='subtitulo'>Execução: ", escapar_html(as.character(data_hora_execucao)), " | ID: ", escapar_html(id_execucao), "</p>

<div class='cards'>
  <div class='card'><div class='numero'>", total_bases, "</div><div class='rotulo'>Bases avaliadas</div></div>
  <div class='card'><div class='numero'>", total_registros_lidos, "</div><div class='rotulo'>Registros lidos</div></div>
  <div class='card problema'><div class='numero'>", total_falhas, "</div><div class='rotulo'>Falhas consolidadas</div></div>
  <div class='card problema'><div class='numero'>", total_falhas_criticas, "</div><div class='rotulo'>Falhas críticas</div></div>
  <div class='card alerta'><div class='numero'>", total_falhas_alta, "</div><div class='rotulo'>Falhas altas</div></div>
  <div class='card operacional'><div class='numero'>", total_modulos_com_falha, "</div><div class='rotulo'>Módulos com falha</div></div>
  <div class='card operacional'><div class='numero'>", total_regras_violadas, "</div><div class='rotulo'>Regras violadas</div></div>
  <div class='card operacional'><div class='numero'>", total_dr_com_falha, "</div><div class='rotulo'>DR com falhas</div></div>
</div>

<div class='nota'>
Este relatório consolida as validações estruturais, de fluxo, domínio, coerência obrigatória e auditoria operacional. O foco é identificar situações que não deveriam passar pelo XML/CAPI ou problemas de transmissão/processamento antes da análise estatística de plausibilidade.
</div>

<h2>Resumo de registros por base</h2>
<table>
  <tr><th>Base</th><th>Linhas</th><th>Colunas</th></tr>
  ", gerar_linhas_tabela(resumo_registros_bases, c("base", "qtd_linhas", "qtd_colunas"), "Nenhuma base registrada."), "
</table>

<h2>Resumo de falhas por gravidade</h2>
<table>
  <tr><th>Gravidade</th><th>Ocorrências</th></tr>
  ", gerar_linhas_tabela(resumo_falhas_por_gravidade, c("gravidade", "ocorrencias"), "Nenhuma falha por gravidade."), "
</table>

<h2>Resumo de falhas por módulo</h2>
<table>
  <tr><th>Módulo</th><th>Gravidade</th><th>Ocorrências</th></tr>
  ", gerar_linhas_tabela(resumo_falhas_por_modulo, c("modulo", "gravidade", "ocorrencias"), "Nenhuma falha por módulo."), "
</table>

<h2>Ranking das regras mais violadas</h2>
<table>
  <tr><th>Regra</th><th>Variável</th><th>Gravidade</th><th>Ocorrências</th></tr>
  ", gerar_linhas_tabela(top_regras, c("regra", "variavel", "gravidade", "ocorrencias"), "Nenhuma regra violada."), "
</table>

<h2>Ranking de falhas por DR</h2>
<table>
  <tr><th>Região</th><th>Setor</th><th>DR</th><th>Gravidade</th><th>Ocorrências</th></tr>
  ", gerar_linhas_tabela(top_dr, c("COD_REGIAO", "COD_SETOR", "COD_DR", "gravidade", "ocorrencias"), "Nenhuma falha com DR identificado."), "
</table>

<h2>Auditoria operacional das bases</h2>
<table>
  <tr>
    <th>Base</th><th>Linhas</th><th>Colunas</th><th>Campos operacionais encontrados</th>
    <th>Qtd.</th><th>Tablet</th><th>Agente</th><th>Versão</th><th>Sincronização</th>
  </tr>
  ", gerar_linhas_tabela(
    auditoria_operacional_bases,
    c("base", "qtd_linhas", "qtd_colunas", "campos_operacionais_encontrados", "qtd_campos_operacionais", "possui_campo_tablet", "possui_campo_agente", "possui_campo_versao", "possui_campo_sincronizacao"),
    "Nenhuma auditoria operacional disponível."
  ), "
</table>

<h2>Alertas operacionais</h2>
<table>
  <tr><th>Base</th><th>Alerta</th><th>Gravidade</th></tr>
  ", gerar_linhas_tabela(alertas_operacionais, c("base", "alerta", "gravidade"), "Nenhum alerta operacional."), "
</table>

<h2>Ranking por campos operacionais</h2>
<table>
  <tr><th>Campo operacional</th><th>Valor</th><th>Gravidade</th><th>Ocorrências</th></tr>
  ", gerar_linhas_tabela(top_operacional, c("campo_operacional", "valor_operacional", "gravidade", "ocorrencias"), "Nenhum campo operacional disponível nas falhas consolidadas."), "
</table>

<h2>Falhas detalhadas consolidadas</h2>
<p class='subtitulo'>Mostrando no máximo ", limite_html, " linhas. Para a lista completa, usar o CSV detalhado.</p>
<table>
  <tr>
    <th>Módulo</th><th>ID</th><th>Região</th><th>Setor</th><th>DR</th><th>Alojamento</th><th>Agregado</th><th>Indivíduo</th><th>Variável</th><th>Regra</th><th>Gravidade</th>
  </tr>
  ", gerar_linhas_tabela(
    top_falhas_detalhadas,
    c("modulo", "id_registro", "COD_REGIAO", "COD_SETOR", "COD_DR", "ALA000", "AFA000", "INA000", "variavel", "regra", "gravidade"),
    "Nenhuma falha detalhada."
  ), "
</table>

<p class='rodape'>
CSV falhas consolidadas: ", escapar_html(arquivo_falhas_consolidadas), "<br>
CSV resumo consolidado: ", escapar_html(arquivo_resumo_consolidado), "<br>
CSV resumo por módulo: ", escapar_html(arquivo_resumo_modulo), "<br>
CSV resumo por gravidade: ", escapar_html(arquivo_resumo_gravidade), "<br>
CSV ranking regras: ", escapar_html(arquivo_ranking_regras), "<br>
CSV ranking DR: ", escapar_html(arquivo_ranking_dr), "<br>
CSV ranking operacional: ", escapar_html(arquivo_ranking_operacional), "<br>
CSV auditoria operacional: ", escapar_html(arquivo_auditoria_operacional), "<br>
HTML executivo: ", escapar_html(arquivo_html_executivo), "
</p>

</body>
</html>"
)

writeLines(html_executivo, arquivo_html_executivo, useBytes = TRUE)


# ------------------------------------------------------------
# 10. Mensagem final
# ------------------------------------------------------------

if (exists("opcoes_execucao")) {
  mostrar_msg <- isTRUE(opcoes_execucao$mostrar_mensagens_console)
} else {
  mostrar_msg <- TRUE
}

if (mostrar_msg) {
  cat("============================================================\n")
  cat("Consolidação, relatório executivo e validação operacional concluídos\n")
  cat("ID da execução nos arquivos:\n")
  cat("Total de falhas consolidadas:", total_falhas, "\n")
  cat("Total de falhas críticas:", total_falhas_criticas, "\n")
  cat("Falhas consolidadas:", arquivo_falhas_consolidadas, "\n")
  cat("Relatório executivo HTML:", arquivo_html_executivo, "\n")
  cat("============================================================\n")
}
