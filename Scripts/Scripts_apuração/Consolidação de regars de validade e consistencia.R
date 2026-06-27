

# -----------------------------------------------------------------------------
# 7B. FUNÇÕES DE VALIDAÇÃO DE QUALIDADE - MÓDULOS 1-6
# Regras de validação conforme especificação RGPH4 / ONU Rev.3
# -----------------------------------------------------------------------------


# ------------------------------------------------------------
# Filtros metodológicos para base de indivíduo
# ------------------------------------------------------------
# Base 1 - preparar_base_individuo_comum_status_local():
#   - STATUS = 1
#   - INACOL = 0
#   - NÃO filtra IND0040
#   - usar para avaliar missing da própria variável IND0040.
#
# Base 2 - preparar_base_individuo_visitante_local():
#   - STATUS = 1
#   - INACOL = 0
#   - IND0040 = 2
#   - IND0050 = 1
#   - usar para avaliar variáveis aplicáveis somente a visitantes.
#
# Base 3 - preparar_base_individuo_residente_local():
#   - STATUS = 1
#   - INACOL = 0
#   - IND0040 = 1
#   - remove variáveis INU
#   - usar para análises/validações da população residente em alojamentos comuns.
#
# Observação metodológica:
#   Para calcular missing de IND0040, não se pode filtrar previamente IND0040 = 1.
#   Para IND0163, IND0164 e IND0165, o universo é de visitantes:
#   IND0040 = 2 e IND0050 = 1.

filtrar_status_completo_local <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
    return(df)
  }

  names(df) <- toupper(names(df))

  if ("STATUS" %in% names(df)) {
    status_num <- suppressWarnings(as.numeric(as.character(df$STATUS)))
    df <- df[!is.na(status_num) & status_num == 1, , drop = FALSE]
  } else {
    warning("Variável STATUS não encontrada. Filtro STATUS=1 não aplicado nesta base.")
  }

  df
}

preparar_base_individuo_comum_status_local <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
    return(df)
  }

  df <- filtrar_status_completo_local(df)

  if (nrow(df) == 0) {
    return(df)
  }

  if ("INACOL" %in% names(df)) {
    inacol_num <- suppressWarnings(as.numeric(as.character(df$INACOL)))
    df <- df[!is.na(inacol_num) & inacol_num == 0, , drop = FALSE]
  } else {
    warning("Variável INACOL não encontrada. Filtro INACOL=0 não aplicado na base indivíduo.")
  }

  vars_inu <- grep("^INU", names(df), value = TRUE)

  if (length(vars_inu) > 0) {
    df <- df[, setdiff(names(df), vars_inu), drop = FALSE]
  }

  df
}

preparar_base_individuo_visitante_local <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
    return(df)
  }

  df <- preparar_base_individuo_comum_status_local(df)

  if (nrow(df) == 0) {
    return(df)
  }

  if ("IND0040" %in% names(df) && "IND0050" %in% names(df)) {
    ind0040_num <- suppressWarnings(as.numeric(as.character(df$IND0040)))
    ind0050_num <- suppressWarnings(as.numeric(as.character(df$IND0050)))
    df <- df[!is.na(ind0040_num) & ind0040_num == 2 &
               !is.na(ind0050_num) & ind0050_num == 1, , drop = FALSE]
  } else {
    warning("Variáveis IND0040/IND0050 não encontradas. Filtro de visitantes IND0040=2 e IND0050=1 não aplicado.")
  }

  df
}

preparar_base_individuo_residente_local <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
    return(df)
  }

  df <- preparar_base_individuo_comum_status_local(df)

  if (nrow(df) == 0) {
    return(df)
  }

  if ("IND0040" %in% names(df)) {
    ind0040_num <- suppressWarnings(as.numeric(as.character(df$IND0040)))
    df <- df[!is.na(ind0040_num) & ind0040_num == 1, , drop = FALSE]
  } else {
    warning("Variável IND0040 não encontrada. Filtro IND0040=1 não aplicado na base indivíduo.")
  }

  df
}

calcular_missing_variavel_individuo_local <- function(df, variavel, usar_filtro_residente = TRUE) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
    return(list(total = NA_integer_, qtd_missing = NA_integer_, n_missing = NA_real_, n_preenchido = NA_real_))
  }

  names(df) <- toupper(names(df))
  variavel <- toupper(variavel)

  if (variavel == "IND0040") {
    # Missing da própria IND0040 usa STATUS=1 e INACOL=0, sem filtrar IND0040=1.
    df <- preparar_base_individuo_comum_status_local(df)
  } else if (variavel %in% c("IND0163", "IND0164", "IND0165")) {
    # Variáveis aplicadas somente a visitantes: IND0040=2 e IND0050=1.
    df <- preparar_base_individuo_visitante_local(df)
  } else if (usar_filtro_residente) {
    df <- preparar_base_individuo_residente_local(df)
  } else {
    df <- preparar_base_individuo_comum_status_local(df)
  }

  if (nrow(df) == 0 || !(variavel %in% names(df))) {
    return(list(total = nrow(df), qtd_missing = NA_integer_, n_missing = NA_real_, n_preenchido = NA_real_))
  }

  x <- as.character(df[[variavel]])
  qtd_missing <- sum(is.na(x) | trimws(x) == "" | trimws(x) == "NA", na.rm = TRUE)
  total <- length(x)
  prop_missing <- ifelse(total > 0, qtd_missing / total, NA_real_)
  prop_preenchido <- ifelse(total > 0, (total - qtd_missing) / total, NA_real_)

  list(
    total = total,
    qtd_missing = qtd_missing,
    qtd_preenchido = total - qtd_missing,
    n_missing = prop_missing,
    n_preenchido = prop_preenchido
  )
}

calcular_missing_idade_calculada_local <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
    return(list(total = NA_integer_, qtd_missing = NA_integer_, n_missing = NA_real_, n_preenchido = NA_real_))
  }

  df <- preparar_base_individuo_residente_local(df)

  if (nrow(df) == 0) {
    return(list(total = 0L, qtd_missing = NA_integer_, n_missing = NA_real_, n_preenchido = NA_real_))
  }

  names(df) <- toupper(names(df))

  if ("IDADE_INDIVIDUO_EM_ANOS" %in% names(df)) {
    idade <- suppressWarnings(as.numeric(as.character(df$IDADE_INDIVIDUO_EM_ANOS)))
  } else if (all(c("IND0080", "IND0082") %in% names(df))) {
    idade <- ifelse(
      as.character(df$IND0080) %in% c("2", "02"),
      suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(df$IND0082)))),
      NA_real_
    )
  } else {
    return(list(total = nrow(df), qtd_missing = NA_integer_, n_missing = NA_real_, n_preenchido = NA_real_))
  }

  total <- length(idade)
  qtd_missing <- sum(is.na(idade), na.rm = TRUE)
  prop_missing <- ifelse(total > 0, qtd_missing / total, NA_real_)
  prop_preenchido <- ifelse(total > 0, (total - qtd_missing) / total, NA_real_)

  list(
    total = total,
    qtd_missing = qtd_missing,
    qtd_preenchido = total - qtd_missing,
    n_missing = prop_missing,
    n_preenchido = prop_preenchido
  )
}

# ------------------------------------------------------------
# Condição RGPH4 para indivíduo trabalhando
# ------------------------------------------------------------
# Considera como trabalhando quando:
#   IND0350 = 1 ou
#   IND0361 = 1 ou IND0362 = 1 ou IND0363 = 1 ou IND0364 = 1 ou
#   IND0365 = 1 ou IND0366 = 1 ou IND0367 = 1 ou IND0368 = 1 ou
#   IND0370 entre 1 e 8.
#
# Observação: IND0370 é tratado como numérico e restrito a 1:8 para evitar
# que valores inválidos/códigos especiais sejam classificados como trabalho.

calcular_trabalhando_rgph4_local <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
    return(logical(0))
  }

  nomes <- toupper(names(df))
  names(df) <- nomes

  n <- nrow(df)
  trabalhando <- rep(FALSE, n)

  vars_binarias <- c(
    "IND0350",
    "IND0361", "IND0362", "IND0363", "IND0364",
    "IND0365", "IND0366", "IND0367", "IND0368"
  )

  for (v in vars_binarias) {
    if (v %in% names(df)) {
      x <- trimws(as.character(df[[v]]))
      trabalhando <- trabalhando | (!is.na(x) & x %in% c("1", "01"))
    }
  }

  if ("IND0370" %in% names(df)) {
    ind0370_num <- suppressWarnings(as.numeric(as.character(df$IND0370)))
    trabalhando <- trabalhando | (!is.na(ind0370_num) & ind0370_num >= 1 & ind0370_num <= 8)
  }

  trabalhando[is.na(trabalhando)] <- FALSE
  trabalhando
}



# ------------------------------------------------------------
# Filtros metodológicos para base de indivíduo
# ------------------------------------------------------------
# Base 1 - preparar_base_individuo_comum_status_local():
#   - STATUS = 1
#   - INACOL = 0
#   - NÃO filtra IND0040
#   - usar para avaliar missing da própria variável IND0040.
#
# Base 2 - preparar_base_individuo_residente_local():
#   - STATUS = 1
#   - INACOL = 0
#   - IND0040 = 1
#   - remove variáveis INU
#   - usar para análises/validações da população residente em alojamentos comuns.
#
# Observação metodológica:
#   Para calcular missing de IND0040, não se pode filtrar previamente IND0040 = 1,
#   pois isso excluiria justamente os registros com IND0040 ausente.

filtrar_status_completo_local <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
    return(df)
  }

  names(df) <- toupper(names(df))

  if ("STATUS" %in% names(df)) {
    status_num <- suppressWarnings(as.numeric(as.character(df$STATUS)))
    df <- df[!is.na(status_num) & status_num == 1, , drop = FALSE]
  } else {
    warning("Variável STATUS não encontrada. Filtro STATUS=1 não aplicado nesta base.")
  }

  df
}

preparar_base_individuo_comum_status_local <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
    return(df)
  }

  df <- filtrar_status_completo_local(df)

  if (nrow(df) == 0) {
    return(df)
  }

  if ("INACOL" %in% names(df)) {
    inacol_num <- suppressWarnings(as.numeric(as.character(df$INACOL)))
    df <- df[!is.na(inacol_num) & inacol_num == 0, , drop = FALSE]
  } else {
    warning("Variável INACOL não encontrada. Filtro INACOL=0 não aplicado na base indivíduo.")
  }

  vars_inu <- grep("^INU", names(df), value = TRUE)

  if (length(vars_inu) > 0) {
    df <- df[, setdiff(names(df), vars_inu), drop = FALSE]
  }

  df
}

preparar_base_individuo_residente_local <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
    return(df)
  }

  df <- preparar_base_individuo_comum_status_local(df)

  if (nrow(df) == 0) {
    return(df)
  }

  if ("IND0040" %in% names(df)) {
    ind0040_num <- suppressWarnings(as.numeric(as.character(df$IND0040)))
    df <- df[!is.na(ind0040_num) & ind0040_num == 1, , drop = FALSE]
  } else {
    warning("Variável IND0040 não encontrada. Filtro IND0040=1 não aplicado na base indivíduo.")
  }

  df
}

calcular_missing_variavel_individuo_local <- function(df, variavel, usar_filtro_residente = TRUE) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
    return(list(total = NA_integer_, n_missing = NA_integer_))
  }

  names(df) <- toupper(names(df))
  variavel <- toupper(variavel)

  if (usar_filtro_residente) {
    df <- preparar_base_individuo_residente_local(df)
  } else {
    df <- preparar_base_individuo_comum_status_local(df)
  }

  if (nrow(df) == 0 || !(variavel %in% names(df))) {
    return(list(total = nrow(df), n_missing = NA_integer_))
  }

  x <- as.character(df[[variavel]])
  n_missing <- sum(is.na(x) | trimws(x) == "" | trimws(x) == "NA", na.rm = TRUE)

  list(total = length(x), n_missing = n_missing)
}

calcular_missing_idade_calculada_local <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
    return(list(total = NA_integer_, n_missing = NA_integer_))
  }

  df <- preparar_base_individuo_residente_local(df)

  if (nrow(df) == 0) {
    return(list(total = 0L, n_missing = NA_integer_))
  }

  names(df) <- toupper(names(df))

  if ("IDADE_INDIVIDUO_EM_ANOS" %in% names(df)) {
    idade <- suppressWarnings(as.numeric(as.character(df$IDADE_INDIVIDUO_EM_ANOS)))
  } else if (all(c("IND0080", "IND0082") %in% names(df))) {
    idade <- ifelse(
      as.character(df$IND0080) %in% c("2", "02"),
      suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(df$IND0082)))),
      NA_real_
    )
  } else {
    return(list(total = nrow(df), n_missing = NA_integer_))
  }

  list(total = length(idade), n_missing = sum(is.na(idade), na.rm = TRUE))
}

# --- Função auxiliar: obter valor seguro de coluna (NA se não existir) ---
safe_col <- function(df, col) {
  if (col %in% names(df)) return(df[[col]])
  return(rep(NA, nrow(df)))
}

# --- Função auxiliar: aplicar labels do dicionário a uma coluna ---
aplicar_label_valores <- function(valores, var_name, dic) {
  if (is.null(dic) || nrow(dic) == 0) return(valores)
  cats <- dic %>% filter(variavel == var_name, !is.na(valor))
  if (nrow(cats) == 0) return(valores)
  label_map <- setNames(as.character(cats$designacao), as.character(cats$valor))
  result <- label_map[as.character(valores)]
  names(result) <- NULL
  return(ifelse(is.na(result), as.character(valores), result))
}

# =========================================================================
# MÓDULO 1: Validação Cartográfica e Cobertura
# =========================================================================
validacao_cobertura <- function(dados_edificio, dados_alojamento, dicionario_df) {
  # Filtro metodológico: somente questionários completos/finalizados.
  dados_edificio <- filtrar_status_completo_local(dados_edificio)
  dados_alojamento <- filtrar_status_completo_local(dados_alojamento)


  alertas <- data.frame(
    ID = character(),
    Regra = character(),
    Variavel = character(),
    Valor = character(),
    Tipo = character(),
    Mensagem = character(),
    Registo = character(),
    stringsAsFactors = FALSE
  )
  
  # --- Regra C-01: Cluster GPS (desvio padrão das coordenadas próximo de zero) ---
  if (!is.null(dados_edificio) && nrow(dados_edificio) > 0 &&
      "EDXPT" %in% names(dados_edificio) && "EDYPT" %in% names(dados_edificio)) {
    coords_x <- suppressWarnings(as.numeric(dados_edificio$EDXPT))
    coords_y <- suppressWarnings(as.numeric(dados_edificio$EDYPT))
    coords_validos <- !is.na(coords_x) & !is.na(coords_y) & coords_x != 0 & coords_y != 0
    
    if (sum(coords_validos, na.rm = TRUE) > 1) {
      sd_x <- sd(coords_x[coords_validos], na.rm = TRUE)
      sd_y <- sd(coords_y[coords_validos], na.rm = TRUE)
      
      # Por recenseador, se disponível
      if ("usuario_logado_quest" %in% names(dados_edificio)) {
        recenseadores <- unique(dados_edificio$usuario_logado_quest[!is.na(dados_edificio$usuario_logado_quest)])
        for (rec in recenseadores) {
          idx_rec <- !is.na(dados_edificio$usuario_logado_quest) &
            dados_edificio$usuario_logado_quest == rec &
            coords_validos

          if (sum(idx_rec, na.rm = TRUE) > 5) {
            sd_x_rec <- sd(coords_x[idx_rec], na.rm = TRUE)
            sd_y_rec <- sd(coords_y[idx_rec], na.rm = TRUE)
            # Se o desvio for muito pequeno (< 0.001 graus ≈ 100m), pontos concentrados
            if (!is.na(sd_x_rec) && !is.na(sd_y_rec) && (sd_x_rec < 0.001 || sd_y_rec < 0.001)) {
              alertas <- rbind(alertas, data.frame(
                ID = "C-01",
                Regra = "Cluster GPS",
                Variavel = "EDXPT/EDYPT",
                Valor = paste0("SD_X=", round(sd_x_rec, 6), ", SD_Y=", round(sd_y_rec, 6)),
                Tipo = "Alerta Vermelho",
                Mensagem = paste0("Recenseador '", rec, "': coordenadas muito concentradas (pontos não dispersos). Agente pode não ter visitado todos os locais."),
                Registo = rec,
                stringsAsFactors = FALSE
              ))
            }
          }
        }
      }
    }
  }
  
  # --- Regra C-02: Razão Vazios/Ocupados > 40% em AE urbana ---
  if (!is.null(dados_alojamento) && nrow(dados_alojamento) > 0 && "ALA003" %in% names(dados_alojamento)) {
    # Verificar se é zona urbana via MILIEU
    milieu <- safe_col(dados_alojamento, "MILIEU")
    ala003 <- safe_col(dados_alojamento, "ALA003")
    
    # MILIEU = 1 geralmente = Urbano (verificar dicionário)
    idx_urbano <- !is.na(milieu) & milieu == "1"
    
    if (sum(idx_urbano, na.rm = TRUE) > 0) {
      ocupacao_urbana <- ala003[idx_urbano]
      n_vazios <- sum(!is.na(ocupacao_urbana) & ocupacao_urbana == "2", na.rm = TRUE)
      n_ocupados <- sum(!is.na(ocupacao_urbana) & ocupacao_urbana == "1", na.rm = TRUE)
      n_total <- n_vazios + n_ocupados
      
      if (n_total > 0) {
        perc_vazios <- round(n_vazios / n_total * 100, 1)
        if (perc_vazios > 40) {
          alertas <- rbind(alertas, data.frame(
            ID = "C-02",
            Regra = "Razão Vazios/Ocupados",
            Variavel = "ALA003",
            Valor = paste0(perc_vazios, "% vagos (", n_vazios, "/", n_total, ")"),
            Tipo = "Alerta Amarelo",
            Mensagem = paste0("Área urbana com ", perc_vazios, "% de alojamentos vagos. Possível sub-cobertura."),
            Registo = "Zona Urbana (MILIEU=1)",
            stringsAsFactors = FALSE
          ))
        }
      }
    }
  }
  
  # --- Regra C-03: Edifícios em Ruínas sem justificação ---
  if (!is.null(dados_edificio) && nrow(dados_edificio) > 0 && "EDA005" %in% names(dados_edificio)) {
    eda005 <- safe_col(dados_edificio, "EDA005")
    n_ruinas <- sum(!is.na(eda005) & eda005 == "3", na.rm = TRUE)
    n_total_ed <- nrow(dados_edificio)
    if (n_ruinas > 0) {
      perc_ruinas <- round(n_ruinas / n_total_ed * 100, 1)
      alertas <- rbind(alertas, data.frame(
        ID = "C-03",
        Regra = "Edifícios em Ruínas",
        Variavel = "EDA005",
        Valor = paste0(n_ruinas, " ruínas (", perc_ruinas, "%)"),
        Tipo = "Alerta Amarelo",
        Mensagem = paste0(n_ruinas, " edifícios marcados como 'Em ruínas' (", perc_ruinas, "%). Verificar se exigiu foto georreferenciada."),
        Registo = paste0(n_ruinas, " registos"),
        stringsAsFactors = FALSE
      ))
    }
  }
  
  # Resumo
  resumo <- data.frame(
    Métrica = c("Total de Alertas", "Alertas Vermelhos", "Alertas Amarelos"),
    Valor = c(
      nrow(alertas),
      sum(alertas$Tipo == "Alerta Vermelho", na.rm = TRUE),
      sum(alertas$Tipo == "Alerta Amarelo", na.rm = TRUE)
    ),
    stringsAsFactors = FALSE
  )
  
  return(list(alertas = alertas, resumo = resumo, modulo = "Cartográfica e Cobertura"))
}

# =========================================================================
# MÓDULO 2: Validação de Domicílios e Habitação
# =========================================================================
validacao_habitacao <- function(dados_alojamento, dicionario_df) {
  # Filtro metodológico: somente questionários completos/finalizados.
  dados_alojamento <- filtrar_status_completo_local(dados_alojamento)


  alertas <- data.frame(
    ID = character(),
    Regra = character(),
    Variavel = character(),
    Valor = character(),
    Tipo = character(),
    Mensagem = character(),
    Registo = character(),
    stringsAsFactors = FALSE
  )
  
  if (is.null(dados_alojamento) || nrow(dados_alojamento) == 0) {
    return(list(alertas = alertas, resumo = data.frame(Métrica = "Sem dados", Valor = "-"), modulo = "Domicílios e Habitação"))
  }
  
  # --- Regra H-01: ALB008=10 (Sem casa banho) e ALB009 preenchido ---
  if ("ALB008" %in% names(dados_alojamento) && "ALB009" %in% names(dados_alojamento)) {
    alb008 <- safe_col(dados_alojamento, "ALB008")
    alb009 <- safe_col(dados_alojamento, "ALB009")
    
    idx_violacao <- !is.na(alb008) & alb008 == "10" & !is.na(alb009) & alb009 != ""
    n_violacao <- sum(idx_violacao)
    
    if (n_violacao > 0) {
      alertas <- rbind(alertas, data.frame(
        ID = "H-01",
        Regra = "Salto Lógico Sanitário/Uso",
        Variavel = "ALB008/ALB009",
        Valor = paste0(n_violacao, " registos com ALB008=10 e ALB009 preenchido"),
        Tipo = "Erro de Fluxo",
        Mensagem = paste0(n_violacao, " alojamentos sem casa de banho (ALB008=10) mas com uso exclusivo (ALB009) preenchido. Salto lógico violado."),
        Registo = paste0(n_violacao, " registos"),
        stringsAsFactors = FALSE
      ))
      
      # Adicionar primeiros 10 registos detalhados
      reg_detalhe <- dados_alojamento[idx_violacao, ]
      id_col <- if ("ALA000" %in% names(reg_detalhe)) "ALA000" else 1
      for (i in seq_len(min(10, nrow(reg_detalhe)))) {
        alertas <- rbind(alertas, data.frame(
          ID = "H-01",
          Regra = "Salto Lógico Sanitário/Uso",
          Variavel = "ALB008/ALB009",
          Valor = paste0("ALB008=", alb008[idx_violacao][i], ", ALB009=", alb009[idx_violacao][i]),
          Tipo = "Erro de Fluxo",
          Mensagem = "Sem casa de banho mas uso exclusivo preenchido.",
          Registo = as.character(reg_detalhe[[id_col]][i]),
          stringsAsFactors = FALSE
        ))
      }
    }
  }
  
  # --- Regra H-02: Proprietário (ALB002=1) com paredes precárias em zona urbana ---
  if ("ALB002" %in% names(dados_alojamento) && "ALB004" %in% names(dados_alojamento)) {
    alb002 <- safe_col(dados_alojamento, "ALB002")
    alb004 <- safe_col(dados_alojamento, "ALB004")
    milieu <- safe_col(dados_alojamento, "MILIEU")
    
    # Paredes precárias: ALB004 = 1 (Krintim/Palha), 6 (Contraplacado), 7 (Cartão)
    paredes_precarias <- c("1", "6", "7")
    idx_incons <- !is.na(alb002) & alb002 == "1" &
                  !is.na(alb004) & alb004 %in% paredes_precarias &
                  !is.na(milieu) & milieu == "1"  # Urbano
    
    n_incons <- sum(idx_incons)
    if (n_incons > 0) {
      alertas <- rbind(alertas, data.frame(
        ID = "H-02",
        Regra = "Inconsistência Socioeconómica",
        Variavel = "ALB002/ALB004",
        Valor = paste0(n_incons, " proprietários com paredes precárias em zona urbana"),
        Tipo = "Alerta",
        Mensagem = paste0(n_incons, " alojamentos: proprietário (ALB002=1) com paredes precárias (ALB004=", paste(paredes_precarias, collapse="/"), ") em zona urbana. Investigar erro ou pobreza extrema."),
        Registo = paste0(n_incons, " registos"),
        stringsAsFactors = FALSE
      ))
    }
  }
  
  resumo <- data.frame(
    Métrica = c("Total de Alertas", "Erros de Fluxo", "Alertas Socioeconómicos"),
    Valor = c(nrow(alertas), sum(alertas$Tipo == "Erro de Fluxo"), sum(alertas$Tipo == "Alerta")),
    stringsAsFactors = FALSE
  )
  
  return(list(alertas = alertas, resumo = resumo, modulo = "Domicílios e Habitação"))
}

# =========================================================================
# MÓDULO 3: Validação Demográfica e Listagem (Tabela A)
# =========================================================================
validacao_demografica <- function(dados_individuo, dicionario_df) {
  # Filtro metodológico:
  # - somente questionários completos/finalizados;
  # - somente indivíduo em alojamentos particulares/comuns: INACOL = 0;
  # - somente população residente: IND0040 = 1;
  # - remover variáveis INU.
  dados_individuo <- preparar_base_individuo_validacao_local(dados_individuo)


  alertas <- data.frame(
    ID = character(),
    Regra = character(),
    Variavel = character(),
    Valor = character(),
    Tipo = character(),
    Mensagem = character(),
    Registo = character(),
    stringsAsFactors = FALSE
  )
  
  if (is.null(dados_individuo) || nrow(dados_individuo) == 0) {
    return(list(alertas = alertas, resumo = data.frame(Métrica = "Sem dados", Valor = "-"), modulo = "Demográfica e Listagem"))
  }
  
  ind0060 <- safe_col(dados_individuo, "IND0060")   # Parentesco
  ind0030 <- safe_col(dados_individuo, "IND0030")   # Sexo
  ind0082 <- safe_col(dados_individuo, "IND0082")   # Idade
  ind0070 <- safe_col(dados_individuo, "IND0070")   # Data nascimento
  ind0040 <- safe_col(dados_individuo, "IND0040")   # Residência
  ind0050 <- safe_col(dados_individuo, "IND0050")   # Presença
  
  # --- Regra D-01: Cônjuge mesmo sexo que chefe ---
  if ("IND0060" %in% names(dados_individuo) && "IND0030" %in% names(dados_individuo)) {
    # Identificar chefes
    idx_chefes <- !is.na(ind0060) & ind0060 == "1"
    idx_conjuges <- !is.na(ind0060) & ind0060 == "2"
    
    # Precisamos do agregado para cruzar chefe e cônjuge
    agg_col <- NULL
    for (col_cand in c("AFA000", "AFH000", "agregado_id", "id_agregado")) {
      if (col_cand %in% names(dados_individuo)) {
        agg_col <- col_cand
        break
      }
    }
    
    if (!is.null(agg_col)) {
      # Para cada agregado com chefe e cônjuge
      agregados_com_chefe <- dados_individuo[[agg_col]][idx_chefes]
      agregados_com_conjuge <- dados_individuo[[agg_col]][idx_conjuges]
      agregados_mistos <- intersect(agregados_com_chefe, agregados_com_conjuge)
      
      n_mesmo_sexo <- 0
      for (agg in agregados_mistos) {
        idx_agg <- dados_individuo[[agg_col]] == agg
        sexo_chefe <- ind0030[idx_agg & idx_chefes]
        sexo_conjuge <- ind0030[idx_agg & idx_conjuges]
        if (length(sexo_chefe) == 1 && length(sexo_conjuge) == 1 &&
            !is.na(sexo_chefe) && !is.na(sexo_conjuge) && sexo_chefe == sexo_conjuge) {
          n_mesmo_sexo <- n_mesmo_sexo + 1
          if (n_mesmo_sexo <= 10) {
            alertas <- rbind(alertas, data.frame(
              ID = "D-01",
              Regra = "Cônjuge mesmo sexo que Chefe",
              Variavel = "IND0060/IND0030",
              Valor = paste0("Sexo chefe=", sexo_chefe, ", Sexo cônjuge=", sexo_conjuge),
              Tipo = "Alerta Amarelo",
              Mensagem = "Cônjuge e chefe do mesmo sexo. Verificar se é união homoafetiva ou erro de digitação.",
              Registo = as.character(agg),
              stringsAsFactors = FALSE
            ))
          }
        }
      }
      if (n_mesmo_sexo > 10) {
        alertas <- rbind(alertas, data.frame(
          ID = "D-01",
          Regra = "Cônjuge mesmo sexo que Chefe",
          Variavel = "IND0060/IND0030",
          Valor = paste0(n_mesmo_sexo, " agregados com mesmo sexo"),
          Tipo = "Alerta Amarelo",
          Mensagem = paste0(n_mesmo_sexo, " agregados com cônjuge e chefe do mesmo sexo. Verificar erro de digitação ou união homoafetiva."),
          Registo = paste0(n_mesmo_sexo, " agregados"),
          stringsAsFactors = FALSE
        ))
      }
    }
  }
  
  # --- Regra D-02: Chefe de agregado < 12 anos ---
  if ("IND0060" %in% names(dados_individuo) && "IND0082" %in% names(dados_individuo)) {
    idade_num <- suppressWarnings(as.numeric(ind0082))
    idx_chefe_menor <- !is.na(ind0060) & ind0060 == "1" & !is.na(idade_num) & idade_num < 12
    n_chefe_menor <- sum(idx_chefe_menor)
    
    if (n_chefe_menor > 0) {
      idades_chefe <- idade_num[idx_chefe_menor]
      alertas <- rbind(alertas, data.frame(
        ID = "D-02",
        Regra = "Chefe de Agregado < 12 anos",
        Variavel = "IND0060/IND0082",
        Valor = paste0(n_chefe_menor, " chefes < 12 anos (idades: ", paste(unique(idades_chefe), collapse=", "), ")"),
        Tipo = "Alerta Vermelho",
        Mensagem = paste0(n_chefe_menor, " indivíduos listados como chefe (IND0060=1) com idade < 12 anos. Impossibilidade jurídica/social. Verificar se órfão chefe de agregado ou erro."),
        Registo = paste0(n_chefe_menor, " registos"),
        stringsAsFactors = FALSE
      ))
    }
  }
  
  # --- Regra D-03: Impossibilidade biológica (Mãe-Filho diferença < 10 anos) ---
  if ("IND0060" %in% names(dados_individuo) && "IND0030" %in% names(dados_individuo) && "IND0082" %in% names(dados_individuo)) {
    agg_col <- NULL
    for (col_cand in c("AFA000", "AFH000", "agregado_id", "id_agregado")) {
      if (col_cand %in% names(dados_individuo)) { agg_col <- col_cand; break }
    }
    
    if (!is.null(agg_col)) {
      idade_num <- suppressWarnings(as.numeric(ind0082))
      idx_maes <- !is.na(ind0060) & ind0060 == "6" & !is.na(ind0030) & ind0030 == "2" & !is.na(idade_num)
      idx_filhos <- !is.na(ind0060) & ind0060 %in% c("3", "5") & !is.na(idade_num)
      
      agregados_maes <- dados_individuo[[agg_col]][idx_maes]
      agregados_filhos <- dados_individuo[[agg_col]][idx_filhos]
      agregados_com_ambos <- intersect(agregados_maes, agregados_filhos)
      
      n_impossivel <- 0
      for (agg in agregados_com_ambos) {
        idx_agg <- dados_individuo[[agg_col]] == agg
        idade_mae <- idade_num[idx_agg & idx_maes]
        idades_filhos <- idade_num[idx_agg & idx_filhos]
        
        for (im in idade_mae) {
          for (ifilho in idades_filhos) {
            if (!is.na(im) && !is.na(ifilho) && (im - ifilho) < 10) {
              n_impossivel <- n_impossivel + 1
              if (n_impossivel <= 10) {
                alertas <- rbind(alertas, data.frame(
                  ID = "D-03",
                  Regra = "Impossibilidade Biológica Mãe-Filho",
                  Variavel = "IND0082/IND0060",
                  Valor = paste0("Idade mãe=", im, ", Idade filho=", ifilho, " (dif=", im-ifilho, ")"),
                  Tipo = "Bloqueio (Hard)",
                  Mensagem = paste0("Mãe (", im, " anos) com filho (", ifilho, " anos): diferença < 10 anos. Impossibilidade biológica."),
                  Registo = as.character(agg),
                  stringsAsFactors = FALSE
                ))
              }
            }
          }
        }
      }
      if (n_impossivel > 10) {
        alertas <- rbind(alertas, data.frame(
          ID = "D-03",
          Regra = "Impossibilidade Biológica Mãe-Filho",
          Variavel = "IND0082/IND0060",
          Valor = paste0(n_impossivel, " violações"),
          Tipo = "Bloqueio (Hard)",
          Mensagem = paste0(n_impossivel, " casos de mãe com idade < 10 anos do filho. Rejeitar questionário até correção."),
          Registo = paste0(n_impossivel, " registos"),
          stringsAsFactors = FALSE
        ))
      }
    }
  }
  
  # --- Regra D-04: Consistência Data Nascimento vs Idade ---
  if ("IND0073" %in% names(dados_individuo) && "IND0082" %in% names(dados_individuo)) {
    ano_nasc <- suppressWarnings(as.numeric(safe_col(dados_individuo, "IND0073")))
    idade_decl <- suppressWarnings(as.numeric(ind0082))
    ano_censo <- 2026  # Ano de referência do censo
    
    idade_calc <- ano_censo - ano_nasc
    diferenca <- abs(idade_calc - idade_decl)
    
    idx_incons <- !is.na(ano_nasc) & !is.na(idade_decl) & diferenca > 1
    n_incons <- sum(idx_incons)
    
    if (n_incons > 0) {
      perc_incons <- round(n_incons / sum(!is.na(ano_nasc) & !is.na(idade_decl)) * 100, 1)
      alertas <- rbind(alertas, data.frame(
        ID = "D-04",
        Regra = "Consistência Data/Idade",
        Variavel = "IND0073/IND0082",
        Valor = paste0(n_incons, " inconsistências (", perc_incons, "%)"),
        Tipo = "Alerta",
        Mensagem = paste0(n_incons, " indivíduos (", perc_incons, "%) com Ano Nasc - Idade inconsistente (diferença > 1 ano). Confirmar com informante."),
        Registo = paste0(n_incons, " registos"),
        stringsAsFactors = FALSE
      ))
    }
  }
  
  # --- Regra D-05: Dois chefes no mesmo agregado ---
  if ("IND0060" %in% names(dados_individuo)) {
    agg_col <- NULL
    for (col_cand in c("AFA000", "AFH000", "agregado_id", "id_agregado")) {
      if (col_cand %in% names(dados_individuo)) { agg_col <- col_cand; break }
    }
    
    if (!is.null(agg_col)) {
      idx_chefes <- !is.na(ind0060) & ind0060 == "1"
      chefes_por_agg <- dados_individuo[[agg_col]][idx_chefes]
      duplos <- names(which(table(chefes_por_agg) > 1))
      n_duplos <- length(duplos)
      
      if (n_duplos > 0) {
        alertas <- rbind(alertas, data.frame(
          ID = "D-05",
          Regra = "Dois Chefes no Mesmo Agregado",
          Variavel = "IND0060",
          Valor = paste0(n_duplos, " agregados com 2+ chefes"),
          Tipo = "Alerta Vermelho",
          Mensagem = paste0(n_duplos, " agregados com mais de um chefe (IND0060=1). Apenas 1 chefe permitido por agregado."),
          Registo = paste0(n_duplos, " agregados"),
          stringsAsFactors = FALSE
        ))
      }
    }
  }
  
  # --- Índice de Whipple para IND0082 ---
  if ("IND0082" %in% names(dados_individuo)) {
    idade_num <- suppressWarnings(as.numeric(ind0082))
    idade_valida <- idade_num[!is.na(idade_num) & idade_num >= 23 & idade_num <= 62]
    
    if (length(idade_valida) > 50) {
      terminados_0_5 <- sum(idade_valida %% 10 %in% c(0, 5))
      total_idades <- length(idade_valida)
      whipple <- round(terminados_0_5 / total_idades * 100 / 0.2, 1)
      
      tipo_whipple <- if (whipple > 120) "Alerta Vermelho" else if (whipple > 105) "Alerta Amarelo" else "OK"
      
      if (tipo_whipple != "OK") {
        alertas <- rbind(alertas, data.frame(
          ID = "D-WH",
          Regra = "Índice de Whipple",
          Variavel = "IND0082",
          Valor = paste0("Whipple=", whipple),
          Tipo = tipo_whipple,
          Mensagem = paste0("Índice de Whipple = ", whipple, ". ", if (whipple > 120) "Acima de 120: forte atração por idades terminadas em 0 e 5. Retreino em estimação de idade recomendado." else "Ligeiramente acima do normal. Monitorizar."),
          Registo = "Todos os registos",
          stringsAsFactors = FALSE
        ))
      }
    }
  }
  
  # Contar tipos de alerta
  n_bloqueio <- sum(grepl("Bloqueio", alertas$Tipo))
  n_vermelho <- sum(grepl("Vermelho", alertas$Tipo))
  n_amarelo <- sum(grepl("Amarelo", alertas$Tipo))
  
  resumo <- data.frame(
    Métrica = c("Total de Alertas", "Bloqueios (Hard)", "Alertas Vermelhos", "Alertas Amarelos"),
    Valor = c(nrow(alertas), n_bloqueio, n_vermelho, n_amarelo),
    stringsAsFactors = FALSE
  )
  
  return(list(alertas = alertas, resumo = resumo, modulo = "Demográfica e Listagem"))
}

# =========================================================================
# MÓDULO 4: Validação de Educação e Atividade Económica (Tabela B)
# =========================================================================
validacao_educacao_economica <- function(dados_individuo, dicionario_df) {
  # Filtro metodológico:
  # - somente questionários completos/finalizados;
  # - somente indivíduo em alojamentos particulares/comuns: INACOL = 0;
  # - somente população residente: IND0040 = 1;
  # - remover variáveis INU.
  dados_individuo <- preparar_base_individuo_validacao_local(dados_individuo)


  alertas <- data.frame(
    ID = character(), Regra = character(), Variavel = character(),
    Valor = character(), Tipo = character(), Mensagem = character(),
    Registo = character(), stringsAsFactors = FALSE
  )
  
  if (is.null(dados_individuo) || nrow(dados_individuo) == 0) {
    return(list(alertas = alertas, resumo = data.frame(Métrica = "Sem dados", Valor = "-"), modulo = "Educação e Atividade Económica"))
  }
  
  ind0082 <- suppressWarnings(as.numeric(safe_col(dados_individuo, "IND0082")))
  ind0250 <- safe_col(dados_individuo, "IND0250")  # Classe que frequenta
  ind0260 <- safe_col(dados_individuo, "IND0260")  # Classe que concluiu
  ind0350 <- safe_col(dados_individuo, "IND0350")  # Trabalhou
  ind0400 <- safe_col(dados_individuo, "IND0400")  # Profissão/Ocupação
  ind0410 <- safe_col(dados_individuo, "IND0410")  # Atividade empresa
  ind0440 <- safe_col(dados_individuo, "IND0440")  # Rendimento exato
  ind0450 <- safe_col(dados_individuo, "IND0450")  # Faixa rendimento
  
  # --- Regra E-01: Idade inconsistente com classe escolar ---
  if ("IND0250" %in% names(dados_individuo) && "IND0082" %in% names(dados_individuo)) {
    # Secundário (IND0250=3) com idade < 10
    idx_e01 <- !is.na(ind0250) & ind0250 == "3" & !is.na(ind0082) & ind0082 < 10
    n_e01 <- sum(idx_e01)
    
    # Superior (IND0250=6) com idade < 16
    idx_e01b <- !is.na(ind0250) & ind0250 == "6" & !is.na(ind0082) & ind0082 < 16
    n_e01b <- sum(idx_e01b)
    
    n_total_e01 <- n_e01 + n_e01b
    if (n_total_e01 > 0) {
      alertas <- rbind(alertas, data.frame(
        ID = "E-01",
        Regra = "Inconsistência Educacional",
        Variavel = "IND0082/IND0250",
        Valor = paste0(n_e01, " Secundário<10anos, ", n_e01b, " Superior<16anos"),
        Tipo = "Bloqueio (Hard)",
        Mensagem = paste0(n_e01, " crianças em Secundário com < 10 anos e ", n_e01b, " em Superior com < 16 anos. Idade insuficiente para o nível."),
        Registo = paste0(n_total_e01, " registos"),
        stringsAsFactors = FALSE
      ))
    }
  }
  
    # --- Regra E-02: Não trabalhando pela regra RGPH4 mas Ocupação preenchida ---
  if ("IND0400" %in% names(dados_individuo)) {
    trabalhando_rgph4 <- calcular_trabalhando_rgph4_local(dados_individuo)
    ocupacao_preenchida <- !is.na(ind0400) & trimws(as.character(ind0400)) != ""
    idx_e02 <- !trabalhando_rgph4 & ocupacao_preenchida
    n_e02 <- sum(idx_e02, na.rm = TRUE)

    if (n_e02 > 0) {
      alertas <- rbind(alertas, data.frame(
        ID = "E-02",
        Regra = "Contradição Laboral",
        Variavel = "IND0350/IND0361-IND0368/IND0370/IND0400",
        Valor = paste0(n_e02, " registos sem condição de trabalhando e com Ocupação preenchida"),
        Tipo = "Alerta",
        Mensagem = paste0(n_e02, " indivíduos não classificados como trabalhando pela regra RGPH4, mas com profissão preenchida (IND0400). Verificar contradição laboral."),
        Registo = paste0(n_e02, " registos"),
        stringsAsFactors = FALSE
      ))
    }
  }
  
  # --- Regra E-03: Ocupação vs Atividade incoerente (exemplo: professor/agricultura) ---
  if ("IND0400" %in% names(dados_individuo) && "IND0410" %in% names(dados_individuo)) {
    # Profissão e atividade são campos abertos de texto — verificar se estão preenchidos
    # Esta regra requer análise qualitativa; registar casos onde ambos estão preenchidos
    idx_ambos <- !is.na(ind0400) & ind0400 != "" & !is.na(ind0410) & ind0410 != ""
    n_ambos <- sum(idx_ambos)
    
    # Verificar incoerências conhecidas por palavras-chave
    prof_lower <- tolower(as.character(ind0400))
    atv_lower <- tolower(as.character(ind0410))
    
    # Professor + Agricultura
    idx_professor_agri <- idx_ambos & grepl("professor|ensin|educ", prof_lower) & grepl("agricult|cultiv|fazend|pecu", atv_lower)
    n_prof_agri <- sum(idx_professor_agri, na.rm = TRUE)
    
    if (n_prof_agri > 0) {
      alertas <- rbind(alertas, data.frame(
        ID = "E-03",
        Regra = "Incoerência Funcional",
        Variavel = "IND0400/IND0410",
        Valor = paste0(n_prof_agri, " Professor+Agricultura"),
        Tipo = "Alerta",
        Mensagem = paste0(n_prof_agri, " casos de 'Professor/Ensino' com atividade 'Agricultura'. Verificar se é professor rural ou erro de codificação."),
        Registo = paste0(n_prof_agri, " registos"),
        stringsAsFactors = FALSE
      ))
    }
  }
  
  # --- Regra E-04: Rendimento exato vs faixa ---
  if ("IND0440" %in% names(dados_individuo) && "IND0450" %in% names(dados_individuo)) {
    rend_exato <- suppressWarnings(as.numeric(ind0440))
    faixa <- ind0450
    
    # Limites das faixas
    faixa_lim_sup <- c("0"=0, "1"=25000, "2"=50000, "3"=75000, "4"=100000,
                       "5"=150000, "6"=200000, "7"=250000, "8"=300000,
                       "9"=400000, "10"=500000, "11"=Inf, "12"=NA)
    
    idx_validos <- !is.na(rend_exato) & !is.na(faixa) & faixa %in% names(faixa_lim_sup)
    if (sum(idx_validos) > 0) {
      lim_sup <- faixa_lim_sup[as.character(faixa[idx_validos])]
      lim_sup[is.na(lim_sup)] <- Inf
      idx_e04 <- rend_exato[idx_validos] > lim_sup
      n_e04 <- sum(idx_e04, na.rm = TRUE)
      
      if (n_e04 > 0) {
        alertas <- rbind(alertas, data.frame(
          ID = "E-04",
          Regra = "Rendimento Exato > Faixa",
          Variavel = "IND0440/IND0450",
          Valor = paste0(n_e04, " valores acima da faixa declarada"),
          Tipo = "Bloqueio (Hard)",
          Mensagem = paste0(n_e04, " indivíduos com rendimento exato (IND0440) superior ao limite da faixa selecionada (IND0450). Erro matemático."),
          Registo = paste0(n_e04, " registos"),
          stringsAsFactors = FALSE
        ))
      }
    }
  }
  
  resumo <- data.frame(
    Métrica = c("Total de Alertas", "Bloqueios (Hard)", "Alertas"),
    Valor = c(nrow(alertas), sum(grepl("Bloqueio", alertas$Tipo)), sum(grepl("Alerta", alertas$Tipo))),
    stringsAsFactors = FALSE
  )
  
  return(list(alertas = alertas, resumo = resumo, modulo = "Educação e Atividade Económica"))
}

# =========================================================================
# MÓDULO 5: Fecundidade, Mortalidade e Migração (Tabela C)
# =========================================================================
validacao_fecundidade_mortalidade <- function(dados_individuo, dados_mortalidade, dados_emigracao, dicionario_df) {
  # Filtro metodológico:
  # - somente questionários completos/finalizados;
  # - somente indivíduo em alojamentos particulares/comuns: INACOL = 0;
  # - somente população residente: IND0040 = 1;
  # - remover variáveis INU.
  dados_individuo <- preparar_base_individuo_validacao_local(dados_individuo)
  dados_mortalidade <- filtrar_status_completo_local(dados_mortalidade)
  dados_emigracao <- filtrar_status_completo_local(dados_emigracao)


  alertas <- data.frame(
    ID = character(), Regra = character(), Variavel = character(),
    Valor = character(), Tipo = character(), Mensagem = character(),
    Registo = character(), stringsAsFactors = FALSE
  )
  
  # --- Regra F-01: Sexo Masculino com "Teve Filhos" = Sim ---
  if (!is.null(dados_individuo) && nrow(dados_individuo) > 0 &&
      "IND0030" %in% names(dados_individuo) && "IND0480" %in% names(dados_individuo)) {
    ind0030 <- safe_col(dados_individuo, "IND0030")
    ind0480 <- safe_col(dados_individuo, "IND0480")
    
    idx_f01 <- !is.na(ind0030) & ind0030 == "1" & !is.na(ind0480) & ind0480 == "1"
    n_f01 <- sum(idx_f01)
    
    if (n_f01 > 0) {
      alertas <- rbind(alertas, data.frame(
        ID = "F-01",
        Regra = "Erro Biológico: Homem com Filhos Nascidos Vivos",
        Variavel = "IND0030/IND0480",
        Valor = paste0(n_f01, " homens com IND0480=Sim"),
        Tipo = "Bloqueio (Hard)",
        Mensagem = paste0(n_f01, " homens (IND0030=1) com 'Teve filhos nascidos vivos'=Sim (IND0480=1). Erro biológico. Secção de fecundidade deve ser saltada para homens."),
        Registo = paste0(n_f01, " registos"),
        stringsAsFactors = FALSE
      ))
    }
  }
  
  # --- Regra F-02: Morte Materna em óbito masculino ---
  if (!is.null(dados_mortalidade) && nrow(dados_mortalidade) > 0 &&
      "MOA001" %in% names(dados_mortalidade) && "MOC002" %in% names(dados_mortalidade)) {
    moa001 <- safe_col(dados_mortalidade, "MOA001")
    moc002 <- safe_col(dados_mortalidade, "MOC002")
    
    # Masculino (MOA001=1) com morte materna (MOC002=1,2,3)
    idx_f02 <- !is.na(moa001) & moa001 == "1" & !is.na(moc002) & moc002 %in% c("1", "2", "3")
    n_f02 <- sum(idx_f02)
    
    if (n_f02 > 0) {
      alertas <- rbind(alertas, data.frame(
        ID = "F-02",
        Regra = "Morte Materna em Óbito Masculino",
        Variavel = "MOA001/MOC002",
        Valor = paste0(n_f02, " óbitos masculinos com morte materna"),
        Tipo = "Bloqueio (Hard)",
        Mensagem = paste0(n_f02, " óbitos masculinos (MOA001=1) com causa materna (MOC002=1,2,3). Mortalidade materna é exclusiva de mulheres (OMS)."),
        Registo = paste0(n_f02, " registos"),
        stringsAsFactors = FALSE
      ))
    }
  }
  
  # --- Regra EM-01: Emigração para Guiné-Bissau (país de origem) ---
  if (!is.null(dados_emigracao) && nrow(dados_emigracao) > 0 && "EMA005" %in% names(dados_emigracao)) {
    ema005 <- safe_col(dados_emigracao, "EMA005")
    # Guiné-Bissau = código que aparece como destino (erro conceitual)
    idx_em01 <- !is.na(ema005) & grepl("Guine|Bissau|GW|guine-bissau", ema005, ignore.case = TRUE)
    n_em01 <- sum(idx_em01)
    
    if (n_em01 > 0) {
      alertas <- rbind(alertas, data.frame(
        ID = "EM-01",
        Regra = "Emigração para Guiné-Bissau",
        Variavel = "EMA005",
        Valor = paste0(n_em01, " emigrantes com destino = Guiné-Bissau"),
        Tipo = "Alerta Vermelho",
        Mensagem = paste0(n_em01, " emigrantes com país de destino = Guiné-Bissau. Emigrar é sair do país. Mudança interna não é emigração. Erro conceitual."),
        Registo = paste0(n_em01, " registos"),
        stringsAsFactors = FALSE
      ))
    }
  }
  
  resumo <- data.frame(
    Métrica = c("Total de Alertas", "Bloqueios (Hard)", "Alertas Vermelhos"),
    Valor = c(nrow(alertas), sum(grepl("Bloqueio", alertas$Tipo)), sum(grepl("Vermelho", alertas$Tipo))),
    stringsAsFactors = FALSE
  )
  
  return(list(alertas = alertas, resumo = resumo, modulo = "Fecundidade, Mortalidade e Migração"))
}

