# Reprinted with permission from
# Clinical and Laboratory Standards Institute from:
# CLSI. User Verification of Precision and Estimation of Bias.
# 3rd ed. CLSI guideline EP15. Wayne, PA:
# Clinical and Laboratory Standards Institute; 2014.
#
# Permission granted by CLSI on December 9, 2026.
# Restricted to non-commercial academic purposes
# or regulatory submissions.

# ---- Grubbs ----
# Criar vetor de N (1 a 100)

N <- 1:100

# Criar vetor com os valores de G (N/A como NA)
G_values <- c(
  NA, NA, 1.155, 1.496, 1.764, 1.973, 2.139, 2.274, 2.387, 2.482,
  2.564, 2.636, 2.699, 2.755, 2.806, 2.852, 2.894, 2.932, 2.968, 3.001,
  3.031, 3.060, 3.087, 3.112, 3.135, 3.158, 3.179, 3.199, 3.218, 3.236,
  3.253, 3.270, 3.286, 3.301, 3.316, 3.330, 3.343, 3.356, 3.369, 3.381,
  3.392, 3.404, 3.415, 3.425, 3.435, 3.445, 3.455, 3.464, 3.474, 3.482,
  3.491, 3.500, 3.508, 3.516, 3.524, 3.531, 3.539, 3.546, 3.553, 3.560,
  3.567, 3.573, 3.580, 3.586, 3.592, 3.598, 3.604, 3.610, 3.616, 3.622,
  3.627, 3.633, 3.638, 3.643, 3.648, 3.653, 3.658, 3.663, 3.668, 3.673,
  3.678, 3.682, 3.687, 3.691, 3.695, 3.700, 3.704, 3.708, 3.712, 3.716,
  3.720, 3.724, 3.728, 3.732, 3.736, 3.740, 3.743, 3.747, 3.750, 3.754
)

# Criar data frame
df_grubbs <- data.frame(
  N = N,
  Gcrit = G_values
)

# ---- UVL factors para a repetibilidade ----
UVL_Factors <- data.frame(
  DF = 5:34,
  `1` = c(1.49, 1.45, 1.42, 1.39, 1.37, 1.35, 1.34, 1.32, 1.31, 1.30, 1.29, 1.28, 1.27, 1.27, 1.26, 1.25, 1.25, 1.24, 1.24, 1.23, 1.23, 1.22, 1.22, 1.22, 1.21, 1.21, 1.20, 1.20, 1.20, 1.20),
  `2` = c(1.60, 1.55, 1.51, 1.48, 1.45, 1.43, 1.41, 1.39, 1.38, 1.37, 1.35, 1.34, 1.33, 1.32, 1.31, 1.31, 1.30, 1.29, 1.29, 1.28, 1.28, 1.27, 1.26, 1.26, 1.26, 1.25, 1.25, 1.24, 1.24, 1.24),
  `3` = c(1.66, 1.61, 1.56, 1.53, 1.50, 1.47, 1.45, 1.43, 1.42, 1.40, 1.39, 1.38, 1.36, 1.35, 1.34, 1.34, 1.33, 1.32, 1.31, 1.31, 1.30, 1.30, 1.29, 1.28, 1.28, 1.27, 1.27, 1.27, 1.26, 1.26),
  `4` = c(1.71, 1.65, 1.60, 1.56, 1.53, 1.50, 1.48, 1.46, 1.44, 1.42, 1.41, 1.40, 1.39, 1.37, 1.36, 1.36, 1.35, 1.34, 1.33, 1.32, 1.32, 1.31, 1.31, 1.30, 1.30, 1.29, 1.29, 1.28, 1.28, 1.27),
  `5` = c(1.74, 1.67, 1.62, 1.58, 1.55, 1.52, 1.50, 1.48, 1.46, 1.44, 1.43, 1.41, 1.40, 1.39, 1.38, 1.37, 1.36, 1.35, 1.35, 1.34, 1.33, 1.32, 1.32, 1.31, 1.31, 1.30, 1.30, 1.29, 1.29, 1.28),
  `6` = c(1.76, 1.70, 1.65, 1.60, 1.57, 1.54, 1.52, 1.49, 1.47, 1.46, 1.44, 1.43, 1.41, 1.40, 1.39, 1.38, 1.37, 1.36, 1.36, 1.35, 1.34, 1.34, 1.33, 1.32, 1.32, 1.31, 1.31, 1.30, 1.30, 1.29)
)

# ---- tabelas para graus de liberdade WL ----
# Data frame para 5 dias
df_5_dias <- data.frame(
  claims_ratio = c(2.74, 2.06, 1.78, 1.62, 1.51, 1.43, 1.37, 1.32, 1.28, 1.24, 1.21, 1.19, 1.16, 1.14, 1.12, 1.10, 1.08, 1.05, 1.03, 1.00),
  dfWL = c(5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24)
)

# Data frame para 6 dias
df_6_dias <- data.frame(
  claims_ratio = c(3.02, 2.25, 1.93, 1.74, 1.62, 1.52, 1.46, 1.40, 1.35, 1.32, 1.28, 1.25, 1.23, 1.20, 1.18, 1.16, 1.14, 1.12, 1.11, 1.09, 1.07, 1.05, 1.03, 1.00),
  dfWL = c(6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29)
)

# Data frame para 7 dias
df_7_dias <- data.frame(
  claims_ratio = c(3.27, 2.42, 2.06, 1.85, 1.71, 1.61, 1.54, 1.48, 1.42, 1.38, 1.35, 1.31, 1.29, 1.26, 1.24, 1.22, 1.20, 1.18, 1.16, 1.14, 1.13, 1.11, 1.10, 1.08, 1.07, 1.05, 1.03, 1.00),
  dfWL = c(7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33, 34)
)

# ---- Vetores auxiliares para calculo Cvwl ----
SD_ISD1 <- numeric()
SD_ISD2 <- numeric()
SD_ISD3 <- numeric()

SD_intra_ISD1 <- numeric()
SD_intra_ISD2 <- numeric()
SD_intra_ISD3 <- numeric()



# ---- Grubbs ----
Grubbs <- function(df, df_grubbs = NULL) {
  # Filtra apenas os dados de amostras (Tipo == "Amostra")
  dados_amostras <- df[df$Tipo == "Amostra", ]
  
  # Obter todas as amostras únicas
  amostras <- unique(dados_amostras$Amostra)
  
  # Inicializar um data frame para os resultados
  resultados_df <- data.frame(
    Amostra = character(),
    Outliers = integer(),
    stringsAsFactors = FALSE
  )
  
  # Percorrer todas as amostras
  for (amostra_atual in amostras) {
    # Obter os valores para a amostra atual
    valores <- dados_amostras[dados_amostras$Amostra == amostra_atual, "Valor"]
    
    # Verifica se há mais de um valor para aplicar o teste de Grubbs
    if (length(valores) <= 1) {
      cat("⚠️ Nao há dados suficientes para a amostra", amostra_atual, "\n")
      resultados_df <- rbind(resultados_df, data.frame(Amostra = amostra_atual, Outliers = NA))
      next
    }
    
    # Calcular a média, desvio padrao e G observado
    media <- mean(valores)
    desvio <- sd(valores)
    dif_max <- max(abs(valores - media))
    G_observado <- dif_max / desvio
    n <- length(valores)
    
    # Inicializar contagem de outliers
    outlier_flag <- NA
    
    # Verificar o valor crítico de Grubbs
    if (!is.null(df_grubbs)) {
      Gcritico <- df_grubbs$Gcrit[df_grubbs$N == n]
      
      if (length(Gcritico) == 1) {
        outlier_flag <- as.integer(G_observado > Gcritico)
      } else {
        cat("⚠️ Valor crítico nao encontrado para n =", n, "na amostra", amostra_atual, "\n")
      }
    } else {
      cat("⚠️ Tabela de valores críticos nao fornecida\n")
    }
    
    # Adicionar ao data frame de resultados
    resultados_df <- rbind(resultados_df, data.frame(
      Amostra = amostra_atual,
      Outliers = outlier_flag
    ))
  }
  
  return(resultados_df)
}

# ---- Remover outliers ----
remover_outliers_grubbs <- function(df, df_grubbs) {
  # Filtra apenas os dados do tipo Amostra
  dados_amostras <- df[df$Tipo == "Amostra", ]
  
  # Obter todas as amostras únicas
  amostras <- unique(dados_amostras$Amostra)
  
  # Data frame de saída (cópia do original)
  df_limpo <- df
  
  for (amostra_atual in amostras) {
    # Obter os índices e os valores da amostra atual
    idx_amostra <- which(df$Tipo == "Amostra" & df$Amostra == amostra_atual)
    valores <- df$Valor[idx_amostra]
    
    # Apenas se houver mais de um valor
    if (length(valores) <= 1) next
    
    media <- mean(valores)
    desvio <- sd(valores)
    dif_max <- max(abs(valores - media))
    G_observado <- dif_max / desvio
    n <- length(valores)
    
    Gcritico <- df_grubbs$Gcrit[df_grubbs$N == n]
    
    if (length(Gcritico) == 1 && G_observado > Gcritico) {
      # Identificar o índice do outlier
      idx_outlier_local <- which.max(abs(valores - media))
      idx_outlier_global <- idx_amostra[idx_outlier_local]
      
      # Remover do data frame original
      df_limpo <- df_limpo[-idx_outlier_global, ]
      
      #cat("\ud83d\udca5 Outlier removido da amostra", amostra_atual, " (linha", idx_outlier_global, ")\n")
    }
  }
  
  return(df_limpo)
}

# ---- Funcao calcular_medias_amostras() ----
calcular_medias_amostras <- function(dados_simulados, dados_cv) {
  
  # Identificar as amostras únicas (excluindo QC)
  amostras_unicas <- unique(dados_simulados$Amostra[dados_simulados$Tipo == "Amostra"])
  
  # Inicializar vetores para guardar resultados
  medias <- numeric(length(amostras_unicas))
  CVr_esperado <- numeric(length(amostras_unicas))
  CVwl_esperado <- numeric(length(amostras_unicas))
  
  # Ciclo pelas amostras
  for (i in seq_along(amostras_unicas)) {
    amostra <- amostras_unicas[i]
    
    # Filtrar valores apenas dessa amostra e do tipo "Amostra"
    valores <- dados_simulados$Valor[dados_simulados$Amostra == amostra & dados_simulados$Tipo == "Amostra"]
    
    # Calcular média
    media <- mean(valores)
    medias[i] <- media
    
    # Calcular CVs esperados
    cv_df <- cv_esperado(dados_cv, media)
    CVr_esperado[i] <- cv_df$CVr_esperado[1]
    CVwl_esperado[i] <- cv_df$CVwl_esperado[1]
  }
  
  # Criar data frame final
  resultado <- data.frame(
    Amostra = amostras_unicas,
    Media_Valor = medias,
    CVr_esperado = CVr_esperado,
    CVwl_esperado = CVwl_esperado
  )
  
  return(resultado)
}

# ---- avaliar_precisao_EP15() ----
avaliar_precisao_EP15 <- function(df) {
  # Determinar número de dias únicos e de replicacões por dia
  dias_unicos <- length(unique(df$Dia))
  reps_por_dia <- length(df$Valor) / dias_unicos
  N_total <- nrow(df)
  
  # ANOVA
  modelo <- aov(Valor ~ factor(Dia), data = df)
  resumo_anova <- summary(modelo)[[1]]
  
  MS_entre <- resumo_anova["factor(Dia)", "Mean Sq"]
  MS_dentro <- resumo_anova["Residuals", "Mean Sq"]
  
  n0 <- N_total / dias_unicos
  
  #VB <- (MS_entre - MS_dentro) / n0
  VB <- max(0, (MS_entre - MS_dentro) / n0)
  Vw <- MS_dentro
  
  media_global <- mean(df$Valor)
  Sr <- sqrt(Vw)
  Swl <- sqrt(VB + Vw)
  
  CV_Sr <- Sr / media_global * 100
  CV_Swl <- Swl / media_global * 100
  
  # Criar data.frame com os resultados
  resultados_df <- data.frame(
    N = N_total,
    MS1_Between = round(MS_entre, 2),
    MS2_Within = round(MS_dentro, 2),
    n0 = round(n0, 2),
    VB_between = round(VB, 2),
    Vw_within = round(Vw, 2),
    G_med = round(media_global, 1),
    Sr = round(Sr, 2),
    #CV_Sr = round(CV_Sr, 1)/100,
    Swl = round(Swl, 2),
    #CV_Swl = round(CV_Swl, 1)/100
    CV_Sr = CV_Sr,
    CV_Swl = CV_Swl
  )
  
  return(resultados_df)
}

# ---- calcular_cv_anova ----
calcular_cv_anova <- function(dados_simulados) {
  # Inicializar listas para armazenar os resultados
  amostras_list <- list()
  cv_swl_list <- list()
  cv_sr_list <- list()
  
  # Iterar sobre cada amostra
  amostras <- unique(dados_simulados$Amostra)
  for (amostra in amostras) {
    # Filtrar dados para a amostra atual
    dados_filtrados <- subset(dados_simulados, Amostra == amostra & Tipo == "Amostra")
    
    # Realizar a ANOVA - Avalia a precisao
    R_Anova <- avaliar_precisao_EP15(dados_filtrados)
    
    # Armazenar resultados
    amostras_list[[amostra]] <- amostra
    cv_swl_list[[amostra]] <- R_Anova$CV_Swl
    cv_sr_list[[amostra]] <- R_Anova$CV_Sr
  }
  
  # Criar data frame com os resultados
  resultados_anova <- data.frame(
    Amostra = unlist(amostras_list),
    CV_Swl = unlist(cv_swl_list),
    CV_Sr = unlist(cv_sr_list),
    stringsAsFactors = FALSE
  )
  
  return(resultados_anova)
}

# ---- Degrees Fredom repetibility ----
calcular_DFr <- function(df) {
  
  # Número total de resultados (N)
  N <- nrow(df)
  
  # Número de dias distintos (k)
  k <- length(unique(df$Dia))
  
  # Calcular graus de liberdade
  DFr <- N - k
  
  return(DFr)
}

calcular_DFr_por_amostra <- function(dados_simulados) {
  # Filtrar apenas dados do tipo "Amostra"
  dados_amostras <- subset(dados_simulados, Tipo == "Amostra")
  
  # Obter todas as amostras únicas
  amostras <- unique(dados_amostras$Amostra)
  
  # Inicializar lista para guardar os resultados
  lista_resultados <- list()
  
  # Loop por cada amostra
  for (amostra in amostras) {
    dados_filtrados <- subset(dados_amostras, Amostra == amostra)
    
    DFr <- calcular_DFr(dados_filtrados)  # devolve um número
    
    # Guardar resultado como data.frame com nome da amostra
    df_resultado <- data.frame(Amostra = amostra, DFr = DFr)
    
    lista_resultados[[amostra]] <- df_resultado
  }
  
  # Juntar todos os resultados num único data frame
  DFr_total <- do.call(rbind, lista_resultados)
  
  return(DFr_total)
}

# ---- Upper verification Limit repetibility ----
obter_fator_UVL <- function(n_amostras, df, UVL_Factors) {
  # Validar número de amostras
  if (n_amostras < 1 || n_amostras > 6) {
    stop("Número de amostras deve estar entre 1 e 6.")
  }
  
  # Verificar se o df está presente na tabela
  if (!df %in% UVL_Factors$DF) {
    stop("Grau de liberdade (df) nao encontrado na tabela.")
  }
  
  # Selecionar a linha do df e a coluna correspondente ao número de amostras
  linha <- UVL_Factors[UVL_Factors$DF == df, ]
  nome_coluna <- paste0("X", n_amostras)
  fator <- linha[[nome_coluna]]
  
  return(fator)
}

calcular_UVLr_por_amostra <- function(dados_simulados, UVL_Factors) {
  # Calcular os graus de liberdade por amostra
  DFrs <- calcular_DFr_por_amostra(dados_simulados)
  
  # Calcular o número total de amostras distintas
  n_amostras <- nrow(DFrs)
  
  # Inicializar vetor para armazenar os UVLs
  UVLs <- numeric(n_amostras)
  
  # Loop sobre as amostras
  for (i in 1:n_amostras) {
    amostra <- DFrs$Amostra[i]
    df <- DFrs$DFr[i]
    
    # Obter fator UVL para esta amostra
    UVLs[i] <- obter_fator_UVL(n_amostras = n_amostras, df = df, UVL_Factors = UVL_Factors)
  }
  
  # Criar data frame com os resultados
  resultado <- data.frame(
    Amostra = DFrs$Amostra,
    UVL = UVLs
  )
  
  return(resultado)
}

# ---- Degrees of Fredom Within Laboratory ----
obter_dfWL_por_rho <- function(dias, rho) {
  # Escolher o data frame correto com base no número de dias
  df <- switch(as.character(dias),
               "5" = df_5_dias,
               "6" = df_6_dias,
               "7" = df_7_dias,
               stop("O número de dias deve ser 5, 6 ou 7.")
  )
  
  # Calcular a diferenca absoluta entre o rho e cada claims_ratio
  diferencas <- abs(df$claims_ratio - rho)
  
  # Encontrar a posicao da menor diferenca
  indice_min <- which.min(diferencas)
  
  # Retornar o valor correspondente de dfWL
  return(df$dfWL[indice_min])
}

calcular_DFwl_por_amostra <- function(dados_simulados, dados_cv) {
  # Verificar número de dias distintos (corridas)
  dias <- length(unique(dados_simulados$Dia))
  
  # Calcular médias e CVs esperados para cada amostra
  CVfab <- calcular_medias_amostras(dados_simulados, dados_cv)
  
  # Calcular claims_ratio
  CVfab$Claims_ratio <- CVfab$CVwl_esperado / CVfab$CVr_esperado
  
  # Obter DFwl usando a funcao anterior
  CVfab$DFwl <- mapply(obter_dfWL_por_rho, dias = dias, rho = CVfab$Claims_ratio)
  
  # Retornar apenas Amostra e DFwl (ou o que precisares)
  return(CVfab[, c("Amostra", "DFwl")])
}

# ---- Upper Verification Limit Within Laboratory ----
calcular_UVLwl_por_amostra <- function(dados_simulados, dados_cv, UVL_Factors) {
  # Obter DFwl por amostra
  df_resultados <- calcular_DFwl_por_amostra(dados_simulados, dados_cv)
  
  # Contar o número de amostras únicas
  num_amostras <- length(unique(dados_simulados$Amostra))
  
  # Garantir que nao ultrapassa as colunas disponíveis (X1 a X6)
  if (num_amostras > 6) {
    stop("O número de amostras excede o máximo permitido (6).")
  }
  
  # Nome da coluna correspondente (X1 para 1 amostra, X2 para 2, ...)
  nome_coluna <- paste0("X", num_amostras)
  
  # Associar o valor UVL correspondente ao DFwl
  df_resultados$UVLwl <- mapply(function(df) {
    linha <- UVL_Factors[UVL_Factors$DF == df, ]
    if (nrow(linha) == 0) {
      return(NA)  # Caso nao encontre o DF
    }
    return(linha[[nome_coluna]])
  }, df_resultados$DFwl)
  
  # Retornar o resultado final
  return(df_resultados)
}

# ---- Avaliar cenários ----
avaliar_cenario_simulacao <- function(df_simulacao) {
  # Contar quantos "Fail", "Barely" e "Pass" existem nas colunas de avaliacao
  fails <- sum(df_simulacao$FabCVrUVL_eval == "Fail" | df_simulacao$FabCVwlUVL_eval == "Fail")
  barelys <- sum(df_simulacao$FabCVrUVL_eval == "Barely" | df_simulacao$FabCVwlUVL_eval == "Barely")
  passes <- sum(df_simulacao$FabCVrUVL_eval == "Pass" | df_simulacao$FabCVwlUVL_eval == "Pass")
  
  # Contar o número de amostras na simulacao
  num_amostras <- nrow(df_simulacao)
  
  # Enquadrar a simulacao nos cenários
  if (fails == 0 && barelys == 0) {
    # Todos os campos sao "Pass"
    return("C1A")
  } else if (barelys != 0 && fails == 0) {
    # Qualquer número de "Barely" e as restantes "Pass"
    return("C1B")
  } else if (num_amostras == 2 && fails == 1) {
    # Para simulacao com 2 amostras e pelo menos 1 "Fail"
    return("C2")
  } else if (num_amostras == 3 && fails >= 1 && fails <= 2) {
    # Para simulacao com 3 amostras e pelo menos 2 "Fails"
    return("C2")
  } else if (num_amostras == 2 && fails > 1) {
    # Para simulacao com 2 amostras e mais de um "Fail"
    return("C3")
  } else if (num_amostras == 3 && fails > 2) {
    # Para simulacao com 3 amostras e mais de dois "Fails"
    return("C3")
  }
}

atualizar_cenarios <- function(i, resultados) {
  # Filtrar os dados da simulacao i
  s <- subset(resultados, Simulacao == i)
  
  # Avaliar o cenário para a simulacao i
  cenario <- avaliar_cenario_simulacao(s)
  
  # Atualizar a coluna FabCV_EP15_Cenário para a simulacao i
  resultados$FabCV_EP15_Cenário[resultados$Simulacao == i] <- cenario
  
  # Retornar o df resultados atualizado
  return(resultados)
}

# ---- Fab eval ----
Fab_eval <- function(resultados, i) {
  # Iterar sobre cada linha do data frame para a simulacao 'i'
  for (row in which(resultados$Simulacao == i)) {
    # Atualizar FabCVr_eval
    if (resultados[row, "CVr_estimado"] > resultados[row, "CVr_esperado"]) {
      resultados[row, "FabCVr_eval"] <- "Fail"
    } else {
      resultados[row, "FabCVr_eval"] <- "Pass"
    }
    
    # Atualizar FabCVwl_eval
    if (resultados[row, "CVwl_estimado"] > resultados[row, "CVwl_esperado"]) {
      resultados[row, "FabCVwl_eval"] <- "Fail"
    } else {
      resultados[row, "FabCVwl_eval"] <- "Pass"
    }
  }
  return(resultados)
}
# ---- Atualizar UVL resultados ----
atualizar_UVL_resultados <- function(i, resultados, DFrs, DFwl) {
  # Filtrar apenas as linhas da simulacao i
  idx_simulacao <- resultados$Simulacao == i
  
  # Iterar pelas linhas correspondentes à simulacao
  for (j in which(idx_simulacao)) {
    amostra <- resultados$Amostra[j]
    
    # Obter UVL para CVr
    UVL_r <- DFrs$UVL[DFrs$Amostra == amostra]
    
    # Obter UVLwl para CVwl
    UVL_wl <- DFwl$UVLwl[DFwl$Amostra == amostra]
    
    # Comparacões
    CVr_est <- resultados$CVr_estimado[j]
    CVr_esp <- resultados$CVr_esperado[j]
    CVwl_est <- resultados$CVwl_estimado[j]
    CVwl_esp <- resultados$CVwl_esperado[j]
    
    # Definir o limite de "barely" (ex: 5% abaixo do limite esperado)
    limiar_barely_r <- CVr_esp * UVL_r * 0.95  # 5% abaixo do limite
    limiar_barely_wl <- CVwl_esp * UVL_wl * 0.95  # 5% abaixo do limite
    
    # Atualizar FabCVrUVL_eval
    #resultados$FabCVrUVL_eval[j] <- ifelse(CVr_est > CVr_esp * UVL_r, "Fail", "Pass")
    # Atualizar FabCVrUVL_eval
    resultados$FabCVrUVL_eval[j] <- ifelse(CVr_est > CVr_esp * UVL_r, 
                                           "Fail", 
                                           ifelse(CVr_est >= limiar_barely_r, 
                                                  "Barely", 
                                                  "Pass"))
    
    # Atualizar FabCVwlUVL_eval
    #resultados$FabCVwlUVL_eval[j] <- ifelse(CVwl_est > CVwl_esp * UVL_wl, "Fail", "Pass")
    # Atualizar FabCVwlUVL_eval
    resultados$FabCVwlUVL_eval[j] <- ifelse(CVwl_est > CVwl_esp * UVL_wl, 
                                            "Fail", 
                                            ifelse(CVwl_est >= limiar_barely_wl, 
                                                   "Barely", 
                                                   "Pass"))
  }
  
  return(resultados)
}

# ---- Atualizar ANOVA resultados ----
atualizar_ANOVA_resultados <- function(i, resultados, resultados_anova) {
  for (amostra in unique(resultados$Amostra)) {
    # Filtrar os dados de ANOVA para a amostra atual
    dados_anova <- subset(resultados_anova, Amostra == amostra)
    
    # Atualizar os valores de CVwl_estimado e CVr_estimado no data frame 'resultados'
    resultados[resultados$Simulacao == i & resultados$Amostra == amostra, "CVwl_estimado"] <- round(dados_anova$CV_Swl/100, 3)
    resultados[resultados$Simulacao == i & resultados$Amostra == amostra, "CVr_estimado"] <- round(dados_anova$CV_Sr/100, 3)
  }
  return(resultados)
}
# ---- Verification interval ----
Verification_Interval <- function(dados_simulados, resultado_cv_amostras, resultados_anova, controlos_info, amostra, limite = c("inferior", "superior")) {
  limite <- match.arg(limite)
  
  # Filtrar os dados da amostra
  dados_amostra <- subset(dados_simulados, Tipo == "Amostra" & Amostra == amostra)
  
  # Calcular número de dias e replicados por dia
  dias_distintos <- unique(dados_amostra$Dia)
  num_dias <- length(dias_distintos)
  replicados_por_dia <- aggregate(Replicado ~ Dia, data = dados_amostra, FUN = length)
  media_replicados <- mean(replicados_por_dia$Replicado)
  
  # Calcular graus de liberdade
  df <- num_dias - 1
  
  # Obter média da amostra (media)
  media <- mean(dados_amostra$Valor)
  
  # Obter os CVs esperados
  CVwl_esp <- resultado_cv_amostras$CVwl_esperado[resultado_cv_amostras$Amostra == amostra]
  CVr_esp  <- resultado_cv_amostras$CVr_esperado[resultado_cv_amostras$Amostra == amostra]
  
  # Obter os CVs estimados (ANOVA)
  CVwl_est <- resultados_anova$CV_Swl[rownames(resultados_anova) == amostra]
  CVr_est  <- resultados_anova$CV_Sr[rownames(resultados_anova) == amostra]
  
  # Determinar Swl e Sr
  Swl <- if (CVwl_esp > CVwl_est) (CVwl_esp/100) * media else (CVwl_est/100) * media
  Sr  <- if (CVr_esp  > CVr_est)  (CVr_esp/100)  * media else (CVr_est/100)  * media
  
  # Calcular erro padrao da média
  se <- sqrt((1 / num_dias) * ((Swl^2) - ((media_replicados - 1) / media_replicados) * (Sr^2)))
  
  # Calcular m (quantil t de Student)
  m <- qt(0.975, df)
  
  # Obter valor alvo (TV)
  TV <- controlos_info$Target[controlos_info$nome == amostra]
  
  # Calcular limite inferior ou superior
  if (limite == "inferior") {
    return(TV - m * se)
  } else {
    return(TV + m * se)
  }
}

# ---- Avaliar bias verificacao ----
avaliar_bias_verificacao <- function(i, resultados, dados_simulados, resultado_cv_amostras, resultados_anova, controlos_info) {
  
  # Identificar amostras únicas na simulacao i
  amostras <- unique(resultados$Amostra[resultados$Simulacao == i])
  
  for (amostra in amostras) {
    
    # Índice da linha no data frame resultados
    linha <- which(resultados$Simulacao == i & resultados$Amostra == amostra)
    
    # Verificar se Outliers == 0
    if (resultados$Outliers[linha] == 0) {
      
      # Obter média estimada da amostra
      media <- resultado_cv_amostras$Media_Valor[resultado_cv_amostras$Amostra == amostra]
      
      # Obter valor alvo
      valor_alvo <- controlos_info$Target[controlos_info$nome == amostra]
      
      # Calcular limites inferior e superior
      lim_inf <- Verification_Interval(dados_simulados, resultado_cv_amostras, resultados_anova, controlos_info, amostra, limite = "inferior")
      lim_sup <- Verification_Interval(dados_simulados, resultado_cv_amostras, resultados_anova, controlos_info, amostra, limite = "superior")
      
      # Avaliacao do bias
      bias_resultado <- if (!is.na(media) && lim_inf <= media && media <= lim_sup) "Pass" else "Fail"
      
      # Calcular viés relativo
      vies <- if (!is.na(media) && !is.na(valor_alvo)) (media / valor_alvo) - 1 else NA
      
      # Atualizar os resultados
      resultados$Valor_alvo[linha] <- round(valor_alvo, 3)
      resultados$Média[linha]      <- round(media, 3)
      resultados$Viés[linha]       <- round(vies, 3)
      resultados$Lim_inf[linha]    <- round(lim_inf, 3)
      resultados$Lim_sup[linha]    <- round(lim_sup, 3)
      resultados$Bias_eval[linha]  <- bias_resultado
      
    } else {
      # Preencher com NA caso a amostra tenha outliers
      resultados$Valor_alvo[linha] <- NA
      resultados$Média[linha] <- NA
      resultados$Viés[linha] <- NA
      resultados$Lim_inf[linha] <- NA
      resultados$Lim_sup[linha] <- NA
      resultados$Bias_eval[linha] <- "Outlier"
    }
  }
  
  return(resultados)
}
# ---- Funcao controladora dos calculos - Faz_as_contas ----
Faz_as_contas <- function(i,dados_simulados, resultados){
  # ---- Avalia CQI ----
  if ("Tipo" %in% names(dados_simulados) && isTRUE(any(dados_simulados$Tipo == "QC"))) {
    R_Westgard <- Westgard_eval(dados_simulados, controlos_info, Output = 3)
    
    if (sum(R_Westgard$Avaliacao == "Rejected") == 1) {
      
      # Determinar o último dia e o rejeitado
      ultimo_dia <- max(R_Westgard$Dia)
      dia_rejeitado <- R_Westgard$Dia[R_Westgard$Avaliacao == "Rejected"]
      
      # Remover a corrida rejeitada de dados_simulados
      dados_filtrados <- subset(dados_simulados, Dia != dia_rejeitado)
      
      # Determinar número de amostras QC por corrida
      subset_qc <- subset(dados_simulados, Tipo == "QC")
      tabela <- table(subset_qc$Dia, subset_qc$Amostra)
      valores_unicos <- unique(as.vector(tabela))
      
      if (length(valores_unicos) != 1) {
        stop("Inconsistência no número de CQs por amostra e por corrida.")
      }
      
      n_QC <- valores_unicos[1]
      
      # Simular targets para 2 dias
      targets_dia <- gerar_targets_diarios(atributos_df, dias = 2, correlacao)
      
      # Simular corrida para esses 2 dias
      corrida_completa <- gerar_replicados_correlacionados(targets_dia, atributos_df, n_reps, n_QC)
      
      # Identificar os dias simulados (devem ser dois)
      dias_simulados <- sort(unique(corrida_completa$Dia))
      
      # Isolar o 2.º dia (novo) e ajustar número do dia
      corrida_extra <- subset(corrida_completa, Dia == dias_simulados[2])
      corrida_extra$Dia <- ultimo_dia + 1
      
      # Adicionar nova corrida ao fim dos dados filtrados
      dados_simulados <- rbind(dados_filtrados, corrida_extra)
      
      R_Westgard <- Westgard_eval(dados_simulados, controlos_info, Output = 3)
      resultados <- atualizar_WR_resultados(R_Westgard , dados_simulados, resultados, i)
    } else {
      
      # print("Faz_as_contas Debug 20251031 Not 1 Rej")
      R_Westgard <- Westgard_eval(dados_simulados, controlos_info, Output = 3)
      resultados <- atualizar_WR_resultados(R_Westgard , dados_simulados, resultados, i)
    }
  } else {
    resultados <- atualizar_WR_resultados(R_Westgard_NO_QC(dados_simulados) , dados_simulados, resultados, i)
  }
  
  # ---- Verifica Outliers ----
  df_grubbs_resultado <- Grubbs(dados_simulados, df_grubbs)
  resultados <- atualizar_outliers(df_grubbs_resultado, resultados, i)
  
  if (
    all(resultados[resultados$Simulacao == i, "Outliers"] <= 1, na.rm = TRUE) &&
    sum(resultados[resultados$Simulacao == i, "Outliers"], na.rm = TRUE) <= 2
  ){
    # ---- Remove Outliers ----
    dados_simulados <- remover_outliers_grubbs(dados_simulados, df_grubbs)
    
    # ---- Estudo da precisao ----
    # Calcula alegacões de CV do fabricante por interpolacao
    resultado_cv_amostras <- calcular_medias_amostras(dados_simulados, dados_cv)
    #faz a ANOVA
    resultados_anova <- calcular_cv_anova(dados_simulados)
    
    DFr <- calcular_DFr_por_amostra(dados_simulados)
    DFrs <- calcular_UVLr_por_amostra(dados_simulados, UVL_Factors)
    #calcular_DFwl_por_amostra(dados_simulados, dados_cv)
    DFwl <- calcular_UVLwl_por_amostra(dados_simulados, dados_cv, UVL_Factors)
    
    # ---- Atualizar o data frame 'resultados' ----
    resultados <- atualizar_cvs_resultados(resultados, resultado_cv_amostras, i)
    resultados <- atualizar_ANOVA_resultados(i, resultados, resultados_anova)
    resultados <- Fab_eval(resultados, i)
    resultados <- atualizar_UVL_resultados(i, resultados, DFrs, DFwl)
    resultados <- avaliar_limites_internacionais(i, resultados, DFwl)
    resultados <- atualizar_cenarios(i, resultados)
  } else {
    cat("⚠️ Precisao NaO pode ser avaliada para a simulacao", i, "\n")
  }
  
  # ---- Estudo de Viés ----
  resultados <- avaliar_bias_verificacao(i, resultados, dados_simulados, resultado_cv_amostras, resultados_anova, controlos_info)
  
  return(resultados)
}


