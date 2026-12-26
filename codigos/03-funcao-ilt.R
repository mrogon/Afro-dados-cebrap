##############################################################################
#'Implementa o Iterative Intercensal Life Tables (ilt)
#'Baseado em Merli (1998) e na rotina STATA de Jeronimo Oliveira Muniz (UFMG)
#'
#' @param data Um data.frame. A primeira coluna deve conter o limite inferior do 
#'             grupo de idade.
#'             A segunda coluna: População no tempo 1 (t1).
#'             A terceira coluna: População no tempo 2 (t2).
#'             A quarta coluna: Média do número de óbitos no período.
#' @param interval Inteiro positivo indicando o intervalo intercensal.
#' @param census    Lógico. Se TRUE, calcula e exibe o método baseado no censo, 
#'                          de acordo com Preston (1983).
#' @param death     Lógico. Se TRUE, calcula e exibe o método de distribuição de 
#'                          mortes (Gerações Extintas), de acordo com 
#'                          Bennett and Horiuchi (1984).
#' @param iterative Lógico. Se TRUE, aplica o método iterativo com taxas 
#'                          corrigidas, de acordo com Merli (1998).
#' @param residual  Lógico. Se TRUE, calcula e exibe a migração residual por 
#'                          idade.
#' @return Uma lista contendo os data.frames das tabelas solicitadas.
#'------------------------------------------------------------------------------
#' @references:
#' Bennett, Neil G, and Shiro Horiuchi. 1984. “Mortality Estimation from 
#'   Registered Deaths in Less Developed Countries.” Demography 21 (2): 217–33
#' 
#' Merli, M Giovanna. 1998. “Mortality in Vietnam, 1979–1989.” Demography 35 
#'   (3): 345–60.
#'   
#' Muniz, Jerônimo Oliveira. 2023. “Iterative Intercensal Single-Decrement Life
#'   Tables Using Stata.” The Stata Journal 23 (3): 813–34.
#'    
#' Preston, Samuel H. 1983. “An Integrated System for Demographic Estimation 
#'   from Two Age Distributions.” Demography 20 (2): 213–26.
#'------------------------------------------------------------------------------

### INICIO DA FUNÇÃO ###
ilt <- function(data, interval, census = FALSE, death = FALSE, 
                iterative = FALSE, residual = FALSE) {
  
  df_mat <- as.matrix(data)
  st_nobs <- nrow(df_mat)
  
  n <- df_mat[2, 1] - df_mat[1, 1]
  temp <- st_nobs - 1
  
  flipud <- function(X) {
    if(is.matrix(X)) return(X[nrow(X):1, , drop = FALSE])
    return(rev(X))
  }
  
  # EQUIVALENTE EXATO AO MRELDIF DO STATA (Trata NaNs comuns como diferença 0)
  mreldif <- function(X, Y) {
    diff <- abs(X - Y)
    denom <- abs(Y) + 1e-17
    rel_diff <- diff / denom
    # Se ambos forem NaN ou NA, o STATA assume diferença 0
    rel_diff[is.na(X) & is.na(Y)] <- 0
    val <- max(rel_diff, na.rm = TRUE)
    if (is.infinite(val) || is.na(val)) return(0)
    return(val)
  }
  
  r_func <- function(b) {
    # Suprime avisos de NaNs temporários para mimetizar o comportamento silencioso do STATA
    suppressWarnings({
      di <- df_mat[, 4] * exp(n / 2 * cumsum(b))
      di[1] <- df_mat[1, 4]
      
      for (i in 3:st_nobs) {
        di[i] <- df_mat[i, 4] * exp(n / 2 * (sum(b[1:i], na.rm = TRUE) + sum(b[2:(i-1)], na.rm = TRUE)))
      }
      
      li <- rep(0, st_nobs)
      li[st_nobs] <- di[st_nobs]
      li_f <- flipud(li)
      di_f <- flipud(di)
      
      for (i in 2:st_nobs) {
        li_f[i] <- li_f[i-1] + di_f[i]
      }
      li <- flipud(li_f)
      
      Li_mat <- rep(0, st_nobs)
      for (i in 2:temp) {
        Li_mat[i] <- n * li[i+1] + n / 2 * di[i]
      }
      Li_mat[st_nobs] <- ifelse(li[st_nobs] > 0, li[st_nobs] * log10(li[st_nobs]), NA)
      Li_mat[1] <- n * li[2] + 0.78 * di[1]
      
      pi_vec <- rep(0, st_nobs)
      for (i in 1:temp) {
        pi_vec[i] <- Li_mat[i+1] / Li_mat[i]
      }
      pi_vec[temp] <- Li_mat[st_nobs] / (Li_mat[temp] + Li_mat[st_nobs])
      
      N_proji <- rep(0, st_nobs)
      for (i in 3:temp) {
        N_proji[i] <- pi_vec[i-2] * df_mat[x = i-2, 2] * pi_vec[i-1]
      }
      N_proji[st_nobs] <- (pi_vec[temp-1] * df_mat[temp-1, 2] + 
                             pi_vec[temp] * (df_mat[st_nobs, 2] + df_mat[temp, 2])) * pi_vec[temp]
      N_proji[2] <- pi_vec[1] * (df_mat[1, 2] * pi_vec[1] * exp(-n / 2 * (b[1] + b[2]) * Li_mat[1] / Li_mat[2]))
      N_proji[1] <- N_proji[2] * exp(-n / 2 * (b[1] + b[2]) * Li_mat[1] / Li_mat[2])
      
      ri <- log(N_proji / df_mat[, 2]) / interval
    })
    return(ri)
  }
  
  merli_func <- function(b) {
    r_val <- b
    tolerance <- 1
    iter_count <- 0
    while (!is.na(tolerance) && tolerance > 1e-10 && iter_count < 1000) {
      r0 <- r_val
      r_val <- r_func(r0)
      tolerance <- mreldif(r_val, r0)
      iter_count <- iter_count + 1
    }
    return(list(r = r_val, iterations = iter_count))
  }
  
  if (!census && !death && !iterative && !residual) {
    iterative <- TRUE
  }
  
  results <- list()
  age_labels <- as.character(df_mat[, 1])
  
  # -------------------- CENSUS METHOD --------------------
  if (census) {
    N_cen <- (df_mat[, 2] * df_mat[, 3])^0.5
    r_cen <- log(df_mat[, 3] / df_mat[, 2]) / interval
    S_cen <- n * (cumsum(r_cen) - r_cen) + (n / 2 * r_cen)
    L_cen <- N_cen * exp(S_cen)
    l_cen <- rep(NA, st_nobs)
    T_cen <- flipud(cumsum(flipud(L_cen)))
    for (x in 1:temp) {
      l_cen[x+1] <- (L_cen[x] + L_cen[x+1]) / (2 * n)
    }
    e_cen <- T_cen / l_cen
    
    table_1 <- data.frame(r = r_cen, S = S_cen, L = L_cen, T = T_cen, l = l_cen, e = e_cen, row.names = age_labels)
    cat("\nTable 1. Census-based method\n")
    print(round(table_1, 4))
    results$Table_1 <- table_1
  }
  
  # -------------------- DEATH-DISTRIBUTION METHOD --------------------
  suppressWarnings({
    rd <- log(df_mat[, 3] / df_mat[, 2]) / interval
    d_mat <- df_mat[, 4] * exp(n / 2 * cumsum(rd))
    d_mat[1] <- df_mat[1, 4]
    for (y in 3:st_nobs) {
      d_mat[y] <- df_mat[y, 4] * exp(n / 2 * (sum(rd[1:y]) + sum(rd[2:(y-1)])))
    }
    ld <- rep(0, st_nobs)
    ld[st_nobs] <- d_mat[st_nobs]
    ld_f <- flipud(ld)
    d_f <- flipud(d_mat)
    for (z in 2:st_nobs) {
      ld_f[z] <- ld_f[z-1] + d_f[z]
    }
    ld <- flipud(ld_f)
    Ld <- rep(0, st_nobs)
    for (x in 2:temp) {
      Ld[x] <- n * ld[x+1] + n / 2 * d_mat[x]
    }
    Ld[st_nobs] <- ifelse(ld[st_nobs] > 0, ld[st_nobs] * log10(ld[st_nobs]), NA)
    Ld[1] <- n * ld[2] + 0.78 * d_mat[1]
  })
  
  if (death) {
    Td <- flipud(cumsum(flipud(Ld)))
    ed <- Td / ld
    qd <- rep(NA, st_nobs)
    for (x in 1:temp) {
      qd[x] <- (ld[x] - ld[x+1]) / ld[x]
    }
    qd[st_nobs] <- 1
    
    table_2 <- data.frame(r = rd, d = d_mat, Ld = Ld, Td = Td, ld = ld, qd = qd, ed = ed, row.names = age_labels)
    cat("\nTable 2. Death-distribution method\n")
    print(round(table_2, 4))
    results$Table_2 <- table_2
  }
  
  # -------------------- ITERATIVE METHOD --------------------
  suppressWarnings({
    p_surv <- rep(0, st_nobs)
    for (x in 1:temp) {
      p_surv[x] <- Ld[x+1] / Ld[x]
    }
    p_surv[temp] <- Ld[st_nobs] / (Ld[temp] + Ld[st_nobs])
    
    N_proj <- rep(0, st_nobs)
    for (x in 3:temp) {
      N_proj[x] <- p_surv[x-2] * df_mat[x-2, 2] * p_surv[x-1]
    }
    N_proj[st_nobs] <- (p_surv[temp-1] * df_mat[temp-1, 2] + 
                          p_surv[temp] * (df_mat[st_nobs, 2] + df_mat[temp, 2])) * p_surv[temp]
    N_proj[2] <- p_surv[1] * (df_mat[1, 2] * p_surv[1] * exp(-n / 2 * (rd[1] + rd[2]) * Ld[1] / Ld[2]))
    N_proj[1] <- N_proj[2] * exp(-n / 2 * (rd[1] + rd[2]) * Ld[1] / Ld[2])
    
    r_c <- log(N_proj / df_mat[, 2]) / interval
    
    merli_res <- merli_func(r_c)
    ri <- merli_res$r
    it_number <- merli_res$iterations
    
    di <- df_mat[, 4] * exp(n / 2 * cumsum(ri))
    di[1] <- df_mat[1, 4]
    for (y in 3:st_nobs) {
      di[y] <- df_mat[y, 4] * exp(n / 2 * (sum(ri[1:y], na.rm = TRUE) + sum(ri[2:(y-1)], na.rm = TRUE)))
    }
    li <- rep(0, st_nobs)
    li[st_nobs] <- di[st_nobs]
    li_f <- flipud(li)
    di_f <- flipud(di)
    for (z in 2:st_nobs) {
      li_f[z] <- li_f[z-1] + di_f[z]
    }
    li <- flipud(li_f)
    Li <- rep(0, st_nobs)
    for (x in 2:temp) {
      Li[x] <- n * li[x+1] + n / 2 * di[x]
    }
    Li[st_nobs] <- ifelse(li[st_nobs] > 0, li[st_nobs] * log10(li[st_nobs]), NA)
    Li[1] <- n * li[2] + 0.78 * di[1]
    
    Ti <- flipud(cumsum(flipud(Li)))
    ei <- Ti / li
    qi <- rep(NA, st_nobs)
    for (x in 1:temp) {
      qi[x] <- (li[x] - li[x+1]) / li[x]
    }
    qi[st_nobs] <- 1
  })
  
  if (iterative) {
    table_3 <- data.frame(ri = ri, di = di, Li = Li, Ti = Ti, li = li, qi = qi, ei = ei, row.names = age_labels)
    cat("\nTable 3. Death-distribution method with corrected growth rates (iterative method)\n")
    print(round(table_3, 4))
    results$Table_3 <- table_3
    
    suppressWarnings({
      pc <- rep(0, st_nobs)
      for (x in 1:temp) {
        pc[x] <- Li[x+1] / Li[x]
      }
      pc[temp] <- Li[st_nobs] / (Li[temp] + Li[st_nobs])
      
      N_projc <- rep(NA, st_nobs)
      for (x in 3:temp) {
        N_projc[x] <- pc[x-2] * df_mat[x-2, 2] * pc[x-1]
      }
      N_projc[st_nobs] <- (pc[temp-1] * df_mat[temp-1, 2] + 
                             pc[temp] * (df_mat[st_nobs, 2] + df_mat[temp, 2])) * pc[temp]
      N_projc[2] <- pc[1] * (df_mat[1, 2] * pc[1] * exp(-n / 2 * (ri[1] + ri[2]) * Li[1] / Li[2]))
      N_projc[1] <- N_projc[2] * exp(-n / 2 * (ri[1] + ri[2]) * Li[1] / Li[2])
      
      Nc <- (df_mat[, 2] * N_projc)^0.5
      Sc <- n * (cumsum(ri) - ri) + (n / 2 * ri)
      Lc <- Nc * exp(Sc)
      Tc <- flipud(cumsum(flipud(Lc)))
      lc <- rep(NA, st_nobs)
      for (x in 1:temp) {
        lc[x+1] <- (Lc[x] + Lc[x+1]) / (2 * n)
      }
      ec <- Tc / lc
    })
    
    table_4 <- data.frame(ri = ri, Sc = Sc, Lc = Lc, Tc = Tc, lc = lc, ec = ec, row.names = age_labels)
    cat("\nTable 4. Census-based method with corrected growth rates (iterative method)\n")
    print(round(table_4, 4))
    results$Table_4 <- table_4
    cat(sprintf("\nNote: Convergence achieved after %d iterations.\n", it_number))
  }
  
  # -------------------- RESIDUAL MIGRATION --------------------
  if (residual) {
    suppressWarnings({
      pc <- rep(0, st_nobs)
      for (x in 1:temp) {
        pc[x] <- Li[x+1] / Li[x]
      }
      pc[temp] <- Li[st_nobs] / (Li[temp] + Li[st_nobs])
      
      N_projc <- rep(NA, st_nobs)
      for (x in 3:temp) {
        N_projc[x] <- pc[x-2] * df_mat[x-2, 2] * pc[x-1]
      }
      N_projc[st_nobs] <- (pc[temp-1] * df_mat[temp-1, 2] + 
                             pc[temp] * (df_mat[st_nobs, 2] + df_mat[temp, 2])) * pc[temp]
      N_projc[2] <- pc[1] * (df_mat[1, 2] * pc[1] * exp(-n / 2 * (ri[1] + ri[2]) * Li[1] / Li[2]))
      N_projc[1] <- N_projc[2] * exp(-n / 2 * (ri[1] + ri[2]) * Li[1] / Li[2])
      
      diff_val <- df_mat[, 3] - N_projc
      ratio_val <- df_mat[, 3] / N_projc
    })
    
    table_5 <- data.frame(N_t2 = df_mat[, 3], N_t2_proj = N_projc, 
                          Diff = diff_val, Ratio = ratio_val, row.names = age_labels)
    colnames(table_5) <- c("N(t2)", "N(t2)proj", "N(t2)-N(t2)proj", "N(t2)/N(t2)proj")
    cat("\nTable 5. Difference and ratio btw. observed and projected populations\n")
    print(round(table_5, 3))
    results$Table_5 <- table_5
    cat("Note: N(t2)proj uses survivorship ratios derived from Table 3.\n")
  }
  
  class(results) <- c("ilt", "list")
  return(invisible(results))
  }
### FIM DA FUNÇÃO ###
