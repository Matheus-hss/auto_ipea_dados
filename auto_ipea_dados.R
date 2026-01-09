# Carregar pacotes
if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  zoo, meedr, lubridate, sidrar, rbcb,
  ipeadatar, dplyr, forecast, stats
)

# --- FUNÇÃO 1: Variação Interanual (Year-over-Year - YoY) ---
calculate_yoy <- function(series) {
  if (length(series) <= 12) return(series)
  
  val <- as.numeric(series)
  n <- length(val)
  yoy_val <- val[13:n] / val[1:(n - 12)] - 1
  
  ts_start <- c(start(series)[1] + 1, start(series)[2])
  return(ts(yoy_val, start = ts_start, frequency = 12))
}

# --- FUNÇÃO AUXILIAR: Criar DataFrame a partir de TS ---
create_df_ts <- function(ts_data, col_name) {
  if (is.null(ts_data)) return(NULL)
  df <- data.frame(date = as.Date(time(ts_data)))
  df[[col_name]] <- as.numeric(ts_data)
  return(df)
}

# --- FUNÇÃO PRINCIPAL: Coleta de dados do IPEA ---
get_ipea_data <- function() {
  message("Coletando: Dados do IPEADATA (Diversos)...")
  tryCatch({
    
    # Helper para baixar, transformar e renomear
    process_ipea <- function(code, start_date, type = "raw", custom_func = NULL, new_name = NULL) {
      raw <- try(ipeadatar::ipeadata(code = code), silent = TRUE)
      if(inherits(raw, "try-error") || is.null(raw)) return(NULL)
      
      if(!is.null(custom_func)) {
        df <- custom_func(raw)
      } else {
        tseries <- ts(raw$value, start = start_date, frequency = 12)
        
        final_ts <- switch(type,
                           "raw" = tseries,
                           "yoy" = calculate_yoy(tseries),
                           "diff" = ts(c(NA, diff(tseries)), start = start_date, frequency = 12),
                           "diff_yoy" = ts(c(NA, diff(calculate_yoy(tseries))), start = c(start_date[1]+1, start_date[2]), frequency = 12),
                           "diff_diff_yoy" = ts(c(NA, NA, diff(diff(calculate_yoy(tseries)))), start = c(start_date[1]+1, start_date[2]), frequency = 12)
        )
        df <- create_df_ts(final_ts, code)
      }
      
      if(!is.null(new_name) && !is.null(df)) {
        names(df)[names(df) == code] <- new_name
      }
      return(df)
    }
    
    # Tratamento especial do CAGED
    caged_func <- function(raw_data) {
      # Busca o novo CAGED
      novo <- ipeadatar::ipeadata(code = "CAGED12_SALDON12")
      antigo <- ipeadatar::ipeadata(code = "CAGED12_SALDO12")
      both <- bind_rows(antigo, novo)
      
      caged_a12 <- both %>%
        mutate(cumulative_12_months = zoo::rollapply(value, width = 12, FUN = sum, align = "right", fill = NA))
      
      df <- data.frame(date = caged_a12$date, caged_acum12 = caged_a12$cumulative_12_months / 10000000)
      return(df)
    }
    
    list_ipea <- list()
    list_ipea[[1]] <- process_ipea("CAGED12_SALDON12", c(2020, 01), custom_func = caged_func, new_name = "caged_acum12")
    list_ipea[[2]] <- process_ipea("ANBIMA12_TJTLN612", c(2010, 01), "raw", new_name = "ettj_6meses")#	Estrutura a termo da taxa de juros prefixada e LTN com prazo de 6 meses
    list_ipea[[3]] <- process_ipea("GM12_IBVSP12", c(2010, 01), "raw", new_name = "ibovespa")
    list_ipea[[4]] <- process_ipea("ANBIMA12_TJTLN1212", c(2010, 01), "raw", new_name = "ettj_12meses") #	Estrutura a termo da taxa de juros prefixada e LTN com prazo de 12 meses
    list_ipea[[5]] <- process_ipea("BM12_ERC12", c(2010, 01), "raw", new_name = "cambio") #Taxa de câmbio
    list_ipea[[6]] <- process_ipea("BM12_TJCDI12", c(2010, 01), "raw", new_name = "cdi") #Taxa de CDI
    list_ipea[[7]] <- process_ipea("CNC12_ICFAB12", c(2010, 01), "raw", new_name = "consumo_familias")#abaixo de 10 salarios minimos
    list_ipea[[8]] <- process_ipea("CNC12_ICEC12", c(2010, 01), "raw", new_name = "confianca_comercio")
    list_ipea[[9]] <- process_ipea("BM12_IPCAEXP1212", c(2010, 01), "raw", new_name = "expec_media_inflacao")
    list_ipea[[10]] <- process_ipea("BM12_RNDPO12", c(2010, 01), "raw", new_name = "poupanca")
    list_ipea[[11]] <- process_ipea("BM12_TJLP12", c(2010, 01), "raw", new_name = "tjlp")
    list_ipea[[12]] <- process_ipea("BM12_TJOVER12", c(2010, 01), "raw", new_name = "juros_over") #Taxa de juros - Over / Selic - acumulada no mês
    list_ipea[[13]] <- process_ipea("BM12_TJTBF12", c(2010, 01), "raw", new_name = "taxa_basica_financeira")
    list_ipea[[14]] <- process_ipea("BM12_TJTR12", c(2010, 01), "raw", new_name = "taxa_referencial")
    list_ipea[[15]] <- process_ipea("BM12_DEXSPY12", c(2010, 01), "raw", new_name = "divida_externa_liquida")
    list_ipea[[16]] <- process_ipea("BM12_DINSPY12", c(2010, 01), "raw", new_name = "divida_interna_liquida")
    list_ipea[[17]] <- process_ipea("BM12_NFSPPYS12", c(2010, 01), "raw", new_name = "nfsp_resultado_nominal")
    list_ipea[[18]] <- process_ipea("BM12_NFSPPNAS12", c(2010, 01), "raw", new_name = "nfsp_resultado_primario")
    list_ipea[[19]] <- process_ipea("BM12_TPFOVERMA12", c(2010, 01), "raw", new_name = "divida_mobiliaria_federal")
    list_ipea[[20]] <- process_ipea("BM12_CCA12", c(2010, 01), "raw", new_name = "concessao_credito_total")
    list_ipea[[21]] <- process_ipea("BM12_CCAPF12", c(2010, 01), "raw", new_name = "concessao_credito_pf")
    list_ipea[[22]] <- process_ipea("BM12_CCAPJ12", c(2010, 01), "raw", new_name = "concessao_credito_pj")
    list_ipea[[23]] <- process_ipea("BM12_CIN12", c(2010, 01), "raw", new_name = "inadimplencia_credito_total")
    list_ipea[[24]] <- process_ipea("BM12_CINPF12", c(2010, 01), "raw", new_name = "inadimplencia_credito_pf")
    list_ipea[[25]] <- process_ipea("BM12_CINPJ12", c(2010, 01), "raw", new_name = "inadimplencia_credito_pj")
    list_ipea[[26]] <- process_ipea("CNC12_PEICRC12", c(2010, 01), "raw", new_name = "familias_endividadas")
    
    list_ipea <- list_ipea[!sapply(list_ipea, is.null)]
    
    return(Reduce(function(df1, df2) merge(df1, df2, by = "date", all = TRUE), list_ipea))
    
  }, error = function(e) {
    warning(paste("Erro no IPEADATA:", e$message))
    return(NULL)
  })
}
# Coleta os dados do IPEA
df_ipea <- get_ipea_data()
