# ==============================================================================
# SCRIPT 03: CÁLCULO DOS BETAS - RÉPLICA FIEL DE SARKISYAN (2025)
# VERSÃO: SEM WINSORIZAÇÃO (DADOS BRUTOS)
# ==============================================================================
# METODOLOGIA EXATA (página 45 do paper):
# "I compute sensitivities of deposits to changes to central bank policy rates, 
#  Selic, in a ten-month rolling window CONTROLLING FOR BANK ASSETS AND MACRO 
#  VARIABLES."
#
# Especificação do Estágio 1:
#   Δ log(Dep)ᵢτ = βᵢₜ × ΔSelicτ + γ₁×log(Ativos)ᵢτ + γ₂×ΔMacroτ + εᵢτ
# ==============================================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, readr, readxl, tidyr, purrr, slider, here, stringr, lubridate)

# --- 1. CONFIGURAÇÃO ----------------------------------------------------------
caminho_estban_hhi <- here("data", "processed", "ESTBAN_HHI.rds")
caminho_macro      <- here("data", "raw", "grouped", "BASE_MACRO.xlsx") 
caminho_saida      <- here("data", "processed")

TAMANHO_JANELA <- 10  # Sarkisyan usa 10 meses

# --- 2. CARREGAMENTO E LIMPEZA ------------------------------------------------
print("=== SCRIPT 03: Cálculo dos Betas (Réplica Fiel Sarkisyan) ===")
print("--- 1. Carregando dados... ---")

if (!file.exists(caminho_estban_hhi)) stop("ESTBAN_HHI.rds não encontrado.")
base_estban <- readRDS(caminho_estban_hhi)
raw_macro   <- read_excel(caminho_macro)

# Função de limpeza de data
limpar_data <- function(x) { str_sub(str_remove_all(as.character(x), "[^0-9]"), 1, 6) }

# ==============================================================================
# PREPARAR BASE MACRO COM TODAS AS VARIÁVEIS
# ==============================================================================
base_macro <- raw_macro %>%
  mutate(DATA_BASE = limpar_data(DATA_BASE)) %>%
  group_by(DATA_BASE) %>%
  summarise(
    selic  = mean(as.numeric(selic), na.rm = TRUE),
    IPCA   = mean(as.numeric(IPCA), na.rm = TRUE),
    PNADC  = mean(as.numeric(PNADC), na.rm = TRUE),
    CAMBIO = mean(as.numeric(CAMBIO), na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  arrange(DATA_BASE) %>%
  fill(selic, IPCA, PNADC, CAMBIO, .direction = "down")

# --- 3. AGREGAÇÃO POR BANCO (Nível Nacional) ----------------------------------
print("--- 2. Agregando depósitos e ativos por Banco (soma nacional)... ---")

# Sarkisyan agrega no nível banco-mês (soma de todas as agências)
df_banco_mes <- base_estban %>%
  mutate(DATA_BASE = limpar_data(DATA_BASE)) %>%
  group_by(CNPJ, DATA_BASE) %>%
  summarise(
    # Soma de todas as agências do banco no país
    deposito_prazo_it = sum(deposito_prazo_itm, na.rm = TRUE),
    ativos_it         = sum(ativos_itm, na.rm = TRUE),
    .groups = 'drop'
  )

# --- 4. CALCULAR DELTAS E LOGS ------------------------------------------------
print("--- 3. Calculando variações (deltas) e logs... ---")

df_deltas <- df_banco_mes %>%
  inner_join(base_macro, by = "DATA_BASE") %>%
  group_by(CNPJ) %>%
  arrange(DATA_BASE) %>%
  mutate(
    # Log dos ativos (controle de tamanho - SARKISYAN)
    log_ativos_it = log(pmax(ativos_it, 1)),
    
    # Y: Log Growth dos depósitos
    log_prazo       = log(pmax(deposito_prazo_it, 1)),
    delta_log_prazo = log_prazo - lag(log_prazo, 1),
    
    # X principal: Variação em nível da Selic
    delta_selic = selic - lag(selic, 1),
    
    # Controles Macro em Deltas
    delta_ipca   = IPCA - lag(IPCA, 1),
    delta_pnadc  = PNADC - lag(PNADC, 1),
    delta_cambio = CAMBIO - lag(CAMBIO, 1)
  ) %>%
  ungroup() %>%
  filter(!is.na(delta_log_prazo), !is.na(delta_selic))

# --- 5. CÁLCULO DOS BETAS (JANELA MÓVEL COM CONTROLES) ------------------------
print("--- 4. Calculando betas em janela móvel de 10 meses... ---")

# Função de cálculo (Regressão Rolling)
calcular_beta_sarkisyan_fiel <- function(df) {
  # Precisa de dados suficientes na janela
  if (nrow(df) < 8) return(NA_real_)
  
  # Se Selic não variou (variância zero), retorna NA
  if (var(df$delta_selic, na.rm = TRUE) < 1e-9) return(NA_real_)
  
  tryCatch({
    # Modelo COMPLETO: ΔDep ~ ΔSelic + log(Ativos) + ΔMacro
    mod <- lm(delta_log_prazo ~ delta_selic + log_ativos_it + 
                delta_ipca + delta_pnadc + delta_cambio, 
              data = df)
    
    beta <- coef(mod)["delta_selic"]
    
    # Fallback 1: Se der erro, tenta apenas com controle de ativos
    if (is.na(beta)) {
      mod <- lm(delta_log_prazo ~ delta_selic + log_ativos_it, data = df)
      beta <- coef(mod)["delta_selic"]
    }
    
    # Fallback 2: Sem controles (último recurso)
    if (is.na(beta)) {
      mod <- lm(delta_log_prazo ~ delta_selic, data = df)
      beta <- coef(mod)["delta_selic"]
    }
    
    return(beta)
    
  }, error = function(e) {
    return(NA_real_)
  })
}

# Aplicar a função em janela móvel
base_betas <- df_deltas %>%
  group_by(CNPJ) %>%
  arrange(DATA_BASE) %>%
  mutate(
    b_it_prazo = slide_dbl(
      .x = cur_data(), 
      .f = calcular_beta_sarkisyan_fiel, 
      .before = TAMANHO_JANELA - 1, 
      .complete = FALSE 
    )
  ) %>%
  ungroup() %>%
  filter(!is.na(b_it_prazo))

base_betas_final <- base_betas %>%
  select(CNPJ, DATA_BASE, b_it_prazo)

# --- 6. RESULTADO E DIAGNÓSTICO -----------------------------------------------

print("")
print("=== DIAGNÓSTICO DOS BETAS ===")
print(paste("Total de Betas calculados:", nrow(base_betas_final)))
print(paste("Bancos únicos:", n_distinct(base_betas_final$CNPJ)))
print(paste("Períodos únicos:", n_distinct(base_betas_final$DATA_BASE)))
print("")
print("Estatísticas Descritivas dos Betas (BRUTOS):")
print(summary(base_betas_final$b_it_prazo))

# Percentis para visualização (apenas informativo)
q01 <- quantile(base_betas_final$b_it_prazo, 0.01, na.rm = TRUE)
q99 <- quantile(base_betas_final$b_it_prazo, 0.99, na.rm = TRUE)

print("")
print(paste("Percentil 1% (informativo):", round(q01, 4)))
print(paste("Percentil 99% (informativo):", round(q99, 4)))
print("NOTA: Valores abaixo de 1% ou acima de 99% foram MANTIDOS na base.")

# Salvar
arquivo_final <- file.path(caminho_saida, "BASE_BETAS_FINAL.rds")
saveRDS(base_betas_final, arquivo_final)

print("")
print(paste("Base salva em:", arquivo_final))
print("=== Script 03 Concluído ===")