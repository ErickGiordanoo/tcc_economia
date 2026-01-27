# ==============================================================================
# SCRIPT 04: CONSOLIDAÇÃO DE DADOS - RÉPLICA FIEL DE SARKISYAN (2025)
# ==============================================================================
# Cria o painel banco-município-mês para o modelo principal (Estágio 2)
# ==============================================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, readr, readxl, writexl, stringr, tidyr, here, lubridate, tidyselect)

# ==============================================================================
# 1. DEFINIR CAMINHOS E CONSTANTES
# ==============================================================================

# Inputs
caminho_estban_hhi <- here("data", "processed", "ESTBAN_HHI.rds")
caminho_betas      <- here("data", "processed", "BASE_BETAS_FINAL.rds")
caminho_pix        <- here("data", "raw", "grouped", "BASE_PIX.xlsx")
caminho_macro      <- here("data", "raw", "grouped", "BASE_MACRO.xlsx")
caminho_municipios <- here("data", "raw", "grouped", "BASE_MUNICIPIOS.xlsx")

# Output
caminho_saida      <- here("data", "processed")

# ==============================================================================
# DEFINIÇÃO DE GRANDES BANCOS - FIEL AO SARKISYAN
# ==============================================================================
# Sarkisyan (página 12): "I define large banks as banks that had more than 
# 50 million depositors as of October 2020. The two largest Brazilian banks 
# by depositor count fall under the definition – Banco do Brasil and Caixa 
# Econômica Federal."

CNPJS_GRANDES <- c("00000000", "00360305")  # BB e Caixa (CNPJs raiz de 8 dígitos)
DATA_HHI_FIXO <- "202010"                   # Outubro 2020 (pré-Pix)

# ==============================================================================
# 2. CARREGAMENTO
# ==============================================================================

print("=== SCRIPT 04: Consolidação de Dados (Réplica Fiel Sarkisyan) ===")
print("--- 1. Carregando bases... ---")

if (!file.exists(caminho_estban_hhi)) stop("ESTBAN_HHI.rds não encontrado.")
if (!file.exists(caminho_betas)) stop("BASE_BETAS_FINAL.rds não encontrado.")

base_bancaria <- readRDS(caminho_estban_hhi)
base_betas    <- readRDS(caminho_betas)

# Corte econômico racional: Betas entre -50 e +50 (evita outliers extremos)
base_betas <- base_betas %>%
  filter(abs(b_it_prazo) <= 50)

raw_pix        <- read_excel(caminho_pix)
raw_macro      <- read_excel(caminho_macro)
raw_municipios <- read_excel(caminho_municipios)

# ==============================================================================
# 3. PADRONIZAÇÃO DAS CHAVES
# ==============================================================================

print("--- 2. Padronizando chaves para merge... ---")

# Principal (ESTBAN)
df_main <- base_bancaria %>%
  rename(data = DATA_BASE, cod_mun = CODMUN_IBGE, cnpj = CNPJ)

# Betas - padronizar nomes
base_betas <- base_betas %>%
  rename(cnpj = CNPJ, data = DATA_BASE)

# Pix
df_pix <- raw_pix %>%
  rename(data = DATA_BASE, cod_mun = CODMUN_IBGE, valor_pix_mt = VR_PIX) %>%
  mutate(
    data = as.character(data),
    cod_mun = str_pad(as.character(cod_mun), 7, "left", "0")
  )

# Macro
df_macro <- raw_macro %>%
  rename(data = DATA_BASE) %>%
  mutate(data = as.character(data))

# Municípios
df_municipios <- raw_municipios %>%
  rename(
    cod_mun = CODMUN_IBGE,
    populacao_m = populacao,
    renda_per_capita_m = renda_per_capita,
    pib_per_capita_m = pib_per_capita
  ) %>%
  mutate(cod_mun = str_pad(as.character(cod_mun), 7, "left", "0")) %>%
  select(
    cod_mun, populacao_m, pib_per_capita_m, 
    renda_per_capita_m, share_populacao_rural, 
    share_populacao_feminina, share_populacao_jovem, tx_analfabeto
  )

# ==============================================================================
# 4. CRIAÇÃO DO HHI FIXO (Outubro 2020)
# ==============================================================================
# Sarkisyan: "HHIm is HHI of municipality m as of October 2020"
# Usar HHI pré-tratamento evita endogeneidade

print("--- 3. Criando HHI Fixo (Out/2020 - pré-Pix)... ---")

hhi_fixo <- df_main %>%
  filter(data == DATA_HHI_FIXO) %>% 
  distinct(cod_mun, hhi_m) %>% 
  rename(hhi_m_fixo = hhi_m) %>%
  filter(!is.na(hhi_m_fixo))

print(paste("Municípios com HHI fixo:", nrow(hhi_fixo)))

# ==============================================================================
# 5. MERGE FINAL E CRIAÇÃO DE VARIÁVEIS
# ==============================================================================

print("--- 4. Executando merge e criando variáveis... ---")

base_final <- df_main %>%
  # Joins
  left_join(hhi_fixo, by = "cod_mun") %>%
  left_join(df_pix, by = c("cod_mun", "data")) %>%
  left_join(df_macro, by = "data") %>%
  left_join(df_municipios, by = "cod_mun") %>%
  inner_join(base_betas, by = c("cnpj", "data")) %>%
  
  # ==================================================================
  # TRATAR DUPLICAÇÃO DE log_ativos_it (se existir)
  # ==================================================================
  {
    df <- .
    # Se existirem versões duplicadas, usar a primeira e remover as outras
    if ("log_ativos_it.x" %in% names(df)) {
      df <- df %>% 
        mutate(log_ativos_it = coalesce(log_ativos_it.x, log_ativos_it.y)) %>%
        select(-log_ativos_it.x, -log_ativos_it.y)
    }
    df
  } %>%
  
  # Criação de Variáveis
  mutate(
    # ==================================================================
    # VARIÁVEL DE TRATAMENTO: log(Pix)
    # Sarkisyan usa log do valor transacionado
    # ==================================================================
    log_pix_mt = log(1 + replace_na(valor_pix_mt, 0)),
    
    # ==================================================================
    # DUMMY SMALL BANK (Si)
    # Sarkisyan: Si = 1 para bancos PEQUENOS
    # Grandes = BB e Caixa (>50 milhões de depositantes)
    # ==================================================================
    Si = if_else(cnpj %in% CNPJS_GRANDES, 0, 1),
    
    # ==================================================================
    # INTERAÇÃO: Pix × Small
    # Este é o coeficiente de interesse principal (δ)
    # ==================================================================
    pix_x_Si = log_pix_mt * Si,
    
    # Controles (Logs)
    log_pib_per_capita_m   = log(pmax(pib_per_capita_m, 0) + 1),
    log_renda_per_capita_m = log(pmax(renda_per_capita_m, 0) + 1),
    log_populacao_m        = log(pmax(populacao_m, 0) + 1)
  )

# ==============================================================================
# 6. DIAGNÓSTICO
# ==============================================================================

print("")
print("=== DIAGNÓSTICO DA BASE FINAL ===")
print(paste("Total de observações:", nrow(base_final)))
print(paste("Bancos únicos:", n_distinct(base_final$cnpj)))
print(paste("Municípios únicos:", n_distinct(base_final$cod_mun)))
print(paste("Períodos únicos:", n_distinct(base_final$data)))
print("")
print("Distribuição de Si (Dummy Banco Pequeno):")
print(table(base_final$Si, useNA = "ifany"))
print("")
print("Proporção:")
print(prop.table(table(base_final$Si)))

# Verificar grandes bancos
print("")
print("CNPJs classificados como Grandes Bancos:")
grandes <- base_final %>% filter(Si == 0) %>% distinct(cnpj)
print(grandes$cnpj)

# ==============================================================================
# 7. EXPORTAÇÃO
# ==============================================================================

print("")
print("--- 5. Salvando base final... ---")

arquivo_final <- file.path(caminho_saida, "BASE_FINAL_MODELO.rds")
saveRDS(base_final, arquivo_final)

print(paste("Base salva em:", arquivo_final))
print("=== Script 04 Concluído ===")
