# ==============================================================================
# SCRIPT 05: MODELAGEM ECONOMÉTRICA - RÉPLICA FIEL DA TABELA 12 (SARKISYAN 2025)
# ==============================================================================
#
# ESPECIFICAÇÃO EXATA DA TABELA 12:
#
# Colunas 1 e 3 (SEM efeitos fixos):
#   βᵢₜ = α·log Pixₘₜ + β·Smallᵢ + δ·(log Pixₘₜ × Sᵢ) + γ·HHIₘ + γXᵢₘₜ + εᵢₘₜ
#
# Colunas 2 e 4 (COM efeitos fixos):
#   βᵢₜ = α·log Pixₘₜ + δ·(log Pixₘₜ × Sᵢ) + γ·HHIₘ + γXᵢₘₜ + αᵢ + θₜ + εᵢₘₜ
#
# NOTA: A dummy "Small" é absorvida pelos efeitos fixos de banco (constante por banco)
#
# RESULTADOS ESPERADOS (Tabela 12, Time Deposits, Coluna 4):
#   - Pix:        +0.100*** → Grandes bancos perdem poder de mercado
#   - Pix×Small:  -0.042*** → Efeito é MENOR nos pequenos
#   - Efeito líquido pequenos: 0.100 - 0.042 = +0.058
#   - Interpretação: Pequenos ganham poder de mercado RELATIVO
#
# ==============================================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(fixest, dplyr, readr, tidyr, here, broom, modelsummary, tidyselect)

# ==============================================================================
# 1. CONFIGURAÇÃO
# ==============================================================================

path_entrada <- here("data", "processed", "BASE_FINAL_MODELO.rds")
path_saida   <- here("outputs", "models")

if (!dir.exists(path_saida)) dir.create(path_saida, recursive = TRUE)

# Período de Análise
DATA_INICIO <- "202011"  # Novembro 2020 (lançamento do Pix)
DATA_FIM    <- "202506"  # Ajuste conforme seus dados

# ==============================================================================
# 2. PREPARAÇÃO DOS DADOS
# ==============================================================================

print("=== SCRIPT 05: Modelagem (Réplica Fiel Tabela 12 Sarkisyan) ===")
print("--- 1. Carregando dados... ---")

if (!file.exists(path_entrada)) stop("Base final não encontrada.")
base_bruta <- readRDS(path_entrada)

print("--- 2. Preparando dados para regressão... ---")

base_regressao <- base_bruta %>%
  # ==================================================================
  # TRATAR POSSÍVEL DUPLICAÇÃO DE VARIÁVEIS (log_ativos_it.x/.y)
  # ==================================================================
  {
    df <- .
    if ("log_ativos_it.x" %in% names(df)) {
      df <- df %>% 
        mutate(log_ativos_it = coalesce(log_ativos_it.x, log_ativos_it.y)) %>%
        select(-any_of(c("log_ativos_it.x", "log_ativos_it.y")))
    }
    df
  } %>%
  
  # Correção do HHI fixo se necessário
  group_by(cod_mun) %>%
  arrange(data) %>%
  mutate(
    hhi_m_fixo = ifelse(is.na(hhi_m_fixo), first(na.omit(hhi_m)), hhi_m_fixo)
  ) %>%
  ungroup() %>%
  
  # Filtro Temporal
  filter(data >= DATA_INICIO & data <= DATA_FIM) %>%
  
  # Imputação de controles faltantes (média da amostra)
  mutate(
    log_populacao_m        = ifelse(is.na(log_populacao_m), mean(log_populacao_m, na.rm=T), log_populacao_m),
    log_pib_per_capita_m   = ifelse(is.na(log_pib_per_capita_m), mean(log_pib_per_capita_m, na.rm=T), log_pib_per_capita_m),
    log_renda_per_capita_m = ifelse(is.na(log_renda_per_capita_m), mean(log_renda_per_capita_m, na.rm=T), log_renda_per_capita_m),
    log_pix_mt = ifelse(is.na(log_pix_mt), 0, log_pix_mt),
    pix_x_Si   = ifelse(is.na(pix_x_Si), 0, pix_x_Si),
    # Garantir que log_ativos_it existe e não tem NA
    log_ativos_it = ifelse(is.na(log_ativos_it), mean(log_ativos_it, na.rm=T), log_ativos_it)
  ) %>%
  filter(!is.na(b_it_prazo), !is.na(Si))

print(paste("Observações para regressão:", nrow(base_regressao)))

if (nrow(base_regressao) < 100) {
  stop("Base muito pequena. Verifique os dados.")
}

# ==============================================================================
# 3. ESTIMAÇÃO DOS MODELOS - RÉPLICA DA TABELA 12
# ==============================================================================

print("--- 3. Estimando modelos (réplica Tabela 12)... ---")

# ==============================================================================
# IMPORTANTE: Sarkisyan usa apenas 7 MESES após o Pix (Nov 2020 a Mai 2021)
# Seu período é MUITO mais longo (Nov 2020 a Jul 2025 = 54 meses!)
# Vamos estimar AMBOS para comparação
# ==============================================================================

# Período Sarkisyan (7 meses)
DATA_FIM_SARKISYAN <- "202105"

base_sarkisyan <- base_regressao %>%
  filter(data >= DATA_INICIO & data <= DATA_FIM_SARKISYAN)

print(paste("Observações período Sarkisyan (7 meses):", nrow(base_sarkisyan)))
print(paste("Observações período completo:", nrow(base_regressao)))

# ==============================================================================
# MODELO 1: SEM Efeitos Fixos (equivalente à Coluna 3 da Tabela 12)
# ==============================================================================
# Inclui a dummy Si explicitamente

modelo_sem_fe <- feols(
  b_it_prazo ~ 
    log_pix_mt +           # α: Efeito do Pix (referência: grandes bancos)
    Si +                   # β: Diferença de nível entre pequenos e grandes
    pix_x_Si +             # δ: Efeito diferencial (COEFICIENTE DE INTERESSE)
    hhi_m_fixo + 
    log_ativos_it + 
    log_populacao_m + 
    log_pib_per_capita_m + 
    log_renda_per_capita_m + 
    share_populacao_rural + 
    share_populacao_feminina + 
    share_populacao_jovem + 
    tx_analfabeto,
  data = base_regressao,
  cluster = "cod_mun"
)

# ==============================================================================
# MODELO 2: COM Efeitos Fixos Duplos (equivalente à Coluna 4 da Tabela 12)
# ==============================================================================
# A dummy Si é absorvida pelo efeito fixo de banco

modelo_com_fe <- feols(
  b_it_prazo ~ 
    log_pix_mt +           # α: Efeito do Pix
    pix_x_Si +             # δ: Efeito diferencial (COEFICIENTE DE INTERESSE)
    hhi_m_fixo + 
    log_ativos_it + 
    log_populacao_m + 
    log_pib_per_capita_m + 
    log_renda_per_capita_m + 
    share_populacao_rural + 
    share_populacao_feminina + 
    share_populacao_jovem + 
    tx_analfabeto
  | cnpj + data,           # Efeitos fixos de banco e tempo
  data = base_regressao,
  cluster = "cnpj"      # Cluster no município (como Sarkisyan)
)

# ==============================================================================
# 4. RESULTADOS
# ==============================================================================

print("")
print("========================================================================")
print("MODELO SEM EFEITOS FIXOS (equivalente à Coluna 3, Tabela 12)")
print("========================================================================")
print(summary(modelo_sem_fe))

print("")
print("========================================================================")
print("MODELO COM EFEITOS FIXOS (equivalente à Coluna 4, Tabela 12)")
print("========================================================================")
print(summary(modelo_com_fe))

# ==============================================================================
# MODELO ADICIONAL: PERÍODO EXATO DO SARKISYAN (7 meses pós-Pix)
# ==============================================================================

print("")
print("========================================================================")
print("MODELO PERÍODO SARKISYAN (Nov/2020 a Mai/2021 - 7 meses)")
print("========================================================================")

if (nrow(base_sarkisyan) > 100) {
  modelo_sarkisyan_periodo <- feols(
    b_it_prazo ~ 
      log_pix_mt + 
      pix_x_Si + 
      hhi_m_fixo + 
      log_ativos_it + 
      log_populacao_m + 
      log_pib_per_capita_m + 
      log_renda_per_capita_m + 
      share_populacao_rural + 
      share_populacao_feminina + 
      share_populacao_jovem + 
      tx_analfabeto
    | cnpj + data,
    data = base_sarkisyan,
    cluster = "cod_mun"
  )
  print(summary(modelo_sarkisyan_periodo))
  
  # Salvar este modelo também
  saveRDS(modelo_sarkisyan_periodo, file.path(path_saida, "modelo_periodo_sarkisyan.rds"))
} else {
  print("Base insuficiente para período Sarkisyan. Pulando...")
}

# ==============================================================================
# 5. INTERPRETAÇÃO DOS COEFICIENTES
# ==============================================================================

print("")
print("========================================================================")
print("INTERPRETAÇÃO DOS RESULTADOS (Modelo com FE)")
print("========================================================================")

coef_pix      <- coef(modelo_com_fe)["log_pix_mt"]
coef_interacao <- coef(modelo_com_fe)["pix_x_Si"]
efeito_liquido <- coef_pix + coef_interacao

se_pix <- sqrt(vcov(modelo_com_fe)["log_pix_mt", "log_pix_mt"])
se_int <- sqrt(vcov(modelo_com_fe)["pix_x_Si", "pix_x_Si"])

print("")
print("COEFICIENTES CHAVE:")
print(paste("  Pix (α):", round(coef_pix, 4), 
            "| SE:", round(se_pix, 4),
            "| t:", round(coef_pix/se_pix, 2)))
print(paste("  Pix × Small (δ):", round(coef_interacao, 4),
            "| SE:", round(se_int, 4),
            "| t:", round(coef_interacao/se_int, 2)))
print("")
print("INTERPRETAÇÃO:")
print(paste("  Efeito nos GRANDES bancos: β aumenta em", round(coef_pix, 4), 
            "para cada 1% de aumento no Pix"))
print(paste("  Efeito nos PEQUENOS bancos: β aumenta em", round(efeito_liquido, 4),
            "(", round(coef_pix, 4), "+", round(coef_interacao, 4), ")"))
print("")

if (coef_pix > 0) {
  print("  → Pix AUMENTA os betas (reduz poder de mercado) dos grandes bancos")
} else {
  print("  → Pix DIMINUI os betas (aumenta poder de mercado) dos grandes bancos")
}

if (coef_interacao < 0) {
  print("  → O efeito é MENOR nos pequenos bancos (ganham poder de mercado RELATIVO)")
} else {
  print("  → O efeito é MAIOR nos pequenos bancos (perdem poder de mercado RELATIVO)")
}

print("")
print("COMPARAÇÃO COM SARKISYAN (Tabela 12, Time Deposits):")
print("  Sarkisyan encontrou: Pix = +0.100, Pix×Small = -0.042")
print(paste("  Você encontrou:      Pix =", round(coef_pix, 3), 
            ", Pix×Small =", round(coef_interacao, 3)))
print("")
print("NOTA IMPORTANTE:")
print("  - Sarkisyan usa apenas 7 meses (Nov/2020 a Mai/2021)")
print("  - Seu período é muito mais longo (Nov/2020 a Jul/2025 = 54 meses)")
print("  - O modelo 'modelo_periodo_sarkisyan.rds' replica o período exato")
print("  - Diferenças podem ser devido a: período, outliers, ou escala dos dados")

# ==============================================================================
# 6. SALVAMENTO
# ==============================================================================

print("")
print("--- 4. Salvando modelos... ---")

# Salvar modelo principal (com FE) - usado pelo Script 06
saveRDS(modelo_com_fe, file.path(path_saida, "modelo_principal_fe.rds"))
saveRDS(modelo_sem_fe, file.path(path_saida, "modelo_sem_fe.rds"))

# Salvar tabela comparativa
comparacao <- tibble(
  Modelo = c("Sem FE", "Sem FE", "Sem FE", "Com FE", "Com FE"),
  Variavel = c("log_pix_mt", "Si", "pix_x_Si", "log_pix_mt", "pix_x_Si"),
  Coeficiente = c(
    coef(modelo_sem_fe)["log_pix_mt"],
    coef(modelo_sem_fe)["Si"],
    coef(modelo_sem_fe)["pix_x_Si"],
    coef(modelo_com_fe)["log_pix_mt"],
    coef(modelo_com_fe)["pix_x_Si"]
  )
)
saveRDS(comparacao, file.path(path_saida, "comparacao_modelos.rds"))

print(paste("Modelos salvos em:", path_saida))
print("")
print("=== SCRIPT 05 CONCLUÍDO ===")
