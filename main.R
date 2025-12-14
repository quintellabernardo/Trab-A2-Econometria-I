library(dplyr)
library(stringi)
library(readr)
library(stringr)
library(lubridate)
library(ggplot2)
library(psych)
library(corrplot)
library(knitr)
library(kableExtra)
library(lmtest)
library(sandwich)


# paths dos arquivos
std_path <- getwd()
pib_path <- paste0(std_path, "/dados/pib_municipal.csv")
pontos_path <- paste0(std_path, "/dados/campeonato-brasileiro-full.csv")
fund_path <- paste0(std_path, "/dados/fundacao.csv")  # <-- novo arquivo

ano_atual <- 2021

# ==== LIMPEZA DE DADOS PIB MUNICIPAL ====
df_pib <- read_csv(
  file = pib_path,
  col_types = cols(.default = "c"),
  locale = locale(encoding = "UTF-8")
)

df_pib <- df_pib %>%
  mutate(
    nome_regiao = nome_regiao %>%
      stri_trans_general("Latin-ASCII") %>%
      tolower() %>%
      gsub(" ", "_", .),
    nome_uf = nome_uf %>%
      stri_trans_general("Latin-ASCII") %>%
      tolower() %>%
      gsub(" ", "_", .),
    nome_municipio = nome_municipio %>%
      stri_trans_general("Latin-ASCII") %>%
      tolower() %>%
      gsub(" ", "_", .),
    pib = as.numeric(gsub(",", ".", pib)),
    pib_pc = as.numeric(gsub(",", ".", pib_pc))
  ) %>%
  distinct(nome_municipio, .keep_all = TRUE) %>%
  mutate(
    populacao = round((pib * 1000) / pib_pc)
  )

write.csv(
  df_pib,
  "dados/pib_municipal_tratado.csv",
  row.names = FALSE,
  quote = TRUE,
  fileEncoding = "UTF-8"
)

# ==== LIMPEZA DE DADOS CAMPEONATO BRASILEIRO ====
df_pontuacao <- read_csv(
  file = pontos_path,
  col_types = cols(.default = "c"),
  locale = locale(encoding = "UTF-8")
)

df_pontuacao <- df_pontuacao %>%
  mutate(
    across(
      c(mandante, visitante, formacao_mandante, formacao_visitante,
        tecnico_mandante, tecnico_visitante, vencedor, arena),
      ~ .x %>%
        stri_trans_general("Latin-ASCII") %>%
        tolower() %>%
        stringr::str_replace_all("[[:space:]]+", "_") %>%
        trimws()
    ),
    data = as.Date(data, format = "%Y-%m-%d"),
    hora = gsub("\\s", "", hora)
  )

write.csv(
  df_pontuacao,
  "dados/campeonato-brasileiro-full_tratado.csv",
  row.names = FALSE,
  quote = TRUE,
  fileEncoding = "UTF-8"
)

# ==== CÁLCULO DA PONTUAÇÃO ACUMULADA ====
df_com_ano <- df_pontuacao %>%
  mutate(ano = year(data)) %>%
  filter(ano >= 2003 & ano <= 2021)

df_com_pontos <- df_com_ano %>%
  mutate(
    pontos_mandante = case_when(
      vencedor == mandante ~ 3,
      vencedor == visitante ~ 0,
      vencedor == "-" ~ 1
    ),
    pontos_visitante = case_when(
      vencedor == visitante ~ 3,
      vencedor == mandante ~ 0,
      vencedor == "-" ~ 1
    )
  )

df_pontos_mandante <- df_com_pontos %>%
  select(time = mandante, pontos = pontos_mandante)

df_pontos_visitante <- df_com_pontos %>%
  select(time = visitante, pontos = pontos_visitante)

df_pontos_geral <- bind_rows(df_pontos_mandante, df_pontos_visitante)

df_pontos_acumulado <- df_pontos_geral %>%
  group_by(time) %>%
  summarise(pontuacao_total = sum(pontos, na.rm = TRUE)) %>%
  arrange(desc(pontuacao_total))

# === ESTATÍSTICAS DESCRITIVAS ===
df_pontos <- df_pontos_acumulado
df_pib <- read_csv(paste0(std_path, "/dados/pib_municipal_tratado.csv"))
df_rivais <- read_csv(paste0(std_path, "/dados/rivais.csv"))
df_times_mun <- read_csv(paste0(std_path, "/dados/times_municipios.csv"))
df_fundacao <- read_csv(fund_path) %>%
  mutate(
    time = tolower(time),
    anos_existencia = ano_atual - ano_fundacao
  )

# unindo pontuação acumulada, participações, rivais, PIB e anos de fundação
base <- df_pontos %>%
  left_join(df_rivais, by = c("time" = "time")) %>%
  left_join(df_times_mun, by = c("time" = "times")) %>%
  left_join(df_pib, by = c("municipios" = "nome_municipio")) %>%
  left_join(df_fundacao %>% select(time, anos_existencia), by = "time")  

# transformando variáveis — sem log
base <- base %>%
  mutate(
    Y_pontuacao_acumulada = pontuacao_total,
    log_pib = log(pib),
    rivais = times_mesma_cidade
  ) %>%
  select(time, Y_pontuacao_acumulada, log_pib, rivais, anos_existencia)

# cria a tabela descritiva corretamente
desc <- base %>%
  select(-time) %>%
  psych::describe() %>%
  as.data.frame()

# adiciona o nome das variáveis como coluna
desc <- desc %>%
  mutate(Variável = rownames(desc)) %>%
  select(
    Variável,
    Média = mean,
    Mediana = median,
    Desvio_Padrão = sd,
    Mínimo = min,
    Máximo = max,
    N = n
  ) %>%
  mutate(across(where(is.numeric), ~round(., 2)))

# exibe uma tabela bem formatada
kable(desc, align = "c", caption = "Estatísticas Descritivas das Variáveis") %>%
  kable_styling(
    bootstrap_options = c("striped", "hover", "condensed"),
    full_width = FALSE,
    position = "center"
  )

# distribuicao das pontuacoes acumuladas
ggplot(base, aes(x = Y_pontuacao_acumulada)) +
         geom_histogram(binwidth = 50, fill = "blue", color = "white") +
         labs(
           title = "Distribuição da Pontuação Acumulada (2003-2021)",
           x = "Pontuação acumulada (Y)",
           y = "Frequência"
      ) 
      
# matriz de correlação
vars_corr <- base %>% select(Y_pontuacao_acumulada, log_pib, rivais, anos_existencia)
corr_mat <- cor(vars_corr, use = "pairwise.complete.obs")
print(round(corr_mat, 3))

corrplot(
  corr_mat, 
  method = "color", 
  addCoef.col = "black", 
  tl.col = "black",
  tl.srt = 45,  
  title = "Matriz de Correlação entre as variáveis"
)

# gráficos de dispersão
explicativas <- c("log_pib", "rivais", "anos_existencia")
for (var in explicativas) {
  p <- ggplot(base, aes_string(x = var, y = "Y_pontuacao_acumulada")) +
    geom_point(color = "blue", alpha = 0.8, size = 3) +
    labs(
      title = paste("Relação entre Pontuação Acumulada e", var),
      x = var,
      y = "Pontuação acumulada (Y)"
    ) +
    theme_minimal()
  print(p)
}

# === CRIAÇÃO DAS DUMMIES DE REGIÃO ===
times_regioes <- df_times_mun %>%
  left_join(df_pib %>% select(nome_municipio, nome_regiao),
            by = c("municipios" = "nome_municipio")) %>%
  select(times, nome_regiao)

base <- base %>%
  left_join(times_regioes, by = c("time" = "times"))

base <- base %>%
  mutate(
    nome_regiao = factor(nome_regiao)
  )

# cria automaticamente dummies (0/1), exceto a referência
dummies_regiao <- model.matrix(~ nome_regiao, data = base) %>%
  as.data.frame() %>%
  select(-`(Intercept)`)

# adiciona as dummies à base
base <- bind_cols(base, dummies_regiao)

# === REGRESSOES ===

# supondo que 'base' já está carregado como no seu script e tem colunas:
# Y_pontuacao_acumulada, log_pib, rivais, anos_existencia, (region dummies opcionais)

# 0) Diagnósticos iniciais
summary(base %>% select(Y_pontuacao_acumulada, log_pib, rivais, anos_existencia))
colSums(is.na(base %>% select(Y_pontuacao_acumulada, log_pib, rivais, anos_existencia)))

# (a) Regressão simples: Y ~ X1 (onde X1 = log_pib)
m_simple <- lm(Y_pontuacao_acumulada ~ log_pib, data = base)
summary(m_simple)

# SE robustos (HC1)
coeftest(m_simple, vcov = vcovHC(m_simple, type = "HC1"))

# Imprima tabela 
stargazer(m_simple, type="text", se = list(sqrt(diag(vcovHC(m_simple, "HC1")))),
          title="Regressão simples: Y ~ log_pib")

# (b) Regressão múltipla (adiciona controles)
m_multi <- lm(Y_pontuacao_acumulada ~ log_pib + rivais + anos_existencia + nome_regiao 
              , data = base)
summary(m_multi)
coeftest(m_multi, vcov = vcovHC(m_multi, "HC1"))

# VIF para multicolinearidade
car::vif(m_multi)

stargazer(m_simple, m_multi, type="text",
          se = list(sqrt(diag(vcovHC(m_simple,"HC1"))), sqrt(diag(vcovHC(m_multi,"HC1")))),
          title="Comparação: simples vs múltipla")

# Interpretação automática dos efeitos - extrair betas e SE
tidy(m_multi, conf.int = TRUE) %>% print(n=20)

# (b.2) Modelo para representar elasticidades (log-log)
# opção 1: log Y sobre log X (se Y>0 para todos)
base <- base %>% mutate(log_Y = log(Y_pontuacao_acumulada))

m_loglog <- lm(log_Y ~ log_pib + log(anos_existencia) + rivais, data = base)
coeftest(m_loglog, vcov = vcovHC(m_loglog, "HC1"))
summary(m_loglog)

# (b.3) Modelo para comparar relevância: normalizar variáveis (z-scores)
base_std <- base %>%
  mutate(
    Y_z = scale(Y_pontuacao_acumulada)[,1],
    log_pib_z = scale(log_pib)[,1],
    rivais_z = scale(rivais)[,1],
    anos_existencia_z = scale(anos_existencia)[,1]
  )

m_std <- lm(Y_z ~ log_pib_z + rivais_z + anos_existencia_z, data = base_std)
summary(m_std)
coeftest(m_std, vcov = vcovHC(m_std, "HC1"))

# (c) Interação: pode o efeito do PIB depender do número de rivais?
m_inter <- lm(Y_pontuacao_acumulada ~ log_pib * rivais + anos_existencia, data = base)
summary(m_inter)
coeftest(m_inter, vcov = vcovHC(m_inter, "HC1"))
# 1. Centralizar as variáveis
base$log_pib_c <- base$log_pib - mean(base$log_pib)
base$rivais_c <- base$rivais - mean(base$rivais)

# 2. Rodar o modelo com as variáveis centralizadas
modelo_corrigido <- lm(Y_pontuacao_acumulada ~ log_pib_c * rivais_c + anos_existencia, data = base)
summary(modelo_corrigido)


# (d) Teste de homoscedasticidade: Teste de White
# H0 = homoscedasticidade. p<0.05 => rejeita H0 (heterocedasticidade)
white_test1 <- bptest(m_multi, ~ fitted(m_multi) + I(fitted(m_multi)^2))
print(white_test1)

# Exportar resultados resumidos para inclusão no relatório:
results <- list(simple = summary(m_simple), multi = summary(m_multi), loglog = summary(m_loglog), std = summary(m_std), inter = summary(m_inter))
saveRDS(results, "resultados_modelos.rds")

# 1. hat values, Cook's distance, DFBETAs
h <- hatvalues(m_multi)
cook <- cooks.distance(m_multi)
dfb <- dfbetas(m_multi)

# identificar observações de alta influência
which(h > 2*mean(h))      # pontos de alto leverage
which(cook > 4/length(h)) # regra prática para Cook's distance

# sumarize
data.frame(time = base$time, hat = round(h,3), cook = round(cook,3)) %>%
  arrange(desc(hat)) %>% head(10)

