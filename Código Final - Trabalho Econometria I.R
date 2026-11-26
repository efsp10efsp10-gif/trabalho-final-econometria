install.packages(c("readxl", "dplyr", "tidyr", "writexl", "corrplot", "sf", "geobr","lmtest","car", "sandwich" ))
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(car)
library(sandwich)
library(lmtest)
base <- read_excel("/Users/enzofsperin/Downloads/Base de Dados - Trabalho Final Econometria.xlsx", sheet = "base")
base <- drop_na(base, gini_2010)
base <- data.frame(
  polarizacao  = base$polarizacao,
  gini         = base$gini_2010*100,
  ln_renda     = log(base$renda_pc_2010),
  transf       = base$familias_bf_por_100hab_2018,
  escolaridade = base$pct_medio_25mais_2010,
  urbanizacao  = base$pct_urbana_2010,
  pea          = base$taxa_atividade_18mais_2010,
  raca         = base$pct_negra_2010,
  ln_pop       = log(base$pop_2010),
  uf           = factor(base$uf),
  regiao       = factor(base$regiao)
)
#TABELA DESCRITIVA
tab <- base %>%
  select(polarizacao, gini, ln_renda, transf, escolaridade, urbanizacao, pea, raca, ln_pop) %>%
  pivot_longer(everything(), names_to = "Variável", values_to = "v") %>%
  group_by(Variável) %>%
  summarise(N = sum(!is.na(v)), Média = mean(v, na.rm = TRUE),
            DP = sd(v, na.rm = TRUE), Mín = min(v, na.rm = TRUE),
            Mediana = median(v, na.rm = TRUE), Máx = max(v, na.rm = TRUE)) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))
tab
writexl::write_xlsx(tab, "/Users/enzofsperin/Downloads/tabela_descritiva.xlsx")
#DISTRIBUIÇÃO DA VARIÁVEL DEPENDENTE E GINI 
# Histograma com densidade polarização
ggplot(base, aes(x = polarizacao)) +
  geom_histogram(aes(y = after_stat(density)), bins = 20) +
  geom_density()
# É possível observar uma concentração alta de municípios com polarização de mais 50%, assim, dado o cenário de extrema polarização que se inicia com as eleições de 2018, é possível observar que diferentes municípios apresentaram graus bastante distintos de polarização. 
# Histograma com densidade gini
ggplot(base, aes(x = gini)) +
  geom_histogram(aes(y = after_stat(density)), bins = 20) +
  geom_density()
# É possível observar uma concentração alta de municípios com gini entre 40 e 60, além de poucos outliers, sendo que o gini coloca 0 como igualdade absoluta e 1 como desigualdade absoluta. Assim, apesar de poucos outliers, observa-se que o Brasil apresenta municípios com diferentes graus de desigualdade, o que auxilia para a análise comparativa.
# Massa nas pontas: quantis extremos e proporção perto dos limites polarização 
quantile(base$polarizacao, c(0.01, 0.05, 0.5, 0.95, 0.99))
mean(base$polarizacao > 50 )
# 65% dos valores ficam acima de 50 
# Massa nas pontas: quantis extremos e proporção perto dos limites gini
quantile(base$gini, c(0.01, 0.05, 0.5, 0.95, 0.99))
mean(base$gini < 0.4 | base$polarizacao > 0.6)         
# 100% dos valores ficam entre 0,4 e 0,6
# OUTLIERS 
base %>%
  select(polarizacao, gini, ln_renda, transf, escolaridade, urbanizacao, pea, raca, ln_pop) %>%
  pivot_longer(everything(), names_to = "variavel", values_to = "valor") %>%
  ggplot(aes(y = valor)) +
  geom_boxplot() +
  facet_wrap(~ variavel, scales = "free")
#RELAÇÃO BIVARIADA
ggplot(base, aes(gini, polarizacao)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm") +
  geom_smooth(method = "loess", se = FALSE, linetype = "dashed")
cor(base$gini, base$polarizacao, use = "complete.obs")
# Por região
base <- base %>%
  mutate(regiao = case_when(
    uf %in% c("AC", "AM", "AP", "PA", "RO", "RR", "TO") ~ "Norte",
    uf %in% c("AL", "BA", "CE", "MA", "PB", "PE", "PI", "RN", "SE") ~ "Nordeste",
    uf %in% c("DF", "GO", "MS", "MT") ~ "Centro-Oeste",
    uf %in% c("ES", "MG", "RJ", "SP") ~ "Sudeste",
    uf %in% c("PR", "RS", "SC") ~ "Sul",
    TRUE ~ NA_character_ ))
ggplot(base, aes(gini, polarizacao)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm") +
  facet_wrap(~ regiao) +
  labs(
    title = "Desigualdade de renda e polarização eleitoral por região",
    x = "Índice de Gini",
    y = "Polarização eleitoral"
  ) +
  theme_minimal()
#TABELA DE CORRELAÇÃO
vars_num <- names(base)[sapply(base, is.numeric)]   # só as variáveis numéricas
cor_longa <- as.data.frame(as.table(cor(base[, vars_num])))
ggplot(cor_longa, aes(x = Var1, y = Var2, fill = Freq)) +
  geom_tile() +
  geom_text(aes(label = round(Freq, 2)), size = 3) +
  scale_fill_gradient2(low = "blue", mid = "white", high = "red", limits = c(-1, 1)) +
  labs(x = "", y = "", fill = "Correlação") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
#------------------------------------------------------------------------------------------------------
# REGRESSÃO 
m1 <- lm(polarizacao ~ gini, data = base)                              # (1) só Gini
m2 <- lm(polarizacao ~ gini + ln_renda + transf, data = base)          # (2) + renda e transferências
m3 <- lm(polarizacao ~ gini + ln_renda + transf + escolaridade +
           urbanizacao + pea + raca + ln_pop + uf, data = base)        # (3) completo
nobs(m1)
nobs(m2)
nobs(m3)
# TESTES DAS HIPÓTESES (Breusch-Pagan (H0: homocedasticidade))
bptest(m1)
bptest(m2)
bptest(m3)
# As 3 regressões deram resultados de heterocedasticidade, logo, usamos erros-padrão robustos
# Resultado com erros-padrão usuais
summary(m1)
summary(m2)
summary(m3)    
# Erros-padrão robustos (HC1) 
coeftest(m1, vcov = vcovHC(m1, type = "HC1"))
coeftest(m2, vcov = vcovHC(m2, type = "HC1"))
coeftest(m3, vcov = vcovHC(m3, type = "HC1"))
#Multicolineardade
vif(m2)
vif(m3)
# ------------------------------------------------------------------------------------------------
# INVESIGANDO O MODELO
crPlots(m3)
# Considerando as relações não lineares entre as variáveis: gini, ln_renda, transf, escolaridade, pea, raca, ln_pop, construímos um novo modelo  
m4_pad <- lm(polarizacao ~
               scale(gini) + I(scale(gini)^2) +
               scale(ln_renda) + I(scale(ln_renda)^2) +
               scale(transf) + I(scale(transf)^2) +
               scale(escolaridade) + I(scale(escolaridade)^2) +
               scale(urbanizacao) +
               scale(pea) +
               scale(raca) + I(scale(raca)^2) +
               scale(ln_pop) + I(scale(ln_pop)^2) +
               uf, data = base)
# Multicolinearidade
vif(m4_pad)
# Heterocedasticidade
bptest(m4_pad)
# Especificação do modelo
resettest(m4_pad, vcov = function(x) vcovHC(x, type = "HC1"))
# Significância dos coeficientes
coeftest(m4_pad, vcov. = vcovHC(m4_pad, type = "HC1"))

# RESET do modelo 3 (para comparar com o do modelo 4)

resettest(m3, vcov = function(x) vcovHC(x, type = "HC1"))

# Teste F: os 6 termos quadráticos são conjuntamente nulos?

sq <- grep("^I\\(", names(coef(m4_pad)), value = TRUE)

linearHypothesis(m4_pad, sq, vcov. = vcovHC(m4_pad, type = "HC1"))        # F robusto (HC1)

linearHypothesis(m4_pad, sq, vcov. = vcovCL(m4_pad, cluster = base$uf))   # F com erros agrupados por UF

# Erros-padrão agrupados por UF (robustez)

coeftest(m1, vcov = vcovCL(m1, cluster = base$uf))

coeftest(m2, vcov = vcovCL(m2, cluster = base$uf))

coeftest(m3, vcov = vcovCL(m3, cluster = base$uf))[1:9, ]

coeftest(m4_pad, vcov = vcovCL(m4_pad, cluster = base$uf))[1:15, ]


#Efeito marginal do Gini (modelo 4)

V  <- vcovHC(m4_pad, type = "HC1");  b <- coef(m4_pad)

iL <- "scale(gini)";  iQ <- "I(scale(gini)^2)"

mu <- mean(base$gini); dp <- sd(base$gini)

grade <- seq(quantile(base$gini, 0.01), quantile(base$gini, 0.99), length.out = 100)

z  <- (grade - mu) / dp

me <- (b[iL] + 2 * b[iQ] * z) / dp

ep <- sqrt(V[iL,iL] + 4*z^2*V[iQ,iQ] + 4*z*V[iL,iQ]) / dp

efeito <- data.frame(gini = grade, me = me, li = me - 1.96*ep, ls = me + 1.96*ep)

ggplot(efeito, aes(gini, me)) +
  
  geom_ribbon(aes(ymin = li, ymax = ls), alpha = 0.2) +
  
  geom_line() + geom_hline(yintercept = 0, linetype = "dashed") +
  
  labs(x = "Gini (2010, 0-100)", y = "Efeito marginal do Gini (p.p. por ponto)") +
  
  theme_minimal()

ggsave("grafico6_efeito_marginal.png", width = 7, height = 4.5, dpi = 300)

em_ponto <- function(g, V) {
  
  b <- coef(m4_pad); z <- (g - mu) / dp
  
  est <- unname((b[iL] + 2 * b[iQ] * z) / dp)
  
  ep  <- sqrt(V[iL, iL] + 4 * z^2 * V[iQ, iQ] + 4 * z * V[iL, iQ]) / dp
  
  c(est = est, ep = ep, t = est / ep, p = 2 * pnorm(-abs(est / ep)))
  
}

Vh <- vcovHC(m4_pad, type = "HC1"); Vc <- vcovCL(m4_pad, cluster = base$uf)

pontos <- c("10º percentil" = quantile(base$gini, .10), "Mediana" = quantile(base$gini, .50),
            
            "Média" = mu, "90º percentil" = quantile(base$gini, .90))

res <- do.call(rbind, lapply(pontos, function(g) {
  
  h <- em_ponto(g, Vh); cl <- em_ponto(g, Vc)
  
  round(c(Gini = g, Est = h[["est"]], EP_HC1 = h[["ep"]], t = h[["t"]], p_HC1 = h[["p"]],
          
          EP_UF = cl[["ep"]], p_UF = cl[["p"]]), 3) }))

res
# ------------------------------------------------------------------------------------------------
# TABELA FINAL
estrelas <- function(p) ifelse(p < 0.001, "***", ifelse(p < 0.01, "**",
                                                        ifelse(p < 0.05, "*", ifelse(p < 0.1, "+", ""))))

tabela_reg <- function(modelos, rotulos, tipo_se = "HC1", cluster = NULL, dec = 3) {
  cts <- lapply(modelos, function(m) {
    V <- if (is.null(cluster)) vcovHC(m, type = tipo_se) else vcovCL(m, cluster = cluster)
    coeftest(m, vcov. = V)
  })
  linhas <- list()
  for (v in names(rotulos)) {
    est <- rep("", length(modelos)); se <- rep("", length(modelos))
    for (i in seq_along(modelos)) {
      if (v %in% rownames(cts[[i]])) {
        est[i] <- paste0(formatC(cts[[i]][v, 1], format = "f", digits = dec), estrelas(cts[[i]][v, 4]))
        se[i]  <- paste0("(", formatC(cts[[i]][v, 2], format = "f", digits = dec), ")")
      }
    }
    linhas[[length(linhas) + 1]] <- c(rotulos[[v]], est)
    linhas[[length(linhas) + 1]] <- c("", se)
  }
  rodape <- rbind(
    c("Dummies de UF", sapply(modelos, function(m) ifelse(any(grepl("^uf", names(coef(m)))), "Sim", "Não"))),
    c("Num.Obs.", sapply(modelos, nobs)),
    c("R2",      sapply(modelos, function(m) formatC(summary(m)$r.squared,     format = "f", digits = 3))),
    c("R2 Adj.", sapply(modelos, function(m) formatC(summary(m)$adj.r.squared, format = "f", digits = 3))),
    c("RMSE",    sapply(modelos, function(m) formatC(sqrt(mean(resid(m)^2)),   format = "f", digits = 2))))
  tab <- as.data.frame(rbind(do.call(rbind, linhas), rodape), stringsAsFactors = FALSE)
  names(tab) <- c("Variável", paste0("OLS (", seq_along(modelos), ")"))
  tab
}

rotulos <- c("(Intercept)" = "(Intercepto)",
             "gini"         = "Gini (0-100)",
             "ln_renda"     = "ln(renda per capita)",
             "transf"       = "Bolsa Família (famílias por 100 hab.)",
             "escolaridade" = "Escolaridade (% 25+ com ensino médio)",
             "urbanizacao"  = "Urbanização (% urbana)",
             "pea"          = "PEA (taxa de atividade 18+)",
             "raca"         = "Pretos e pardos (%)",
             "ln_pop"       = "ln(população)")

tabela2 <- tabela_reg(list(m1, m2, m3), rotulos)       # erros-padrão HC1
tabela2
writexl::write_xlsx(tabela2, "/Users/enzofsperin/Downloads/tabela2_resultados.xlsx")

rotulos4 <- c("(Intercept)" = "(Intercepto)",
              "scale(gini)" = "Gini (padronizado)", "I(scale(gini)^2)" = "Gini² (padronizado)",
              "scale(ln_renda)" = "ln(renda)", "I(scale(ln_renda)^2)" = "ln(renda)²",
              "scale(transf)" = "Bolsa Família", "I(scale(transf)^2)" = "Bolsa Família²",
              "scale(escolaridade)" = "Escolaridade", "I(scale(escolaridade)^2)" = "Escolaridade²",
              "scale(urbanizacao)" = "Urbanização",
              "scale(pea)" = "PEA",
              "scale(raca)" = "Pretos e pardos", "I(scale(raca)^2)" = "Pretos e pardos²",
              "scale(ln_pop)" = "ln(população)", "I(scale(ln_pop)^2)" = "ln(população)²")
tabela3 <- tabela_reg(list(m4_pad), rotulos4)
names(tabela3)[2] <- "OLS (4)"
writexl::write_xlsx(tabela3, "/Users/enzofsperin/Downloads/tabela3_resultados(2).xlsx")

