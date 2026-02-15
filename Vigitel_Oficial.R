# clear the workspace
rm(list = ls()) # clear the workspace

#Lendo pacotes necessários
library(survey)
library(ggplot2)
library(dplyr)
library(tidyverse)
library(readxl) 
library(writexl)

# Get and set working directory
#setwd("~/Dropbox/Doutorado UFABC/Tese/Artigo_1")
setwd("C:/Users/makaw/Meus_Documentos/CEBRAP/Marcel/Dados/Vigitel")

###### tratar dados xlsx oficiais da Vigitel

### Definir anos válidos (sem 2022)
# anos <- setdiff(2006:2023, 2022)
### Criar lista de arquivos
# arquivos <- paste0("Vigitel-", anos, "-peso-rake.", ifelse(anos == 2023, "xlsx", "xls"))
### Ler todos os arquivos
#  lista_bases <- lapply(seq_along(arquivos), function(i) {
### read_excel funciona para xls e xlsx
#  dt <- as.data.table(read_excel(arquivos[i]))
#  dt[, ano := anos[i]]   # adiciona coluna do ano
#  return(dt)})

# sapply(lista_bases, function(dt) "q76" %in% names(dt))

#### Juntar todas as bases em uma só e salvando em rds / tratamento variavel diabetes
# vigitel_full <- rbindlist(lista_bases, use.names = TRUE, fill = TRUE)
# vigitel_full[, diabetes := fifelse(
#  (!is.na(q76) & q76 == 1) | (!is.na(q76a) & q76a == 1), 1,
#  fifelse((!is.na(q76) & q76 == 2) | (!is.na(q76a) & q76a == 2), 0, NA))]
# saveRDS(vigitel_full, "vigitel_full.rds")


#### Carregar bases rds já tratada
vigitel_full <- readRDS("vigitel_full.rds")


###### calculo prevalencia
anos <- unique(vigitel_full$ano)

resultados <- lapply(anos, function(a) {
  dados <- subset(vigitel_full, ano == a)
  
  # Escolher peso correto
  peso_var <- if("pesorake" %in% names(dados)) "pesorake" else "pesorake_cor"
  
  # Função auxiliar para calcular prevalência
  calc_prev <- function(df, cidade_id = NULL) {
    if(!is.null(cidade_id)) {
      df <- subset(df, cidade == cidade_id)
      if(nrow(df) == 0) return(NULL)
    }
    
    design <- svydesign(ids = ~1, strata = NULL,
                        weights = as.formula(paste0("~", peso_var)),
                        data = df)
    
    est <- svymean(~diabetes, design, na.rm = TRUE)
    ci <- confint(est, level = 0.95)
    
    data.table(
      ano = a,
      cidade = ifelse(is.null(cidade_id), "Todas", cidade_id),
      prevalencia = coef(est)[1],
      ic_inf = ci[1,1],
      ic_sup = ci[1,2]
    )
  }
  
  # Calcular para Brasil (todas), São Paulo (24) e Fortaleza (9)
  rbindlist(list(
    calc_prev(dados, NULL),   # todas as capitais
    calc_prev(dados, 24),     # São Paulo
    calc_prev(dados, 9)       # Fortaleza
  ), use.names = TRUE, fill = TRUE)
})

serie_diabetes <- rbindlist(resultados)

#saveRDS(serie_diabetes, "serie_diabetes.rds")
serie_diabetes <- readRDS("serie_diabetes.rds")
serie_diabetes <- serie_diabetes %>%
  mutate(cidade = case_when(
    cidade == 24 ~ "São Paulo",
    cidade == 9 ~ "Fortaleza", 
    TRUE ~ cidade)) 


#### Gráfico da Serie Historica Prevalencia Diabetes
gDB_vigitel <- ggplot(serie_diabetes,
                       aes(x = factor(ano), y = prevalencia, fill = cidade)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  labs(x = "Ano", y = "Prevalência Diabetes", fill = "cidade") +
  facet_wrap(~ cidade, ncol = 1) +
  geom_text(aes(label = paste0(round(prevalencia * 100, 2), "%")),
            position = position_dodge(width = 0.9), vjust = -0.5, size = 3,
            color = "black") +
  geom_errorbar(aes(ymin = ic_inf, ymax = ic_sup),
                position = position_dodge(width = 0.9),
                width = 0.2, color = "#2F4F4F") +
  scale_y_continuous(limits = c(0, 0.16)) +
  theme_minimal(base_size = 15) +
  theme(
    legend.position = "none",
    plot.title = element_text(size = 20, hjust = 0.4),
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 8),
    strip.text = element_text(size = 12)
  )
# Salvar o gráfico em SVG
ggsave("Graficos/gDB_vigitel.svg", plot = gDB_vigitel, width = 8, height = 10, dpi = 300, device = "svg")



