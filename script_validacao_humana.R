#script revisão humana confiança 
library(readxl)
library(writexl)
library(dplyr)
library(stringr)

set.seed(2026)

# 1. Gera planilha cega para você validar (30 de cada candidato)
amostra_allyson <- read_excel("plano_allyson_codificado.xlsx") %>%
  mutate(candidato = "Allyson Bezerra") %>%
  filter(str_length(texto) > 20) %>%
  slice_sample(n = 30)

amostra_cadu <- read_excel("plano_cadu_codificado.xlsx") %>%
  mutate(candidato = "Cadu Xavier") %>%
  filter(str_length(texto) > 20) %>%
  slice_sample(n = 30)

validacao_cega <- bind_rows(amostra_allyson, amostra_cadu) %>%
  select(candidato, id, texto, codigo_marpor) %>%
  rename(codigo_ia = codigo_marpor) %>%
  mutate(codigo_humano = NA_character_) # Preencha só os 3 dígitos (ex: 504, 411, 605)

# Salva sem mostrar o código da IA se quiser fazer às cegas (ou deixe ao lado para agilizar conferência)
write_xlsx(validacao_cega %>% select(-codigo_ia), "validacao_humana_60.xlsx")


# Instale o pacote se ainda não tiver (só precisa rodar uma vez):
# install.packages("readODS")

library(readxl)
library(dplyr)
library(stringr)

hum <- read_excel("validacao_humana_60.xlsx") %>%
  left_join(validacao_cega %>% select(candidato, id, codigo_ia), by = c("candidato", "id"))

cod_hum <- str_extract(trimws(as.character(hum$codigo_humano)), "\\d{3}")
cod_ia  <- str_extract(trimws(as.character(hum$codigo_ia)), "\\d{3}")

validos <- !is.na(cod_hum) & !is.na(cod_ia)
cat("Total de frases validadas:", sum(validos), "\n")

acuracia <- mean(cod_hum[validos] == cod_ia[validos]) * 100
acuracia_dominio <- mean(substr(cod_hum[validos], 1, 1) == substr(cod_ia[validos], 1, 1)) * 100

cat(sprintf("Acurácia exata (56 categorias): %.1f%%\n", acuracia))
cat(sprintf("Acurácia por Grande Domínio (7 áreas): %.1f%%\n", acuracia_dominio))
