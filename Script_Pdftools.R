# Instalar pacotes necessários (caso não tenha)
# install.packages(c("pdftools", "tidyverse", "tokenizers", "writexl"))

library(pdftools)
library(tidyverse)
library(tokenizers)
library(writexl)

# 1. Ler o PDF do TSE
texto_paginas <- pdf_text("caminho/para/plano_governo.pdf")

# 2. Juntar páginas e limpar quebras de linha e espaços extras
texto_limpo <- texto_paginas %>%
  paste(collapse = " ") %>%
  str_replace_all("\\n|\\r", " ") %>%      # Remove quebras de linha de layout
  str_replace_all("-\\s+", "") %>%         # Junta palavras hifenizadas no fim da linha
  str_squish()                             # Remove espaços duplicados

# 3. Quebrar em sentenças iniciais (base para quasi-sentences)
sentencas <- tokenize_sentences(texto_limpo)[[1]]

# 4. Criar tabela estruturada para codificação
df_plano <- tibble(
  id = seq_along(sentencas),
  texto = sentencas,
  codigo_marpor = NA_character_ # Coluna vazia para receber o código (ex: "401", "504")
)

# 5. Exportar para Excel para facilitar a divisão em quasi-sentences e codificação
write_xlsx(df_plano, "plano_para_codificar.xlsx")
