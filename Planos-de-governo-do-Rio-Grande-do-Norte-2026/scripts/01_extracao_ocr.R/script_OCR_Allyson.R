#Script PDF´s Candidato Allyson Bezerra
#Diponível em : https://divulgacandcontas.tse.jus.br/divulga/#/candidato/NORDESTE/RN/20322002026/200002535255/2026/RN
#Packages
library(pdftools)
library(tesseract)
library(magick)
library(tidyverse)
library(tokenizers)
library(writexl)

paginas_inuteis <- c(1, 5, 7, 11, 14, 17, 21, 24, 28, 31, 33, 36, 39, 44)
paginas_uma_coluna <- c(2, 3, 4, 42, 43)

todas_paginas <- 1:pdf_info("PROGRAMA_DE_GOVERNO_ALLYSON.pdf")$pages
paginas_uteis <- setdiff(todas_paginas, paginas_inuteis)

ler_pagina_inteligente <- function(num_pag) {
  raw_img <- pdf_render_page("PROGRAMA_DE_GOVERNO_ALLYSON.pdf", page = num_pag, dpi = 300)
  img <- image_read(raw_img)
  info <- image_info(img)
  w <- info$width
  h <- info$height
  
  # Remove cabeçalho (8%) e rodapé (6%)
  y_ini <- round(h * 0.08)
  h_util <- round(h * 0.86)
  
  if (num_pag %in% paginas_uma_coluna) {
    corpo <- image_crop(img, sprintf("%dx%d+0+%d", w, h_util, y_ini))
    return(ocr(corpo, engine = tesseract("por")))
  } else {
    col_esq <- image_crop(img, sprintf("%dx%d+0+%d", round(w * 0.50), h_util, y_ini))
    col_dir <- image_crop(img, sprintf("%dx%d+%d+%d", round(w * 0.50), h_util, round(w * 0.50), y_ini))
    
    txt_esq <- ocr(col_esq, engine = tesseract("por"))
    txt_dir <- ocr(col_dir, engine = tesseract("por"))
    return(paste(txt_esq, txt_dir, sep = "\n"))
  }
}

# Extrai todas as páginas úteis (~40 segundos com dpi = 300)
texto_paginas_corrigido <- map_chr(paginas_uteis, ler_pagina_inteligente)

# Limpa ruídos preservando siglas (SUS, IDEMA, SAMU, ENEM, CAERN, etc.)
texto_limpo <- texto_paginas_corrigido %>%
  paste(collapse = "\n") %>%
  str_replace_all("-\\s*\n\\s*", "") %>%                          # Junta palavras hifenizadas
  str_remove_all("(?m)^\\s*\\(?[0-9oOQ]{1,3}\\)?\\s*$") %>%        # Remove círculo numérico isolado (017, (o))
  str_remove_all("(?m)^\\s*[A-ZÁÉÍÓÚÂÊÔÃÕÇ0-9\\s,.-]{10,}$") %>%   # Remove linhas que são SÓ títulos em caixa alta
  str_replace_all("[[:space:]]+", " ") %>%
  str_trim()

# Salva o corpus e gera o Excel para o ManifestoBERTa
writeLines(texto_limpo, "plano_de_governo_allyson.txt", useBytes = TRUE)
sentencas <- tokenize_sentences(texto_limpo)[[1]]

df_plano <- tibble(
  id = seq_along(sentencas),
  texto = sentencas,
  codigo_marpor = NA_character_
)

write_xlsx(df_plano, "plano_governo_allyson_marpor2.xlsx")
cat("Total de sentenças extraídas:", nrow(df_plano), "\n")

