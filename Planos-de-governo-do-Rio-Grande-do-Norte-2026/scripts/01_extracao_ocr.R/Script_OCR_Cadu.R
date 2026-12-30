#Script PDF´s Candidato Allyson Bezerra
#Diponível em : https://divulgacandcontas.tse.jus.br/divulga/#/candidato/NORDESTE/RN/20322002026/200002535255/2026/RN
#Packages
library(tesseract)
library(pdftools)
library(tidyverse)
library(tokenizers)
library(writexl)

# 1. Baixar o modelo de idioma português 
tesseract_download("por")

# 2. Agora extrair o texto do PDF via OCR
cdtexto_paginas <- pdf_ocr_text("PROGRAMA_DE_GOVERNO_CADU.pdf", language = "por")


# Conferir as primeiras linhas da página 1 para ver se a letra "r" voltou
cat(substr(texto_paginas[1], 1, 500))

cat(cdtexto_paginas[4])

# 3. Definir exatamente as páginas inúteis identificadas no PDF (capas)
cdpaginas_inuteis <- c(1, 2, 9, 10, 14, 15, 19, 20, 24, 25, 29, 30, 34, 35, 39 ,40 ,44 ,45, 49 , 50 , 54 , 55 , 59 , 60 , 61 , 64 , 65 , 69 , 70 , 74 )

# 4. Remover essas páginas do vetor extraído pelo OCR
cdtexto_util <- cdtexto_paginas[-cdpaginas_inuteis]

# 5. Limpar cabeçalhos, rodapés, faixas de título e títulos enumerados de eixos/diretrizes
cdtexto_limpo <- cdtexto_util %>%
  # 1. Remove cabeçalho superior (ex: PLANO DE GOVERNO CADU XAVIER | APRESENTAÇÃO ou EIXO 13)
  str_remove_all("(?i)PLANO DE GOVERNO CADU XAVIER\\s*\\|\\s*[^\\r\\n]+") %>%
  
  # 2. Remove rodapé inferior (ex: RN QUE CRESCE CUIDANDO DE GENTE | 4)
  str_remove_all("(?i)RN QUE CRESCE CUIDANDO DE GENTE\\s*\\|\\s*\\d+") %>%
  
  # 3. Remove linhas inteiras em CAIXA ALTA (faixas vermelhas: TREZE EIXOS..., SETE DIRETRIZES..., EFETIVIDADE:...)
  str_remove_all("\\b[A-ZÁÉÍÓÚÂÊÔÃÕÇ]{2,}(?:\\s+[A-ZÁÉÍÓÚÂÊÔÃÕÇ,.-]{2,}){3,}\\b") %>%
  # 4. Remove títulos enumerados de eixos e diretrizes (ex: "11. Infraestrutura...", "7. Juventude...")
  #    Regra: linha que começa com "número + ponto + letra maiúscula" e NÃO termina com pontuação final (. ! ?)
  str_remove_all("(?m)^\\s*\\d{1,2}\\.\\s+[A-ZÁÉÍÓÚÂÊÔÃÕÇ][^\\r\\n.!?:]+\\s*$") %>%
  
  # 5. Reforço para títulos específicos caso venham colados na mesma linha do texto
  str_remove_all(paste0(
    "(?i)\\b(",
    "RN QUE CRESCE CUIDANDO DE GENTE|",
    "APRESENTA[ÇC][ÃA]O|",
    "VIS[ÃA]O POL[ÍI]TICA DO EIXO|",
    "DIAGN[ÓO]STICO,\\s*DESAFIOS E OPORTUNIDADES|",
    "ONDE QUEREMOS CHEGAR|",
    "DIRETRIZES ESTRAT[ÉE]GICAS|",
    "RESULTADOS ESPERADOS|",
    "S[ÍI]NTESE DO EIXO\\s*\\d+|",
    "UMA VIS[ÃA]O INTEGRADA DE DESENVOLVIMENTO|",
    "UM PROGRAMA CONSTRU[ÍI]DO COM MUITAS M[ÃA]OS|",
    "TREZE EIXOS PARA TRANSFORMAR O RIO GRANDE DO NORTE|",
    "SETE DIRETRIZES QUE ATRAVESSAM TODO O PROGRAMA|",
    "EFETIVIDADE:\\s*A POL[ÍI]TICA P[ÚU]BLICA NA VIDA REAL",
    ")\\b"
  )) %>%
  
  # 6. Remove números de página soltos nas bordas das linhas
  str_replace_all("(?m)^\\s*\\d+\\s*$|\\s*\\|\\s*\\d+\\s*$", " ") %>%
  
  # 7. Junta todas as páginas/linhas em um único bloco de texto
  paste(collapse = " ") %>%
  
  # 8. Une palavras quebradas por hífen no fim da linha
  str_replace_all("-\\s+", "") %>%
  
  # 9. Remove eventuais símbolos de lista (bullets) lidos como caracteres isolados
  str_replace_all("\\b[•▪■o]\\s+(?=[A-ZÁÉÍÓÚÂÊÔÃÕÇ])", "") %>%
  
  # 10. Normaliza espaços múltiplos e quebras de linha
  str_replace_all("[[:space:]]+", " ") %>%
  str_trim()


cdtexto_limpo


#salvar o corpus usado em txt para servir de fonte de contexto pro modelo da MARPOR
writeLines(cdtexto_limpo, "plano_de_governo_cadu.txt", useBytes = TRUE)


# 4. Quebrar em sentenças iniciais
cdsentencas <- tokenize_sentences(cdtexto_limpo)[[1]]

# 5. Montar a tabela pronta para codificação MARPOR
cddf_plano <- tibble(
  id = seq_along(cdsentencas),
  texto = cdsentencas,
  codigo_marpor = NA_character_
)

# 6. Exportar para Excel
write_xlsx(cddf_plano, "plano_governo_cadu_marpor.xlsx")
