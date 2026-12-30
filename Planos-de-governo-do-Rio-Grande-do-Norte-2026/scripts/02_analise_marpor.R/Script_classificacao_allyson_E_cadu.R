library(tidyverse)
library(readxl)
library(manifestoR)
library(dplyr)

# 1. Função auxiliar para ler, limpar e calcular porcentagens de cada planilha
processar_plano <- function(caminho_arquivo, nome_candidato) {
  read_excel(caminho_arquivo) %>%
    mutate(
      codigo_3d = str_extract(as.character(codigo_marpor), "^\\d{3}"),
      codigo_3d = ifelse(is.na(codigo_3d), "000", codigo_3d)
    ) %>%
    count(codigo_3d, codigo_marpor) %>% # Mantém o rótulo completo para os rankings
    group_by(codigo_3d) %>%
    summarise(
      codigo_marpor = first(codigo_marpor),
      n = sum(n),
      .groups = "drop"
    ) %>%
    mutate(
      candidato = nome_candidato,
      total = sum(n),
      porcentagem = (n / total) * 100,
      variavel = paste0("per", codigo_3d)
    ) %>%
    select(candidato, total, codigo_3d, codigo_marpor, variavel, n, porcentagem)
}

# 2. Processar os dois arquivos Excel
plano_1 <- processar_plano("plano_allyson_codificado.xlsx", "Allyson Bezerra")
plano_2 <- processar_plano("plano_cadu_codificado.xlsx", "Cadu Xavier")

# 3. Rankings individuais dos temas mais frequentes 
ranking_allyson <- plano_1 %>%
  arrange(desc(porcentagem)) %>%
  mutate(percentual = round(porcentagem, 2)) %>%
  select(codigo_3d, codigo_marpor, n, percentual)

ranking_cadu <- plano_2 %>%
  arrange(desc(porcentagem)) %>%
  mutate(percentual = round(porcentagem, 2)) %>%
  select(codigo_3d, codigo_marpor, n, percentual)

print(ranking_allyson, n = 15)
print(ranking_cadu, n = 15)

# ==============================================================================
# Pacotes
# ==============================================================================
# install.packages(c("flextable", "officer"))
library(tidyverse)
library(manifestoR)
library(readxl)
library(flextable)
library(officer)

# ==============================================================================
# Tabela 4 – Top 10 de cada candidato (nomes em português)
# ==============================================================================

# 0. Dicionário completo das 56 categorias do MARPOR em português (PT-BR)
dicionario_marpor_pt <- c(
  "000" = "Sem código / Geral",
  "101" = "Relações Exteriores Especiais: Positivo",
  "102" = "Relações Exteriores Especiais: Negativo",
  "103" = "Anti-imperialismo",
  "104" = "Forças Armadas / Militarismo: Positivo",
  "105" = "Forças Armadas / Militarismo: Negativo",
  "106" = "Paz",
  "107" = "Internacionalismo: Positivo",
  "108" = "Integração Regional / Europeia: Positivo",
  "109" = "Internacionalismo: Negativo",
  "110" = "Integração Regional / Europeia: Negativo",
  "201" = "Liberdade e Direitos Humanos",
  "202" = "Democracia",
  "203" = "Constitucionalismo: Positivo",
  "204" = "Constitucionalismo: Negativo",
  "301" = "Descentralização / Federalismo",
  "302" = "Centralização",
  "303" = "Eficiência Governamental e Administrativa",
  "304" = "Corrupção Política (Combate à)",
  "305" = "Autoridade Política",
  "401" = "Economia de Livre Mercado",
  "402" = "Incentivos Econômicos: Positivo",
  "403" = "Regulação de Mercado",
  "404" = "Planejamento Econômico",
  "405" = "Corporativismo / Economia Mista",
  "406" = "Protecionismo: Positivo",
  "407" = "Protecionismo: Negativo",
  "408" = "Objetivos Econômicos Gerais",
  "409" = "Gestão Keynesiana da Demanda",
  "410" = "Crescimento Econômico: Positivo",
  "411" = "Tecnologia e Infraestrutura",
  "412" = "Economia Controlada",
  "413" = "Nacionalização / Estatização",
  "414" = "Ortodoxia Econômica",
  "415" = "Análise Marxista",
  "416" = "Economia Anticrescimento / Sustentável",
  "501" = "Proteção Ambiental",
  "502" = "Cultura: Positivo",
  "503" = "Igualdade: Positivo",
  "504" = "Expansão do Estado de Bem-Estar",
  "505" = "Limitação do Estado de Bem-Estar",
  "506" = "Expansão da Educação",
  "507" = "Limitação da Educação",
  "601" = "Modo de Vida Nacional: Positivo",
  "602" = "Modo de Vida Nacional: Negativo",
  "603" = "Moralidade Tradicional: Positivo",
  "604" = "Moralidade Tradicional: Negativo",
  "605" = "Lei e Ordem (Segurança Pública)",
  "606" = "Harmonia Cívica",
  "607" = "Multiculturalismo: Positivo",
  "608" = "Multiculturalismo: Negativo",
  "701" = "Trabalhadores / Sindicatos: Positivo",
  "702" = "Trabalhadores / Sindicatos: Negativo",
  "703" = "Agricultura e Agricultores: Positivo",
  "704" = "Classe Média e Grupos Profissionais",
  "705" = "Grupos Minoritários Subprivilegiados",
  "706" = "Grupos Demográficos Não-Econômicos"
)

# 1. Prepara o Top 10 de cada candidato já traduzido pelo codigo_3d
top10_allyson <- ranking_allyson %>%
  filter(codigo_3d != "000") %>% # Remova esta linha se quiser incluir "Sem código"
  slice_head(n = 10) %>%
  mutate(
    Pos = paste0(row_number(), "º"),
    Tema_Allyson = recode(codigo_3d, !!!dicionario_marpor_pt),
    Perc_Allyson = format(round(percentual, 2), decimal.mark = ",")
  ) %>%
  select(Pos, Tema_Allyson, n_Allyson = n, Perc_Allyson)

top10_cadu <- ranking_cadu %>%
  filter(codigo_3d != "000") %>% # Remova esta linha se quiser incluir "Sem código"
  slice_head(n = 10) %>%
  mutate(
    Pos = paste0(row_number(), "º"),
    Tema_Cadu = recode(codigo_3d, !!!dicionario_marpor_pt),
    Perc_Cadu = format(round(percentual, 2), decimal.mark = ",")
  ) %>%
  select(Pos, Tema_Cadu, n_Cadu = n, Perc_Cadu)

# 2. Junta lado a lado e adiciona a linha de total do Top 10
tabela4_df <- left_join(top10_allyson, top10_cadu, by = "Pos") %>%
  bind_rows(
    tibble(
      Pos = "Total",
      Tema_Allyson = "Soma das 10 principais categorias",
      n_Allyson = sum(top10_allyson$n_Allyson),
      Perc_Allyson = format(
        round(sum(as.numeric(str_replace(top10_allyson$Perc_Allyson, ",", "."))), 2),
        decimal.mark = ","
      ),
      Tema_Cadu = "Soma das 10 principais categorias",
      n_Cadu = sum(top10_cadu$n_Cadu),
      Perc_Cadu = format(
        round(sum(as.numeric(str_replace(top10_cadu$Perc_Cadu, ",", "."))), 2),
        decimal.mark = ","
      )
    )
  )

# 3. Formata no padrão acadêmico (ABNT / APA) e exporta para Word (.docx)
ft_tabela4 <- flextable(tabela4_df) %>%
  set_header_labels(
    Pos = "Pos.",
    Tema_Allyson = "Categoria Temática (MARPOR)",
    n_Allyson = "n",
    Perc_Allyson = "%",
    Tema_Cadu = "Categoria Temática (MARPOR)",
    n_Cadu = "n",
    Perc_Cadu = "%"
  ) %>%
  add_header_row(
    values = c("", "Allyson Bezerra (União Brasil)", "Cadu Xavier (PT)"),
    colwidths = c(1, 3, 3)
  ) %>%
  theme_booktabs() %>%
  align(align = "center", part = "header") %>%
  align(j = c(1, 3, 4, 6, 7), align = "center", part = "body") %>%
  align(j = c(2, 5), align = "left", part = "body") %>%
  bold(part = "header") %>%
  bold(i = 11, part = "body") %>%
  hline(i = 10, border = fp_border(color = "black", width = 1)) %>%
  fontsize(size = 9, part = "all") %>%
  font(fontname = "Times New Roman", part = "all") %>%
  autofit()

# Visualiza no RStudio
print(ft_tabela4)

# Salva em alta resolução (opcional; requer o pacote webshot2)
save_as_image(ft_tabela4, path = "ft_tabela4.png")

# Salva o arquivo Word pronto
save_as_docx(
  "Tabela 4 – Dez categorias temáticas mais frequentes nos planos de governo" = ft_tabela4,
  path = "Tabela4_Top10_Temas.docx"
)

# ==============================================================================
# Escalas do manifestoR
# ==============================================================================

# 4. Junta ambos no formato largo (wide) exigido pelo manifestoR
df_comparativo <- bind_rows(plano_1, plano_2) %>%
  select(candidato, total, variavel, porcentagem) %>%
  pivot_wider(
    names_from = variavel,
    values_from = porcentagem,
    values_fill = 0
  )

# 5. Calcula as escalas gerais do manifestoR
escalas_comparadas <- tibble(
  candidato = df_comparativo$candidato,
  total_frases = df_comparativo$total,
  rile = rile(df_comparativo),
  logit_rile = logit_rile(df_comparativo)
)
print(escalas_comparadas)

# Lista os códigos oficiais do RILE com o prefixo "per"
codigos_rile_com_per <- paste0("per", c(rile_r(), rile_l()))

# 6. Escala alternativa para o Brasil (Tarouco e Madeira, 2013)
codigos_tm_esquerda <- c("per403", "per404", "per412", "per415", "per504", "per701")
codigos_tm_direita  <- c("per104", "per401", "per402", "per414", "per505", "per704")

resumo_completo <- df_comparativo %>%
  mutate(
    direita_tm = round(rowSums(select(., any_of(codigos_tm_direita))), 2),
    esquerda_tm = round(rowSums(select(., any_of(codigos_tm_esquerda))), 2),
    neutros_tm = round(100 - (direita_tm + esquerda_tm), 2),
    escala_tarouco_madeira = round(direita_tm - esquerda_tm, 2)
  ) %>%
  select(
    candidato, total,
    direita_tm, esquerda_tm, neutros_tm, escala_tarouco_madeira
  )

print(resumo_completo)
write.csv2(as.data.frame(resumo_completo), "resumo_completo.csv", row.names = FALSE)
View(resumo_completo)

# Filtra apenas o que NÃO está no RILE e pega os 10 principais de cada candidato
temas_neutros_ranking <- bind_rows(plano_1, plano_2) %>%
  filter(!variavel %in% codigos_rile_com_per) %>%
  group_by(candidato) %>%
  slice_max(order_by = porcentagem, n = 10) %>%
  mutate(porcentagem = round(porcentagem, 2)) %>%
  select(candidato, codigo_3d, codigo_marpor, n, porcentagem)

# Visualiza no console e abre a aba de tabela no RStudio
print(temas_neutros_ranking, n = 20)
View(temas_neutros_ranking)

# Salva em CSV padrão brasileiro (separado por ponto e vírgula)
write.csv2(as.data.frame(temas_neutros_ranking), "temas_neutros.csv", row.names = FALSE)

# Resumo geral da composição ideológica e impacto do código 503
resumo_composicao <- df_comparativo %>%
  mutate(
    direita_rile = round(rowSums(select(., any_of(paste0("per", rile_r())))), 2),
    esquerda_rile = round(rowSums(select(., any_of(paste0("per", rile_l())))), 2),
    rile_oficial = round(direita_rile - esquerda_rile, 2),
    
    # Total de temas fora do RILE (neutros)
    neutros_total = round(100 - (direita_rile + esquerda_rile), 2),
    
    # Isolando o peso do 503 (Equality: Positive) dentro dos neutros
    peso_503 = round(per503, 2),
    neutros_sem_503 = round(neutros_total - peso_503, 2),
    
    # Simulação: como ficaria o RILE se o 503 contasse como esquerda
    rile_com_503_na_esquerda = round(direita_rile - (esquerda_rile + peso_503), 2)
  ) %>%
  select(
    candidato, total, rile_oficial, direita_rile, esquerda_rile,
    neutros_total, peso_503, neutros_sem_503, rile_com_503_na_esquerda
  )

print(resumo_composicao)
write.csv2(as.data.frame(resumo_composicao), "resumo_composição.csv", row.names = FALSE)


# 6.1 Decomposição do RILE (o que puxa cada candidato para esquerda vs. direita?)
decomposicao_rile <- df_comparativo %>%
  mutate(
    rile_liquido = rile(.),
    peso_direita = rowSums(select(., any_of(paste0("per", rile_r())))),
    peso_esquerda = rowSums(select(., any_of(paste0("per", rile_l())))),
    temas_neutros_ou_nao_rile = round(100 - (peso_direita + peso_esquerda), 2)
  ) %>%
  select(candidato, rile_liquido, peso_direita, peso_esquerda, temas_neutros_ou_nao_rile)

print(decomposicao_rile)

# 7. Saliência nos 7 grandes domínios do MARPOR
dominios_marpor <- bind_rows(plano_1, plano_2) %>%
  mutate(
    codigo_num = as.numeric(codigo_3d),
    dominio = case_when(
      codigo_num == 0 ~ "0. Sem código / Geral",
      codigo_num >= 100 & codigo_num < 200 ~ "1. Relações Exteriores",
      codigo_num >= 200 & codigo_num < 300 ~ "2. Liberdade e Democracia",
      codigo_num >= 300 & codigo_num < 400 ~ "3. Sistema Político e Gestão",
      codigo_num >= 400 & codigo_num < 500 ~ "4. Economia",
      codigo_num >= 500 & codigo_num < 600 ~ "5. Bem-Estar e Qualidade de Vida",
      codigo_num >= 600 & codigo_num < 700 ~ "6. Tecido Social e Segurança",
      codigo_num >= 700 & codigo_num < 800 ~ "7. Grupos Sociais"
    )
  ) %>%
  group_by(candidato, dominio) %>%
  summarise(percentual = round(sum(porcentagem), 2), .groups = "drop") %>%
  pivot_wider(names_from = candidato, values_from = percentual, values_fill = 0) %>%
  mutate(diferenca_allyson_cadu = round(`Allyson Bezerra` - `Cadu Xavier`, 2))

print(dominios_marpor)

# 8. Top 15 maiores diferenças temáticas específicas (com o nome do tema incluído)
diferencas_especificas <- bind_rows(plano_1, plano_2) %>%
  group_by(codigo_3d) %>%
  mutate(tema = first(codigo_marpor)) %>%
  ungroup() %>%
  select(candidato, codigo_3d, tema, porcentagem) %>%
  pivot_wider(names_from = candidato, values_from = porcentagem, values_fill = 0) %>%
  mutate(
    Allyson = round(`Allyson Bezerra`, 2),
    Cadu = round(`Cadu Xavier`, 2),
    dif_pp = round(Allyson - Cadu, 2)
  ) %>%
  select(codigo_3d, tema, Allyson, Cadu, dif_pp) %>%
  arrange(desc(abs(dif_pp)))

print(diferencas_especificas, n = 15)

# 9. Escalas dimensionais customizadas
cols_necessarias <- c(
  "per401", "per402", "per414", "per403", "per404", "per412", "per413",
  "per503", "per504", "per506", "per303", "per605", "per201", "per705", "per706"
)
for (col in cols_necessarias) {
  if (!col %in% names(df_comparativo)) df_comparativo[[col]] <- 0
}

escalas_customizadas <- tibble(
  candidato = df_comparativo$candidato,
  eixo_economico_logit = scale_logit(
    df_comparativo,
    pos = c("per401", "per402", "per414"),
    neg = c("per403", "per404", "per412", "per413")
  ),
  eixo_gestao_vs_social_logit = scale_logit(
    df_comparativo,
    pos = c("per303", "per414"),
    neg = c("per503", "per504", "per506")
  ),
  eixo_seguranca_vs_direitos_logit = scale_logit(
    df_comparativo,
    pos = c("per605"),
    neg = c("per201", "per705", "per706")
  )
)
print(escalas_customizadas)

# 10. Bootstrap de incerteza estatística (1.000 reamostragens por candidato)
simular_bootstrap <- function(caminho_arquivo, nome_candidato, n_sim = 1000) {
  dados_brutos <- read_excel(caminho_arquivo) %>%
    mutate(
      codigo_3d = str_extract(as.character(codigo_marpor), "^\\d{3}"),
      codigo_3d = ifelse(is.na(codigo_3d), "000", codigo_3d)
    )
  
  set.seed(2026)
  valores_rile <- replicate(n_sim, {
    amostra <- dados_brutos %>% slice_sample(prop = 1, replace = TRUE)
    prop_sim <- amostra %>%
      count(codigo_3d) %>%
      mutate(pct = (n / nrow(amostra)) * 100, var = paste0("per", codigo_3d)) %>%
      select(var, pct) %>%
      pivot_wider(names_from = var, values_from = pct, values_fill = 0)
    rile(prop_sim)
  })
  
  tibble(
    candidato = nome_candidato,
    media_rile = round(mean(valores_rile), 2),
    ic_inferior_95 = round(quantile(valores_rile, 0.025), 2),
    ic_superior_95 = round(quantile(valores_rile, 0.975), 2),
    erro_padrao = round(sd(valores_rile), 2)
  )
}

bootstrap_resultados <- bind_rows(
  simular_bootstrap("plano_allyson_codificado.xlsx", "Allyson Bezerra"),
  simular_bootstrap("plano_cadu_codificado.xlsx", "Cadu Xavier")
)
print(bootstrap_resultados)

# 11. Gráfico comparativo (sem "%" nas barras e sem códigos nos temas)
traducao_marpor <- c(
  "301" = "Federalismo",
  "303" = "Eficiência Governamental",
  "410" = "Crescimento Econômico",
  "411" = "Tecnologia e Infraestrutura",
  "416" = "Economia Anticrescimento",
  "501" = "Proteção Ambiental",
  "502" = "Cultura: Positivo",
  "503" = "Igualdade: Positivo",
  "607" = "Multiculturalismo: Positivo",
  "703" = "Agricultura e Meio Rural",
  "706" = "Grupos Não Econômicos"
)

codigos_top_neutros <- unique(temas_neutros_ranking$codigo_3d)

dados_grafico_neutros <- bind_rows(plano_1, plano_2) %>%
  filter(!variavel %in% codigos_rile_com_per, codigo_3d %in% codigos_top_neutros) %>%
  select(candidato, codigo_3d, porcentagem) %>%
  complete(candidato, codigo_3d, fill = list(porcentagem = 0)) %>%
  mutate(
    tema_pt = recode(codigo_3d, !!!traducao_marpor),
    # Ordena do maior para o menor valor máximo
    tema_pt = fct_reorder(tema_pt, porcentagem, .fun = max),
    # Ordem dos fatores: Cadu na barra superior e Allyson na inferior
    candidato = factor(candidato, levels = c("Allyson Bezerra", "Cadu Xavier")),
    # Duas casas decimais, vírgula e sem o símbolo "%"
    label_num = format(round(porcentagem, 2), nsmall = 2, decimal.mark = ",", trim = TRUE)
  )

grafico_neutros <- ggplot(dados_grafico_neutros, aes(x = porcentagem, y = tema_pt, fill = candidato)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.65) +
  geom_text(
    aes(label = label_num),
    position = position_dodge(width = 0.72),
    hjust = -0.18,
    size = 3.5,
    color = "#333333"
  ) +
  scale_fill_manual(
    values = c("Cadu Xavier" = "#B83A33", "Allyson Bezerra" = "#1D4966"),
    breaks = c("Cadu Xavier", "Allyson Bezerra")
  ) +
  scale_x_continuous(
    limits = c(0, 21),
    breaks = seq(0, 20, by = 5),
    expand = c(0, 0)
  ) +
  labs(
    x = NULL,
    y = NULL,
    fill = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0, size = 12.5, margin = margin(b = 12)),
    plot.caption = element_text(hjust = 0, size = 9.5, color = "gray30", margin = margin(t = 12)),
    legend.position = "top",
    legend.text = element_text(size = 11, color = "#222222"),
    legend.key.size = unit(0.45, "cm"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(linetype = "dashed", color = "gray82"),
    axis.text.y = element_text(color = "#222222", size = 10.5),
    axis.text.x = element_text(color = "#444444", size = 10),
    plot.margin = margin(15, 25, 15, 15)
  )

print(grafico_neutros)

ggsave("grafico1_opiniao_publica.png", plot = grafico_neutros, width = 9.5, height = 6.5, dpi = 300, bg = "white")
# Salvar em alta resolução (opcional)
ggsave("comparativo_temas_neutros.png", plot = grafico_neutros, width = 10, height = 7, dpi = 300, bg = "white")

# ==============================================================================
# 1. Análises complementares (HHI de concentração + robustez do RILE sem 305)
# ==============================================================================

# A. Índice de concentração temática (Herfindahl-Hirschman - HHI)
# Mede se o plano concentra propostas em poucos temas (perto de 1) ou pulveriza (perto de 0)
concentracao_tematica <- bind_rows(plano_1, plano_2) %>%
  group_by(candidato) %>%
  summarise(
    total_frases = first(total),
    categorias_usadas = n(),
    hhi = round(sum((porcentagem / 100)^2), 4),
    hhi_normalizado = round((hhi - (1 / categorias_usadas)) / (1 - (1 / categorias_usadas)), 4),
    .groups = "drop"
  )

print(concentracao_tematica)

# B. Teste de robustez do RILE (excluindo o código 305 - Political Authority)
rile_sem_305 <- df_comparativo %>%
  mutate(
    # Remove "305" da lista oficial de direita do manifestoR
    direita_sem_305 = rowSums(select(., any_of(paste0("per", setdiff(rile_r(), "305"))))),
    esquerda_padrao = rowSums(select(., any_of(paste0("per", rile_l())))),
    rile_original = rile(.),
    rile_ajustado_sem_305 = round(direita_sem_305 - esquerda_padrao, 2)
  ) %>%
  select(candidato, rile_original, rile_ajustado_sem_305, direita_sem_305, esquerda_padrao)

print(rile_sem_305)

# ==============================================================================
# 2. Gráficos prontos para publicação (estilo acadêmico)
# ==============================================================================

# Paleta de cores acessível para daltônicos e impressão em P&B
cores_candidatos <- c("Allyson Bezerra" = "#1B4F72", "Cadu Xavier" = "#B03A2E")

# Tema limpo padrão para periódicos científicos
tema_artigo <- theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "gray30"),
    axis.title = element_text(face = "bold", size = 11),
    legend.position = "top",
    legend.title = element_blank()
  )

# ------------------------------------------------------------------------------
# Figura 1: posicionamento na escala RILE com intervalo de confiança (bootstrap)
# ------------------------------------------------------------------------------
fig1 <- ggplot(bootstrap_resultados, aes(x = media_rile, y = candidato, color = candidato)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray40", linewidth = 0.8) +
  geom_errorbarh(aes(xmin = ic_inferior_95, xmax = ic_superior_95), height = 0.15, linewidth = 1.1) +
  geom_point(size = 4) +
  geom_text(
    aes(label = sprintf("%.2f [%.1f; %.1f]", media_rile, ic_inferior_95, ic_superior_95)),
    vjust = -1.3, size = 3.8, fontface = "bold", show.legend = FALSE
  ) +
  scale_color_manual(values = cores_candidatos) +
  scale_x_continuous(limits = c(-25, 20), breaks = seq(-25, 20, 5)) +
  annotate("text", x = -18, y = 0.6, label = "← Esquerda", color = "gray40", size = 3.5, fontface = "italic") +
  annotate("text", x = 12, y = 0.6, label = "Direita →", color = "gray40", size = 3.5, fontface = "italic") +
  labs( #Figura 1. Posicionamento Ideológico na Escala RILE (IC 95% via Bootstrap
    #Estimativas baseadas em reamostragem de quase-frases (1.000 iterações),
    x = "Pontuação na Escala RILE (-100 = Extrema Esquerda | +100 = Extrema Direita)",
    y = NULL
  ) +
  tema_artigo +
  theme(legend.position = "none")

print(fig1)
ggsave("Figura1_RILE_Bootstrap.png", fig1, width = 8, height = 4, dpi = 300)

# ------------------------------------------------------------------------------
# Figura 2: distribuição percentual por grandes domínios do MARPOR
# ------------------------------------------------------------------------------
df_dominios_plot <- bind_rows(plano_1, plano_2) %>%
  mutate(
    dominio = case_when(
      str_starts(codigo_3d, "1") ~ "1. Relações Exteriores",
      str_starts(codigo_3d, "2") ~ "2. Liberdade e Democracia",
      str_starts(codigo_3d, "3") ~ "3. Sistema Político e Gestão",
      str_starts(codigo_3d, "4") ~ "4. Economia",
      str_starts(codigo_3d, "5") ~ "5. Bem-Estar e Qualidade de Vida",
      str_starts(codigo_3d, "6") ~ "6. Tecido Social e Segurança",
      str_starts(codigo_3d, "7") ~ "7. Grupos Sociais",
      TRUE ~ "0. Não Codificado"
    )
  ) %>%
  group_by(candidato, dominio) %>%
  summarise(percentual = sum(porcentagem), .groups = "drop")

fig2 <- ggplot(df_dominios_plot, aes(x = percentual, y = fct_rev(dominio), fill = candidato)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.68) +
  geom_text(
    aes(label = sprintf("%.1f", percentual)),
    position = position_dodge(width = 0.75),
    hjust = -0.15,
    size = 3.5
  ) +
  scale_fill_manual(values = cores_candidatos) +
  scale_x_continuous(limits = c(0, 58)) +
  labs(
    title = NULL,
    x = "Percentual do Programa de Governo",
    y = NULL
  ) +
  tema_artigo


print(fig2)
ggsave("Figura2_Dominios_MARPOR.png", fig2, width = 9, height = 5, dpi = 300)

# ------------------------------------------------------------------------------
# Dicionário de tradução das categorias MARPOR (baseado no codigo_3d)
# ------------------------------------------------------------------------------
dicionario_marpor <- c(
  "101" = "Relações Exteriores Especiais (+)",
  "102" = "Relações Exteriores Especiais (-)",
  "103" = "Anti-imperialismo",
  "104" = "Forças Armadas (+)",
  "105" = "Forças Armadas (-)",
  "106" = "Paz",
  "107" = "Internacionalismo (+)",
  "108" = "Integração Regional/Europeia (+)",
  "109" = "Internacionalismo (-)",
  "110" = "Integração Regional/Europeia (-)",
  "201" = "Liberdade e Direitos Humanos",
  "202" = "Democracia",
  "203" = "Constitucionalismo (+)",
  "204" = "Constitucionalismo (-)",
  "301" = "Descentralização",
  "302" = "Centralização",
  "303" = "Eficiência Governamental e Administrativa",
  "304" = "Corrupção Política",
  "305" = "Autoridade Política",
  "401" = "Economia de Livre Mercado",
  "402" = "Incentivos Econômicos",
  "403" = "Regulação de Mercado",
  "404" = "Planejamento Econômico",
  "405" = "Corporativismo / Economia Mista",
  "406" = "Protecionismo (+)",
  "407" = "Protecionismo (-)",
  "408" = "Metas Econômicas",
  "409" = "Gestão Keynesiana da Demanda",
  "410" = "Crescimento Econômico (+)",
  "411" = "Tecnologia e Infraestrutura",
  "412" = "Economia Controlada",
  "413" = "Nacionalização",
  "414" = "Ortodoxia Econômica",
  "415" = "Análise Marxista (+)",
  "416" = "Economia Anticrescimento / Sustentável",
  "501" = "Proteção Ambiental",
  "502" = "Cultura (+)",
  "503" = "Igualdade e Justiça Social",
  "504" = "Expansão do Estado de Bem-Estar",
  "505" = "Limitação do Estado de Bem-Estar",
  "506" = "Expansão da Educação",
  "507" = "Limitação da Educação",
  "601" = "Modo de Vida Nacional (+)",
  "602" = "Modo de Vida Nacional (-)",
  "603" = "Moralidade Tradicional (+)",
  "604" = "Moralidade Tradicional (-)",
  "605" = "Lei e Ordem",
  "606" = "Mentalidade Cívica / Coesão Social",
  "607" = "Multiculturalismo (+)",
  "608" = "Multiculturalismo (-)",
  "701" = "Grupos Trabalhistas (+)",
  "702" = "Grupos Trabalhistas (-)",
  "703" = "Agricultura e Agricultores (+)",
  "704" = "Classes Médias e Grupos Profissionais",
  "705" = "Grupos Minoritários Desfavorecidos",
  "706" = "Grupos Demográficos Não Econômicos",
  "000" = "Não Codificado"
)

# ------------------------------------------------------------------------------
# Figura 3: maiores divergências temáticas (dumbbell plot / gráfico de halteres)
# ------------------------------------------------------------------------------
df_dumbbell <- bind_rows(plano_1, plano_2) %>%
  select(candidato, codigo_3d, codigo_marpor, porcentagem) %>%
  pivot_wider(names_from = candidato, values_from = porcentagem, values_fill = 0) %>%
  mutate(
    dif_abs = abs(`Allyson Bezerra` - `Cadu Xavier`),
    # Busca a tradução pelo codigo_3d; se não achar, usa o original truncado
    nome_pt = coalesce(dicionario_marpor[as.character(codigo_3d)], codigo_marpor),
    rotulo = str_trunc(nome_pt, 48)
  ) %>%
  arrange(desc(dif_abs)) %>%
  slice_head(n = 12) # Top 12 maiores diferenças

df_dumbbell_long <- df_dumbbell %>%
  pivot_longer(cols = c("Allyson Bezerra", "Cadu Xavier"), names_to = "candidato", values_to = "pct")

fig3 <- ggplot() +
  geom_segment(
    data = df_dumbbell,
    aes(
      x = `Allyson Bezerra`, xend = `Cadu Xavier`,
      y = reorder(rotulo, dif_abs), yend = reorder(rotulo, dif_abs)
    ),
    color = "gray65", linewidth = 1.2
  ) +
  geom_point(
    data = df_dumbbell_long,
    aes(x = pct, y = rotulo, color = candidato),
    size = 3.8
  ) +
  scale_color_manual(values = cores_candidatos) +
  scale_x_continuous(limits = c(0, 23)) +
  labs(
    title = NULL,
    subtitle = NULL,
    x = "Ênfase no Programa",
    y = NULL
  ) +
  tema_artigo

print(fig3)
ggsave("Figura3_Divergencias_Tematicas.png", fig3, width = 9.5, height = 5.5, dpi = 300)


# ==============================================================================
# Teste de sensibilidade
# ==============================================================================

# 1. Define os códigos oficiais do MARPOR (direita vs. esquerda)
cods_direita  <- c("104", "201", "203", "305", "401", "402", "407", "414", "505", "601", "603", "605", "606")
cods_esquerda <- c("103", "105", "106", "107", "202", "403", "404", "406", "412", "413", "504", "506", "701")

# 2. Função simples usando apenas R base
testar_robustez <- function(arquivo, nome) {
  df <- as.data.frame(read_excel(arquivo))
  
  # Extrai os 3 primeiros dígitos do código MARPOR
  cod <- str_extract(as.character(df$codigo_marpor), "^\\d{3}")
  cod[is.na(cod)] <- "000"
  
  # Limpa a coluna confianca_% (aceita número, vírgula ou símbolo %)
  conf_raw <- as.character(df[["confianca_%"]])
  conf_raw <- gsub("%", "", conf_raw)
  conf_raw <- gsub(",", ".", conf_raw)
  conf <- suppressWarnings(as.numeric(conf_raw))
  
  # Se o Excel salvou porcentagem como decimal (ex.: 0.85 exibido como 85%), ajusta para 0-100
  if (max(conf, na.rm = TRUE) <= 1.0) {
    conf <- conf * 100
  }
  
  cortes <- c(0, 40, 50, 60, 70, 80, 90)
  total_geral <- nrow(df)
  resultados <- list()
  
  for (i in seq_along(cortes)) {
    corte <- cortes[i]
    idx <- which(!is.na(conf) & conf >= corte)
    n_mantido <- length(idx)
    pct_mantido <- round((n_mantido / total_geral) * 100, 1)
    
    if (n_mantido > 0) {
      cod_sub <- cod[idx]
      n_dir <- sum(cod_sub %in% cods_direita)
      n_esq <- sum(cod_sub %in% cods_esquerda)
      
      rile_val <- round(((n_dir - n_esq) / n_mantido) * 100, 2)
      logit_val <- round(log((n_dir + 0.5) / (n_esq + 0.5)), 2)
    } else {
      rile_val <- NA
      logit_val <- NA
    }
    
    resultados[[i]] <- data.frame(
      candidato = nome,
      corte_confianca = corte,
      frases_mantidas = n_mantido,
      pct_corpus = pct_mantido,
      rile = rile_val,
      logit_rile = logit_val
    )
  }
  
  do.call(rbind, resultados)
}

# 3. Roda para os dois candidatos
res_allyson <- testar_robustez("plano_allyson_codificado.xlsx", "Allyson Bezerra")
res_cadu    <- testar_robustez("plano_cadu_codificado.xlsx", "Cadu Xavier")

tabela_final <- rbind(res_allyson, res_cadu)
print(tabela_final)