# Carregamento de bibliotecas
library(tidyverse)
library(ggplot2)
library(scales)
library (forcats)
library(fixest)
library(broom)
library(haven)
library(psych)
library(car)
library(rstatix)
library(pscl)              
library(pROC)              
library(ResourceSelection)
library(purrr)
library(stringr)
library(ggtext)
library(tidytext)
library(ggrepel)

# Localização do banco de dados
setwd('G:/Meu Drive/Cursos/Docência/Doutorado em Educação/3_Tese/Dados/PNP')

# Carregamento do banco de dados da PNP
dados_2019 = read.csv2('2019_ano-base_microdados_eficiencia_academica_2020.csv')
dados_2020 = read.csv2('2020_ano-base_microdados_eficiencia_academica_2021.csv')
dados_2021 = read.csv2('2021_ano-base_microdados_eficiencia_academica_2022.csv')
dados_2022 = read.csv2('2022_ano-base_microdados_eficiencia_academica_2023.csv')
dados_2023 = read.csv2('2023_ano-base_microdados_eficiencia_academica_2024.csv')

# Alterar variáveis para agrupar bancos de dados
dados_2019_mod = dados_2019 %>%
  # Apenas IF's
  filter(str_detect(Instituição, "^IF")) %>%
  # Tipo de curso
  filter((Tipo.de.Curso == 'Bacharelado')|(Tipo.de.Curso == 'Tecnologia')|(Tipo.de.Curso == 'Licenciatura')) %>%
  # Modalidade Presencial
  filter(Modalidade.de.Ensino == 'Educação Presencial') %>%
  # Seleciona apenas situações de matrícula de interesse
  filter((Situação.de.Matrícula == 'Abandono')|(Situação.de.Matrícula == 'Concluída')|
           (Situação.de.Matrícula == 'Desligada')|(Situação.de.Matrícula == 'Reprovado')) %>%
  # Adiciona coluna "ano"
  mutate(ano = "2019") %>%
  # Seleciona variáveis de interesse
  select(ano,Cor...Raça,Idade,Renda.Familiar,Sexo,Situação.de.Matrícula,Instituição,Tipo.de.Curso,Tipo.Oferta,
         Turno,Nome.de.Curso,Unidade.de.Ensino) %>%
  # Altera nome das variáveis
  rename(raca = Cor...Raça,id = Idade,sexo = Sexo,des = Situação.de.Matrícula,rfp = Renda.Familiar,
         inst = Instituição,nível = Tipo.de.Curso,tipo = Tipo.Oferta,turno = Turno,
         curso = Nome.de.Curso, campus = Unidade.de.Ensino) %>%
  # Altera categorização da variável sexo e rfp
  mutate(sexo = fct_recode(sexo,
                           "M" = "Masculino",
                           "F" = "Feminino")) %>%
  mutate(rfp = fct_recode(rfp,
                           "Não declarada" = "Não Declarada")) %>%
  # Retira dados anômalos
  filter(tipo != "Subsequente") %>%
  filter(tipo != "Concomitante")

dados_2020_mod = dados_2020 %>%
  # Apenas IF's
  filter(str_detect(Instituição, "^IF")) %>%
  # Tipo de curso
  filter((Tipo.de.Curso == 'Bacharelado')|(Tipo.de.Curso == 'Tecnologia')|(Tipo.de.Curso == 'Licenciatura')) %>%
  # Modalidade Presencial
  filter(Modalidade.de.Ensino == 'Educação Presencial') %>%
  # Seleciona apenas situações de matrícula de interesse
  filter((Situação.de.Matrícula == 'Abandono')|(Situação.de.Matrícula == 'Concluída')|
           (Situação.de.Matrícula == 'Desligada')|(Situação.de.Matrícula == 'Reprovado')) %>%
  # Adiciona coluna "ano"
  mutate(ano = "2020") %>%
  # Seleciona variáveis de interesse
  select(ano,Cor.Raça,Idade,Renda.Familiar,Sexo,Situação.de.Matrícula,Instituição,Tipo.de.Curso,Tipo.de.Oferta,
         Turno,Nome.de.Curso,Unidade.de.Ensino) %>%
  # Altera nome das variáveis
  rename(raca = Cor.Raça,id = Idade,sexo = Sexo,des = Situação.de.Matrícula,rfp = Renda.Familiar,
         inst = Instituição,nível = Tipo.de.Curso,tipo = Tipo.de.Oferta,turno = Turno,
         curso = Nome.de.Curso, campus = Unidade.de.Ensino) %>%
  # Altera categorização da variável raca
  mutate(raca = str_to_title(raca)) %>%
  # Altera categorização da variável raca e rfp
  mutate(raca = fct_recode(raca,
                          "Não declarada" = "Não Declarada")) %>%
  mutate(rfp = fct_recode(rfp,
                          "0,5<RFP<=1,0" = "0,5<RFP<=1",
                          "1,0<RFP<=1,5" = "1<RFP<=1,5"))

dados_2021_mod = dados_2021 %>%
  # Apenas IF's
  filter(str_detect(Instituição, "^IF")) %>%
  # Tipo de curso
  filter((Tipo.de.Curso == 'Bacharelado')|(Tipo.de.Curso == 'Tecnologia')|(Tipo.de.Curso == 'Licenciatura')) %>%
  # Modalidade Presencial
  filter(Modalidade.de.Ensino == 'Educação Presencial') %>%
  # Seleciona apenas situações de matrícula de interesse
  filter((Situação.de.Matrícula == 'Abandono')|(Situação.de.Matrícula == 'Concluída')|
           (Situação.de.Matrícula == 'Desligada')|(Situação.de.Matrícula == 'Reprovado')) %>%
  # Adiciona coluna "ano"
  mutate(ano = "2021") %>%
  # Seleciona variáveis de interesse
  select(ano,Cor...Raça,Idade,Renda.Familiar,Sexo,Situação.de.Matrícula,Instituição,Tipo.de.Curso,Tipo.de.Oferta,
         Turno,Nome.de.Curso,Unidade.de.Ensino) %>%
  # Altera nome das variáveis
  rename(raca = Cor...Raça,id = Idade,sexo = Sexo,des = Situação.de.Matrícula,rfp = Renda.Familiar,
         inst = Instituição,nível = Tipo.de.Curso,tipo = Tipo.de.Oferta,turno = Turno,
         curso = Nome.de.Curso, campus = Unidade.de.Ensino) %>%
  # Altera categorização da variável sexo
  mutate(sexo = fct_recode(sexo,
                           "M" = "Masculino",
                           "F" = "Feminino"))

dados_2022_mod = dados_2022 %>%
  # Apenas IF's
  filter(str_detect(Instituição, "^IF")) %>%
  # Tipo de curso
  filter((Tipo.de.Curso == 'Bacharelado')|(Tipo.de.Curso == 'Tecnologia')|(Tipo.de.Curso == 'Licenciatura')) %>%
  # Modalidade Presencial
  filter(Modalidade.de.Ensino == 'Educação Presencial') %>%
  # Seleciona apenas situações de matrícula de interesse
  filter((Situação.de.Matrícula == 'Abandono')|(Situação.de.Matrícula == 'Concluída')|
           (Situação.de.Matrícula == 'Desligada')|(Situação.de.Matrícula == 'Reprovado')) %>%
  # Adiciona coluna "ano"
  mutate(ano = "2022") %>%
  # Seleciona variáveis de interesse
  select(ano,Cor...Raça,Idade,Renda.Familiar,Sexo,Situação.de.Matrícula,Instituição,Tipo.de.Curso,Tipo.de.Oferta,
         Turno,Nome.de.Curso,Unidade.de.Ensino) %>%
  # Altera nome das variáveis
  rename(raca = Cor...Raça,id = Idade,sexo = Sexo,des = Situação.de.Matrícula,rfp = Renda.Familiar,
         inst = Instituição,nível = Tipo.de.Curso,tipo = Tipo.de.Oferta,turno = Turno,
         curso = Nome.de.Curso, campus = Unidade.de.Ensino) %>%
  # Altera categorização da variável sexo
  mutate(sexo = fct_recode(sexo,
                           "M" = "Masculino",
                           "F" = "Feminino"))

dados_2023_mod = dados_2023 %>%
  # Apenas IF's
  filter(str_detect(Instituição, "^Instituto Federal")) %>%
  # Tipo de curso
  filter((Tipo.de.Curso == 'Bacharelado')|(Tipo.de.Curso == 'Tecnologia')|(Tipo.de.Curso == 'Licenciatura')) %>%
  # Modalidade Presencial
  filter(Modalidade.de.Ensino == 'Educação Presencial') %>%
  # Seleciona apenas situações de matrícula de interesse
  filter((Situação.de.Matrícula == 'Abandono')|(Situação.de.Matrícula == 'Concluída')|
           (Situação.de.Matrícula == 'Desligada')|(Situação.de.Matrícula == 'Reprovado')) %>%
  # Adiciona coluna "ano"
  mutate(ano = "2023") %>%
  # Seleciona variáveis de interesse
  select(ano,Cor...Raça,Idade,Renda.Familiar,Sexo,Situação.de.Matrícula,Instituição,Tipo.de.Curso,Tipo.de.Oferta,
         Turno,Nome.de.Curso,Unidade.de.Ensino) %>%
  # Altera nome das variáveis
  rename(raca = Cor...Raça,id = Idade,sexo = Sexo,des = Situação.de.Matrícula,rfp = Renda.Familiar,
         inst = Instituição,nível = Tipo.de.Curso,tipo = Tipo.de.Oferta,turno = Turno,
         curso = Nome.de.Curso, campus = Unidade.de.Ensino) %>%
  # Altera categorização da variável rfp
  mutate(rfp = fct_recode(rfp,
                          "0,5<RFP<=1,0" = "0,5<RFP<=1",
                          "1,0<RFP<=1,5" = "1<RFP<=1,5"))

# Agrupar bancos de dados
dados_2019_2023 = bind_rows(dados_2019_mod,dados_2020_mod,dados_2021_mod,dados_2022_mod,dados_2023_mod)

# Tratamento dos dados
dados_2019_2023_mod = dados_2019_2023 %>%
  # Seleciona apenas idade e sexo diferente de NA
  filter(id != 'S/I') %>%
  filter(sexo != 'S/I') %>%
  # Altera NA para factor para raça/cor e renda
  mutate(rfp = fct_na_value_to_level(as.factor(rfp), level = "Não declarada"),
         raca = fct_na_value_to_level(as.factor(raca), level = "Não declarada")) %>%
  # Altera nome das variáveis dependentes para tornar variável binária
  mutate(des = fct_recode(des,
                          "Evasao" = "Abandono",
                          "Evasao" = "Desligada",
                          "Evasao" = "Reprovado")) %>%
  # Transforma em fatores.
  mutate(raca = as.factor(raca),rfp = as.factor(rfp),sexo = as.factor(sexo),
         turno = as.factor(turno), curso = as.factor(curso), ano = as.factor(ano),
         campus = as.factor(campus)) %>%
  # Cria combinações sexo e raça
  mutate(sexo_raca = interaction(sexo, raca, sep = "_")) %>%
  # Atribui desfecho igual a 1 para evasão
  mutate(des = if_else(des == "Evasao", 1, 0)) %>%
  # Grupo base como feminino e branca
  mutate(sexo_raca = fct_relevel(sexo_raca, "F_Branca"),
         rfp = fct_relevel(rfp, "0<RFP<=0,5"))

## Selecionar dados apenas do IF
dados_ifsuldeminas = dados_2019_2023_mod %>%
  filter((inst == "IFSULDEMINAS") | (inst == "Instituto Federal do Sul de Minas Gerais"))

## Tabela

# Tabela: campus | curso | proporcao_evadidos | proporcao_concluintes
tabela_props <- dados_ifsuldeminas %>%
  group_by(campus, curso) %>%
  summarise(
    proporcao_evadidos    = mean(des == 1, na.rm = TRUE),
    proporcao_concluintes = 1 - proporcao_evadidos,
    .groups = "drop"
  ) %>%
  mutate(
    proporcao_evadidos    = round(proporcao_evadidos * 100, 2),
    proporcao_concluintes = round(proporcao_concluintes * 100, 2)
  ) %>%
  arrange(proporcao_evadidos, campus, curso) %>%
  as_tibble()

# --- Gráfico simples de barras comparando evadidos x concluintes ---

# Preparar dados
dados_ifsuldeminas_des <- dados_ifsuldeminas %>%
  mutate(
    des = if_else(des == 1, "Evadidos", "Concluintes"),
    des = factor(des, levels = c("Concluintes", "Evadidos")),
    id  = as.numeric(id)
  )

# Idade mediana por desfecho
idade_mediana <- dados_ifsuldeminas_des %>%
  group_by(des) %>%
  summarise(mediana = median(id, na.rm = TRUE))

# Tabelas resumidas (contagem por categoria e situação; % dentro da categoria)
tab_sexo <- dados_ifsuldeminas_des %>%
  count(variavel = "Sexo", categoria = sexo, des, name = "n") %>%
  group_by(variavel, categoria) %>%
  mutate(prop = 100 * n / sum(n)) %>%
  ungroup()

tab_raca <- dados_ifsuldeminas_des %>%
  count(variavel = "Raça/Cor", categoria = raca, des, name = "n") %>%
  group_by(variavel, categoria) %>%
  mutate(prop = 100 * n / sum(n)) %>%
  ungroup()

tab_rfp <- dados_ifsuldeminas_des %>%
  count(variavel = "RFP", categoria = rfp, des, name = "n") %>%
  group_by(variavel, categoria) %>%
  mutate(prop = 100 * n / sum(n)) %>%
  ungroup() %>%
  mutate(
    categoria = factor(
      categoria,
      levels = c(
        "Não declarada",
        "0<RFP<=0,5",
        "0,5<RFP<=1,0",
        "1,0<RFP<=1,5",
        "1,5<RFP<=2,5",
        "2,5<RFP<=3,5",
        "RFP>3,5"
      )
    )
  )

# Unir todas
dados_plot <- bind_rows(tab_sexo, tab_raca, tab_rfp)

# Gráfico empilhado (cada barra = 100% da categoria)
ggplot(dados_plot, aes(x = categoria, y = n, fill = des)) +
  geom_col(position = "fill", width = 0.70, color = "white") +
  geom_text(
    aes(label = paste0(round(prop, 1), "%")),
    position = position_fill(vjust = 0.5),
    size = 2.5, color = "black"
  ) +
  facet_grid(. ~ variavel, scales = "free_x", space = "free_x") +
  scale_y_continuous(labels = scales::percent_format(scale = 1)) +
  scale_fill_manual(values = c("Concluintes" = "#6BAED6", "Evadidos" = "#FD8D3C")) +
  labs(
    title = paste0(
      "Proporções de Evadidos e Concluintes — IFSULDEMINAS (2019–2023)",
      "\nIdade mediana: Evadidos = ",
      idade_mediana$mediana[idade_mediana$des == "Evadidos"],
      " | Concluintes = ",
      idade_mediana$mediana[idade_mediana$des == "Concluintes"]
    ),
    x = NULL, y = "Proporção (%)", fill = ""
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(angle = 25, hjust = 1),
    strip.text = element_text(face = "bold", size = 11),
    panel.spacing.x = unit(12, "pt"),
    axis.text.y = element_blank(),     # <<< remove textos do eixo y
    axis.ticks.y = element_blank()     # <<< remove os traços do eixo y
  ) +
  coord_cartesian(clip = "off")

### Regressão logística com efeitos fixos
fit_ifsuldeminas <- feglm(
  des ~ sexo_raca | curso + turno + rfp + id, 
  data = dados_ifsuldeminas, family = binomial)
summary(fit_ifsuldeminas)

## Razão de Chance
coefs_fit_ifsuldeminas <- coef(fit_ifsuldeminas)
confs_fit_ifsuldeminas <- confint(fit_ifsuldeminas)
ct_fit_ifsuldeminas <- summary(fit_ifsuldeminas)$coeftable

tabela_or_ifsuldeminas <- tibble(
  Variavel  = names(coefs_fit_ifsuldeminas),
  OR        = exp(coefs_fit_ifsuldeminas),
  IC_95_inf = exp(confs_fit_ifsuldeminas[, 1]),
  IC_95_sup = exp(confs_fit_ifsuldeminas[, 2]),
  p_value   = ct_fit_ifsuldeminas[, "Pr(>|z|)"]
) %>%
  filter(grepl("^sexo_raca", Variavel)) %>%
  mutate(
    Grupo     = stringr::str_replace(Variavel, "^sexo_raca", ""),
    OR        = round(OR, 3),
    IC_95_inf = round(IC_95_inf, 3),
    IC_95_sup = round(IC_95_sup, 3),
    p_value   = signif(p_value, 3)
  ) %>%
  select(Grupo, OR, IC_95_inf, IC_95_sup, p_value)

# --- Preparação dos dados para o gráfico (transformando OR em %) ---
tabela_plot <- tabela_or_ifsuldeminas %>%
  # adiciona o grupo de referência manualmente (OR = 1)
  bind_rows(tibble(
    Grupo = "F_Branca",
    OR = 1,
    IC_95_inf = 1,
    IC_95_sup = 1,
    p_value = NA
  )) %>%
  mutate(
    # transformação em porcentagem
    OR_perc        = (OR - 1) * 100,
    IC_95_inf_perc = (IC_95_inf - 1) * 100,
    IC_95_sup_perc = (IC_95_sup - 1) * 100,
    
    # rótulos mais legíveis
    Grupo_label = Grupo |>
      str_replace("^F_", "Feminino – ") |>
      str_replace("^M_", "Masculino – ") |>
      str_replace("_", " ") |>
      str_replace("Nao declarada|Não declarada", "Não declarada"),
    
    # ordenar no eixo x (mantendo o grupo de referência no centro)
    Grupo_label = fct_reorder(Grupo_label, OR_perc),
    
    # flag de significância
    sig = if_else(is.na(p_value), NA, p_value < 0.05)
  )

# --- Gráfico: variação percentual (y) vs grupos (x) ---
ggplot(tabela_plot,
       aes(x = Grupo_label, y = OR_perc,
           ymin = IC_95_inf_perc, ymax = IC_95_sup_perc,
           color = sig)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_pointrange(size = 0.7) +
  geom_text(aes(label = ifelse(Grupo == "F_Branca", "Referência",
                               paste0(ifelse(OR_perc > 0, "+", ""), round(OR_perc, 1), "%"))),
            hjust = -0.3, vjust = 1.2, size = 3.5, color = "black") +
  coord_flip() +
  scale_color_manual(values = c("FALSE" = "grey50", "TRUE" = "black"),
                     labels = c("Não significativo (p ≥ 0,05)",
                                "Significativo (p < 0,05)"),
                     name = NULL,
                     na.translate = FALSE) +
  labs(x = "Combinação de sexo e raça/cor",
       y = "Propensão à evasão (IC 95%)",
       title = "Evasão (1) vs Conclusão (0) — 2019-2023",
       subtitle = "Regressão logística com controles: idade, renda, curso e turno") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom",
        axis.text.y = element_text(size = 11))
