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

# Localização do banco de dados
setwd('G:/Meu Drive/Cursos/Docência/Doutorado em Educação/3_Tese/Dados/PNP')

# Carregamento do banco de dados da PNP
dados_2023 = read.csv2('2023_ano-base_microdados_eficiencia_academica_2024.csv')

# Seleção dos dados para graduações presenciais dos IF's
dados_2023_grad = dados_2023 %>%
  # Apenas IF's
  filter(str_detect(Instituição, "^Instituto Federal")) %>%
  # Tipo de curso
  filter((Tipo.de.Curso == 'Bacharelado')|(Tipo.de.Curso == 'Licenciatura')|(Tipo.de.Curso == 'Tecnologia')) %>%
  # Modalidade Presencial
  filter(Modalidade.de.Ensino == 'Educação Presencial') %>%
  # Seleciona apenas situações de matrícula de interesse
  filter((Situação.de.Matrícula == 'Abandono')|(Situação.de.Matrícula == 'Concluída')|
           (Situação.de.Matrícula == 'Desligada')|(Situação.de.Matrícula == 'Reprovado'))

# Quantidades de estudantes em diferentes categorias
table(dados_2023_grad$Situação.de.Matrícula)
prop.table(table(dados_2023_grad$Situação.de.Matrícula))*100
describe(dados_2023_grad$Idade)
table(dados_2023_grad$Renda.Familiar)
prop.table(table(dados_2023_grad$Renda.Familiar))*100
table(dados_2023_grad$Sexo)
prop.table(table(dados_2023_grad$Sexo))*100
table(dados_2023_grad$Cor...Raça)
prop.table(table(dados_2023_grad$Cor...Raça))*100

# Tratamento dos dados
dados_2023_grad2 = dados_2023_grad %>%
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
         Turno,Nome.de.Curso) %>%
  # Altera nome das variáveis
  rename(raca = Cor...Raça,id = Idade,sexo = Sexo,des = Situação.de.Matrícula,rfp = Renda.Familiar,
         inst = Instituição,nível = Tipo.de.Curso,tipo = Tipo.de.Oferta,turno = Turno,curso = Nome.de.Curso) %>%
  # Altera categorização da variável rfp
  mutate(rfp = fct_recode(rfp,
                          "0,5<RFP<=1,0" = "0,5<RFP<=1",
                          "1,0<RFP<=1,5" = "1<RFP<=1,5")) %>%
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
         turno = as.factor(turno), curso = as.factor(curso), ano = as.factor(ano)) %>%
  # Cria combinações sexo e raça
  mutate(sexo_raca = interaction(sexo, raca, sep = "_")) %>%
  # Atribui desfecho igual a 1 para evasão
  mutate(des = if_else(des == "Evasao", 1, 0)) %>%
  # Grupo base como feminino e branca
  mutate(sexo_raca = fct_relevel(sexo_raca, "F_Branca"),
         rfp = fct_relevel(rfp, "0<RFP<=0,5"))

### Regressão logística com efeitos fixos
fit_2023 <- feglm(
  des ~ sexo_raca | curso + turno + rfp + id, 
  data = dados_2023_grad2, family = binomial)
summary(fit_2023)

## Razão de Chance
coefs_fit_2023 <- coef(fit_2023)
confs_fit_2023 <- confint(fit_2023)
ct_fit_2023 <- summary(fit_2023)$coeftable

tabela_or_tec <- tibble(
  Variavel  = names(coefs_fit_2023),
  OR        = exp(coefs_fit_2023),
  IC_95_inf = exp(confs_fit_2023[, 1]),
  IC_95_sup = exp(confs_fit_2023[, 2]),
  p_value   = ct_fit_2023[, "Pr(>|z|)"]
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
tabela_plot <- tabela_or_tec %>%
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
       title = "Evasão (1) vs Conclusão (0) — Ano = 2023",
       subtitle = "Regressão logística com controles: idade, renda, curso e turno") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom",
        axis.text.y = element_text(size = 11))
