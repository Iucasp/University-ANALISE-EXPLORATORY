#fazer download e  inicializar
install.packages("summarytools")
install.packages("dplyr")
install.packages("broom")
library(broom)
library(readxl)
library(dplyr)
library(ggplot2)
library(knitr)
library(dplyr)
library(summarytools)
library(dplyr)
library(tidyr)
library(flextable)
#Carregar ficheiro
dados <- read_excel("AED_CP16- passar para o jamovi.xlsx", 
                    sheet = "Dados",
                    na = c("-99", "", "dont know", "no answer","-2","-1"))
# Visualizar primeiras linhas
head(dados)
#Renomear colunas com espaços
dados <- dados %>%
  rename(
    id = "id_cocas",
    life_control = "how much control over your life",
    friends = "friends and acquaintances",
    country_1="country...2",
    country_2="country...3",
    leisure_time="leisure time",
    how_happy_are_you="how happy are you?",
    year_of_birth_respondent="year of birth respondent",
    number_of_children="number of children in/outside household"
  )
#Visualizar dados omissos

colnames(dados)
cat("Variáveis renomeadas com sucesso!\n")
valores_omissos <- colSums(is.na(dados))
print(valores_omissos)
valores_omissos <- valores_omissos[valores_omissos > 0]
print("Valores omissos por variável:")
print(valores_omissos)
cat("\nTotal de valores omissos:", sum(is.na(dados)), "\n")
cat("Percentagem de dados omissos:", 
    round(sum(is.na(dados)) / (nrow(dados) * ncol(dados)) * 100, 2), "%\n")
#tratar colunas de números
mediana <- function(x) {
  x <- x[!is.na(x)]  # Remove NAs
  if (length(x) == 0) return(NA)  # Se todos forem NA
  median(x)  # Mediana
}
# Imputar em colunas sem texto
dados <- dados %>%
  mutate(across(c(year_of_birth_respondent,life_control, number_of_children,work,family,politics,friends, leisure_time,religion,happiness_index,`voluntary work`,`marital status`), 
                ~replace_na(., mediana(.))))
#Tratar da coluna year_of_birth_respondent
dados <- dados %>%
  mutate(
# 1)Criar idade(Estudo foi realizado em 2017)
    idade = 2017 - year_of_birth_respondent,
# 2)NA se idade < 18
    idade = ifelse(idade < 18, NA, idade)
  )
# 3)Imputar mediana na idade
dados <- dados %>%
  mutate(
    idade = replace_na(idade, mediana(idade))
  )
# 4)Criar faixa etária
dados <- dados %>%
  mutate(
    faixa_idade = cut(
      idade,
      breaks = c(17, 29, 44, 64, Inf),
      labels = c("18-29", "30-44", "45-64", "65+")
    )
  )
#-------------------------------Gráfico Distribuição etária dos inquiridos(EVS)
ggplot(dados,aes(x = faixa_idade)) +
  geom_bar(fill = "steelblue") +
  labs(
    x = "Faixa etária",
    y = "Número de inquiridos",
    title = "Distribuição etária dos inquiridos (EVS)"
  )
#-------------------------------Distribuição por sexo
ggplot(dados, aes(x = sex_respondent, fill = sex_respondent)) +
  geom_bar(na.rm = TRUE) +
  scale_fill_manual(
    values = c("male" = "steelblue", "female" = "salmon"),
    name   = "Sexo"
  ) +
  labs(
    x = "Sexo do inquirido",
    y = "Número de inquiridos",
    title = "Distribuição por sexo dos inquiridos (EVS)"
  )
dados$children_cat <- cut(
  dados$number_of_children,
  breaks = c(-Inf, 0, 1, 2, Inf),
  labels = c("0", "1", "2", "3+"),
  right = TRUE
)
#-------------------------------------------------tabela de nº de filhos
# frequências e percentagens
tab_n_filhos <- table(dados$children_cat)
tab_p_filhos <- round(prop.table(tab_n_filhos) * 100, 1)

# construir data.frame
NumFilhos <- names(tab_n_filhos)
Nº <- as.numeric(tab_n_filhos)
Percentagem <- as.numeric(tab_p_filhos)
table_filhos <- data.frame(`Nº_de_filhos` = NumFilhos,
                           `Nº` = Nº,
                           `Percentagem` = Percentagem)

# flextable

ftab_filhos <- flextable(table_filhos)
ftab_filhos <- bg(ftab_filhos, bg = "#3895D3", part = "header")
ftab_filhos <- color(ftab_filhos, color = "white", part = "header")
ftab_filhos
#____________________________________________________indice de bem-estar

# 1) Converter para numérico
dados <- dados %>%
  mutate(
    across(c(life_control, friends, family),
           as.numeric)
  )

# 2) Normalizar (1-10)
normalizar_1_10 <- function(x) {
  esc_0_10 <- (x - min(x, na.rm = TRUE)) /
    (max(x, na.rm = TRUE) - min(x, na.rm = TRUE)) * 9
  esc_0_10 + 1   # passa de 0–9 para 1–10
}
dados <- dados |>
  mutate(
    friends_n = normalizar_1_10(friends),
    family_n  = normalizar_1_10(family)
  )
# 3) Criar índice
dados <- dados |>
  mutate(
    componente_social = (friends_n + family_n) / 2,
    wellbeing_index   = (componente_social + life_control) / 2
  )
# 4) Ver resultado
dados |>
  summarise(
    n    = sum(!is.na(wellbeing_index)),
    mean = mean(wellbeing_index, na.rm = TRUE),
    sd   = sd(wellbeing_index, na.rm = TRUE),
    min  = min(wellbeing_index, na.rm = TRUE),
    max  = max(wellbeing_index, na.rm = TRUE)
  )

# Histograma do índice
ggplot(dados, aes(x = wellbeing_index)) +
  geom_histogram(bins = 30, fill = "steelblue") +
  labs(
    x = "Índice de bem-estar",
    y = "Número de inquiridos",
    title = "Distribuição do índice de bem-estar"
  )

#  Média do índice por país (Portugal vs Polónia)
dados |>
  filter(country_2 %in% c("Portugal", "Poland")) |>
  group_by(country_2) |>
  summarise(
    n    = n(),
    mean = mean(wellbeing_index, na.rm = TRUE),
    sd   = sd(wellbeing_index, na.rm = TRUE),
    .groups = "drop"
  )
#---------------------------------------------Preparar flextable do indice

tabela_indice_paises <- dados |>
  filter(country_2 %in% c("Portugal", "Poland")) |>
  group_by(country_2) |>
  summarise(
    n    = n(),
    media = mean(wellbeing_index, na.rm = TRUE),
    sd    = sd(wellbeing_index, na.rm = TRUE),
    min   = min(wellbeing_index, na.rm = TRUE),
    max   = max(wellbeing_index, na.rm = TRUE),
    .groups = "drop"
  )

ftab_indice <- tabela_indice_paises |>
  rename(País = country_2) |>
  flextable()

ftab_indice <- bg(ftab_indice, bg = "#3895D3", part = "header")
ftab_indice <- color(ftab_indice, color = "white", part = "header")

ftab_indice
#5) modelos de teste
# . T-TEST PAÍSES

t_result <- t.test(wellbeing_index ~ country_2, data=dados)  

print(t_result)

#O teste t está a dizer que, em média, o nível de bem‑estar das pessoas na Polónia e em Portugal é muito parecido. 
#----------------------------------------------- Controlo médio por faixa_idade
dados_controle <- dados %>%
  group_by(faixa_idade) %>%
  summarise(
    Media = mean(life_control, na.rm = TRUE),
    .groups = "drop"
  )

ggplot(dados_controle,
       aes(x = Media, y = faixa_idade)) +
  geom_segment(aes(x = 0, xend = Media, yend = faixa_idade),
               colour = "grey8") +
  geom_point(size = 5, colour = "#E67E22") +
  geom_text(aes(label = round(Media, 1), x = Media + 0.2),
            hjust = 0, size = 3.8) +
  xlim(0, 10) +
  labs(
    x = "Controlo sobre a vida (0–10)",
    y = "Faixa etária",
    title = "Média controlo sobre a vida por faixa etária"
  ) +
  theme_grey(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))







#---------------------------O Trabalho e a felicidade
dados_trab <- dados %>%
  filter(!is.na(work), !is.na(happiness_index)) %>%
  group_by(work) %>%
  summarise(Media = mean(happiness_index, na.rm = TRUE), .groups = "drop")

# Gráfico CORRIGIDO
ggplot(dados_trab, aes(x = work, y = Media, group = 1)) +
  geom_line(color = "#2E86AB", size = 1.1) +
  geom_point(size = 4, color = "#2E86AB") +
  geom_text(aes(label = round(Media, 2)), vjust = -0.5, 
            fontface = "bold", size = 4) +
  scale_x_discrete(  # ← MUDANÇA AQUI: discrete ao invés de continuous
    labels = c("nada importante", "pouco importante", 
               "bastante importante", "muito importante")) +
  scale_y_continuous(limits = c(1, 3)) +
  labs(title = "Felicidade por importância atribuída ao trabalho",
       x = "Importância do trabalho (escala 1–4)", y = "Felicidade média") +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

#--------------------------------------- Box plot número de filhos por país
dados %>%
  mutate(
    country_2 = factor(country_2,
                     labels = c("Polónia", "Portugal"))
  ) %>%
  ggplot(aes(x = country_2,
             y = number_of_children)) +
  geom_boxplot(fill = "lightblue", colour = "grey30", width = 0.5) +
  labs(
    x = "País",
    y = "Número de filhos (dentro/fora do agregado)",
    title = "Número de filhos por país"
  ) +
  theme_grey(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )
#-----------------------------------Voluntariado por país

# Tabela de percentagens por país e voluntariado
tab_vol <- dados %>%
  filter(!is.na(voluntary_work), !is.na(country_2)) %>%
  count(country_2, voluntary_work, name = "n") %>%
  group_by(country_2) %>%
  mutate(
    perc = 100 * n / sum(n)
  )

ggplot(tab_vol,
       aes(x = voluntary_work,
           y = perc,
           fill = country_2)) +
  geom_col(position = position_dodge(width = 0.8),
           width = 0.7) +
  geom_text(aes(label = paste0(round(perc), "%")),
            position = position_dodge(width = 0.8),
            hjust = -0.1, size = 3.8) +
  coord_flip() +
  scale_fill_manual(values = c("Poland" = "#E6B566",
                               "Portugal" = "#9EC4FF"),
                    name = "País") +
  labs(
    x = NULL,
    y = "Frequência (%)",
    title = "Trabalho voluntário por país"
  ) +
  theme_grey(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.y = element_text(size = 11),
    panel.grid.minor = element_blank()
  )

#-------------------------------------

ggplot(dados,aes(x = country_2, y = number_of_children)) +
  geom_boxplot(fill = "lightblue", colour = "grey35", width = 0.5) +
  scale_y_continuous(breaks = 0:5) +
  labs(
    x = "País",
    y = "Número de filhos (dentro/fora do agregado)",
    title = "Número de filhos por país"
  ) +
  theme_grey(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

#-------------------------------Pirâmide etária

pyramid_data <- dados %>%
  filter(country_2 %in% c("Portugal", "Poland"),
         !is.na(idade),
         !is.na(sex_respondent)) %>%
  mutate(
    faixa_idade = cut(
      idade,
      breaks = c(17, 29, 44, 64, Inf),
      labels = c("18-29", "30-44", "45-64", "65+"),
      right = TRUE
    ),
    sex_respondent = factor(
      sex_respondent,
      levels = c("male", "female"),
      labels = c("Homens", "Mulheres")
    )
  ) %>%
  filter(!is.na(faixa_idade)) %>%
  count(country_2, sex_respondent, faixa_idade, name = "n") %>%
  group_by(country_2) %>%
  mutate(
    perc = 100 * n / sum(n),
    perc_plot = ifelse(sex_respondent == "Homens", -perc, perc)
  ) %>%
  ungroup()

ggplot(pyramid_data,
       aes(x = faixa_idade,
           y = perc_plot,
           fill = sex_respondent)) +
  geom_col(width = 0.8, colour = "white") +
  coord_flip() +
  scale_y_continuous(
    labels = function(x) abs(x),
    breaks = seq(-20, 20, 5)
  ) +
  scale_fill_manual(values = c("Homens" = "#3498DB",
                               "Mulheres" = "#E74C3C"),
                    name = "Sexo") +
  facet_wrap(~ country_2, nrow = 1) +
  labs(
    x = "Faixa etária",
    y = "Percentagem (%)",
    title = "Pirâmide etária por sexo em Portugal e Polónia"
  ) +
  theme_grey(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    panel.grid.minor = element_blank()
  )

