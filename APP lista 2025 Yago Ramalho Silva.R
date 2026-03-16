
setwd("~/Documents/APP/APP_Lista_2025")


#Q1
#pacotes
library(haven)
library(tableone)
library(tidyverse)
library(estimatr)  
library(lmtest)
library(sandwich)
library(stargazer)


#dados
worms <- read_dta("ted_miguel_worms.dta")


##a.1

#A aleatorização foi feita no nível da escola a fim de evitar eventuais 
#spillovers dos efeitos de tratamento. Em outras palavras, numa análise a nível individual,
#as externalidades positivas enviesariam os resultados na medida em que 
#o grupo de controle receberia benefícios indiretos de tratamento, o que possivelmente
#subesterimaria os resultados causais. De um ponto de vista ético, é razoável
#considerar que seria anti-ético e questionável negar tratamento a alunos individualmente.


##b.1

#balanceamento pré-tratamento para sex e grade98 entre treat_sch98 = 1/0

#a hipótese nula é de que a esperança das características de base, dado treat_sch98 = 1
#são iguais ã esperança das características de base dado treat_sch98 = 0
#oou seja, nao há diferencas sistemáticas entre as covariáveis de tratamento e controle antes
#do tratamento


# como sex é binário e grade98 é ordinal, a distribuição adequada é a chi-quadrado

#testando as diferenças entre as médias usando tableone

is.factor(worms$grade98) #false

worms$grade98factor <- factor(worms$grade98)


# Criação da Tabela 1 para teste de balanceamento
tabela_balanceamento <- CreateTableOne(
  vars = c("sex", "grade98"),
  strata = "treat_sch98",
  data = worms,
  factorVars = "grade98",
)

# Exibição da tabela de balanceamento com p-valores
print(tabela_balanceamento, exact = "grade98factor", smd = TRUE)

#p-valor <0,05 => violação do balanceamento

# ===========
#c.1
#============

#designação (treat_sch98) (a escola selecionada) x participação (pill98) (quem recebeu o remédio)
#Diferencie aleatorização de intenção de tratar (designação) e tratamento efetivo (participação).
#A designacao está apenas colocando sobre a escola, via aleatorizacao, a condição de receber a oferta do tratamento
#mas isso não garante que o aluno, individualmente, recebeu o tratamento
#isso seria mensurado pela taxa de participação 
#Note que, neste caso, a aleatorizacao foi realizada no nível da escola, ou seja,
#no nível da intenção de tratar, já que não é possível controlar pela adesão do aluno

#taxa de participação: proporção dos alunos que aderiram ao tratamento (pill98) no grupo ao qual foi designado (treat_sch98)


worms$pill <- ifelse(worms$pill98 == 1 | worms$pill99 == 1, 1, 0)

prop <- aggregate(pill ~ treat_sch98, data = worms, FUN = mean)

prop[,2]*100


# Interpretação
# A diferença entre as duas taxas reflete a eficácia da oferta de tratamento.
# Taxa do Grupo Tratamento (treat_sch98=1) < 100% indica Non-compliance (falsos negativos).
# Taxa do Grupo Controle (treat_sch98=0) > 0% indica Crossover (falsos positivos).


##===========
#d.1
##===========

#efeito ITT sobre totpar98

#(d1) modelo de regressão simples
#(d2) modelo com controles para sexo e série do aluno


#modelo 1 sem controles 
d1 <- lm(totpar98 ~ treat_sch98, data = worms)

se_d1 <- vcovCL(d1, cluster = ~ wgrp)


#modelo 2 com controles para sexo e série do aluno
d2 <- lm(totpar98 ~ treat_sch98 + sex + factor(grade98),
  data = worms)

se_d2 <- vcovCL(d2, cluster = ~ wgrp)




#stargazer

stargazer(
  d1, d2,
  se = list(
    sqrt(diag(se_d1)),
    sqrt(diag(se_d2))
  ),
  type = "text",
  title = "Efeito ITT do Tratamento sobre Frequência Escolar",
  dep.var.labels = "Frequência escolar (totpar98)",
  covariate.labels = c("Tratamento (ITT)", "Masculino", "Série", "Constante"),
  notes = "Erros-padrão clusterizados ao nível da escola"
)

#========
#e.1
#========

#Esse grupo pode ajudar a identificar efeitos indiretos pois as meninas não receberam o tratamento mesmo que a escola 
#tenha sido designada. Assim, eventuais variações nos resultados podem ser colocados na conta dos efeitos
#do tratamento sobre a escola (ou seja, via externalidade positiva).

#Ou seja, queremos estimar o efeito do spillover que seria a diferença entre meninas com mais de 13 anos tratadas e não tratadas

##modelos estimados:

#(e1) modelo simples na amostra old_girl98 == 1; 

e1 <- lm(
  totpar98 ~ treat_sch98,
  data = worms  %>% filter(old_girl98 == 1)
)

se_e1 <- vcovCL(e1, cluster = ~ wgrp)

#(e2) modelo com controles na mesma amostra; 

e2 <- lm(
  totpar98 ~ treat_sch98 + sex + factor(grade98),
  data = worms %>% filter(old_girl98 == 1)
)

se_e2 <- vcovCL(e2, cluster = ~ wgrp)


#(e3) modelo com interação na amostra completa: totpar98 ~ treat_sch98*old_girl98 + sex + factor(grade98). 

e3 <- lm(
  totpar98 ~ treat_sch98 * old_girl98 + sex + factor(grade98),
  data = worms
)

se_e3 <- vcovCL(e3, cluster = ~ wgrp)



#juntando tudo no stargazer

stargazer(
  e1, e2, e3,
  se = list(
    sqrt(diag(se_e1)),
    sqrt(diag(se_e2)),
    sqrt(diag(se_e3))
  ),
  type = "text",
  title = "Evidência de Externalidades do Tratamento",
  dep.var.labels = "Frequência escolar (totpar98)",
  covariate.labels = c(
    "Tratamento",
    "Menina ≥ 13 anos",
    "Tratamento × Menina ≥ 13",
    "Masculino",
    "Série"
  ),
  omit = "grade",
  notes = "Erros-padrão clusterizados ao nível da escola"
)


#Q2
library(readxl)
library(tableone)
library(dplyr)
library(sandwich)
library(lmtest)


piaa <- read_xlsx("PIAA_2017-2018.xlsx") #banco de dados

piaa <- piaa %>%
  mutate(tratamento = ifelse(Presença > 4, 1, 0)) #variável de tratamento


#criando variáveis binárias para cada semestre e calouros

piaa$calouro <-  ifelse(piaa$Periodo %in% c("1"), 1, 0) #dummy = 1 se o aluno for calouro
piaa <- piaa %>% mutate(calouro = as.factor(calouro))

piaa <- piaa %>%
  mutate(semestre = as.factor(Semestre))

#dummy para sexo masculino
piaa$masc <- ifelse(piaa$Sexo %in% "M", 1, 0)
piaa <- piaa %>% mutate(masc = as.factor(masc))


#a.2 


#Faltas, Sexo Masculino, variáveis dummies para os  
#semestres e variável dummy para alunos do primeiro período

vars_balance <- c("Faltas", "masc", "semestre", "calouro") 
#variáveis utilizadas no balanceamento


balanceamento2 <- CreateTableOne(vars = vars_balance, strata = "tratamento", 
                                 data = piaa,
                                 test = TRUE)

print(balanceamento2, smd = TRUE)

#A amostra apresenta claro desequilíbrio. Alunos com Presença > 4 
# tendem a faltar menos, e a composição parece mudar de semestre a semestre
# de forma que o grupo de tratados difere do grupo não tratado em relação às
#covariáveis 


#b.2 regressões usando erro padrão robusto

regpiaa <- lm(Nota ~ tratamento, data = piaa)
summary(regpiaa)

cov_regpiaa <- vcovHC(regpiaa, type = "HC1") #erros robustos
robust_regpiaa <- sqrt(diag(cov_regpiaa))

regpiaa2 <- lm(Nota ~ tratamento + masc + semestre + calouro + Faltas, 
               data = piaa)
summary(regpiaa2)


cov_regpiaa2 <-vcovHC(regpiaa2, type = "HC1")
robust_regpiaa2 <- sqrt(diag(cov_regpiaa2))#erros robustos


#tabela

stargazer(regpiaa, regpiaa2,
  single.row = TRUE,
  type = "text",
  se = list(robust_regpiaa, robust_regpiaa2),
  title = "Modelos estimados",
  header = FALSE)



#c.2 
library(MatchIt)

#initial imbalance

m.out0 <- matchit(tratamento ~ Faltas + masc + 
                    + semestre + calouro, 
                  data = piaa,
                  method = NULL,
                  distance = "glm")
summary(m.out0)

#pareamento exato

mexato <- matchit(tratamento ~ Faltas + masc + 
                    + semestre + calouro, 
                  data = piaa,
                  method = "exact")
summary(mexato)

dados_exato <- match.data(mexato)
tab_exato <- CreateTableOne(vars = vars_balance, strata = "tratamento",
               data = dados_exato, test = TRUE)
print(tab_exato, smd = TRUE)


#vizinho mais próximo por distância de Mahalanobis 

mmahalanobis <- matchit(tratamento ~ Faltas + masc + 
                    + semestre + calouro, 
                  data = piaa,
                  method = "nearest",
                  distance = "mahalanobis")
summary(mmahalanobis, un = FALSE)

dados_mahalanobis <- match.data(mmahalanobis)

#vizinho maispróximo por escore de propensão usando o modelo logit

mlogit <- matchit(tratamento ~ Faltas + masc + 
                    + semestre + calouro, 
                  data = piaa,
                  method = "nearest",
                  distance = "glm",
                  link = "logit")
summary(mlogit, un = FALSE)

dados_mlogit <- match.data(mlogit)


#d.2

#regressões

#exato

regexato <- lm(Nota ~ tratamento, data = dados_exato, weights = weights)
summary(regexato)

#mahalanobis
regmahalanobis <- lm(Nota ~ tratamento, data = dados_mahalanobis, weights = weights)
summary(regmahalanobis)

#logit

reglogit <- lm(Nota ~ tratamento, data = dados_mlogit, weights = weights)
summary(reglogit)


cov_exato <- vcovHC(regpiaa, type = "HC1") 
cov_mahal <- vcovHC(regpiaa, type = "HC1") 
cov_logit <- vcovHC(regpiaa, type = "HC1") 


stargazer::stargazer(
  regpiaa,
  regpiaa2,
  regexato,
  regmahalanobis,
  reglogit,
  single.row = FALSE,
  se = list(
    robust_regpiaa,
    robust_regpiaa2,
    sqrt(diag(cov_exato)),
    sqrt(diag(cov_mahal)),
    sqrt(diag(cov_logit))
  ),
  type = "text",
  title = "Comparação de modelos",
  header = FALSE,
  font.size = "tiny",
  column.sep.width = "0.3pt")

##========
#Q3
##========

library(readxl)
library(tableone)
library(dplyr)
library(sandwich)
library(lmtest)
library(tidyr)
library(stargazer)

minwage <- read_xlsx("minwage.xlsx") #banco de dados 




#variables
###("Full-time-equivalent [FTE] employment was calculated as the number of full-time workers
#[including managers] plus 0.5 times the number of part-time workers" #do artigo

##dfte and dw are the first difference for FTE and wages

##state: new jersey dummy

##sample == 1 if job and wage are available in both interviews, 
#WE WILL ONLY USE sample == 1

##a.3 salário médio para NJ e PA para as duas rodadas de entrevista

is.na(minwage$wage_st) ##since there's a couple of NAs, we should use na.rm = TRUE

minwage <- minwage %>% filter(sample == 1) #para lidar com NAs


avgwage_nj1 <- mean(minwage$wage_st[minwage$state == 1], na.rm = TRUE)
print(avgwage_nj1) #4,61

avgwage_nj2 <- mean(minwage$wage_st2[minwage$state == 1], na.rm = TRUE)
print(avgwage_nj2) #5,08

avgwage_pa1 <- mean(minwage$wage_st[minwage$state == 0], na.rm = TRUE)
print(avgwage_pa1) #4,65

avgwage_pa2 <- mean(minwage$wage_st2[minwage$state == 0], na.rm = TRUE)
print(avgwage_pa2) #4,62


##difference between each interview

diffnj <- (avgwage_nj2-avgwage_nj1)
print(diffnj) #0,47

diffpa <- (avgwage_pa2-avgwage_pa1)
print(diffpa) #-0,03

diff <- diffnj - diffpa
print(diff) #0,50

#####qual a interpretação ?"######

#A estimativa DD mede o aumento causal médio do salário inicial nos restaurantes de NJ 
#após o aumento do salário-mínimo, 
#assumindo tendências paralelas entre NJ e PA na ausência da política.

##b.3 same for FTE


avgfte_nj1 <- mean(minwage$fte[minwage$state == 1], na.rm = TRUE)
print(avgfte_nj1) #17,28

avgfte_nj2 <- mean(minwage$fte2[minwage$state == 1], na.rm = TRUE)
print(avgfte_nj2) #17,56

avgfte_pa1 <- mean(minwage$fte[minwage$state == 0], na.rm = TRUE)
print(avgfte_pa1) #20,11

avgfte_pa2 <- mean(minwage$fte2[minwage$state == 0], na.rm = TRUE)
print(avgfte_pa2) #18,10


##difference between each interview (fte)

diff_fte_nj <- (avgfte_nj2-avgfte_nj1)
print(diff_fte_nj) #0,29

diff_fte_pa <- (avgfte_pa2-avgfte_pa1)
print(diff_fte_pa) #-2,02

diff_fte <- diff_fte_nj - diff_fte_pa
print(diff_fte) #2,30

#####qual a interpretação ?"######

#O coeficiente indica o impacto médio do aumento do salário-mínimo sobre o emprego (em FTE) nos restaurantes de NJ.

##c.3


#dados em formato longo
minwage_long <- minwage %>%
  pivot_longer(
    cols = c(wage_st, wage_st2, fte, fte2),
    names_to = "var",
    values_to = "value"
  ) %>%
  mutate(
    POST = ifelse(var %in% c("wage_st2", "fte2"), 1, 0), #criando variáveis para regressão DD
    TREAT = state
  )


# Salários
reg_wage_1 <- lm(value ~ TREAT + POST + TREAT:POST,
                 data = minwage_long %>% filter(var %in% c("wage_st","wage_st2")))

# Emprego
reg_fte_1 <- lm(value ~ TREAT + POST + TREAT:POST,
                data = minwage_long %>% filter(var %in% c("fte","fte2")))

#c.3.2 com controles

reg_wage_2 <- lm(value ~ TREAT + POST + TREAT:POST + factor(co_owned) + factor(chain),
                 data = minwage_long  %>% filter(var %in% c("wage_st","wage_st2")))
summary(reg_wage_2)

reg_fte_2 <- lm(value ~ TREAT + POST + TREAT:POST + factor(co_owned) + factor(chain),
                data = minwage_long  %>% filter(var %in% c("fte","fte2")))

#c.3.3 stargazer


###nao tenho certeza se era pra esses factors aparecerem
stargazer(reg_wage_1, reg_wage_2, type = "text", 
          title = "Diferenças-em-Diferenças para Salário",
          dep.var.labels = "Salário inicial",
          column.labels = c("Sem controles", "Com controles"))

stargazer(reg_fte_1, reg_fte_2, type = "text",
          title = "Diferenças-em-Diferenças para Emprego",
          dep.var.labels = "Emprego (FTE)",
          column.labels = c("Sem controles", "Com controles"))

#c.3.4 os resultados mudaram ao incluir dummies?

# =========================
# d.3
# =========================

#só com o grupo de tratamento seria estranho estabelecer qualquer relacao de causalidade

minwage_nj <- minwage %>%
  filter(state == 1) %>%
  mutate(low_wage = ifelse(wage_st < 5, 1, 0)) ##filtrando salários e NJ


dados_nj_long <- minwage_nj %>%
  pivot_longer(
    cols = c(wage_st, wage_st2, fte, fte2),
    names_to = "var",
    values_to = "value"
  ) %>%
  mutate(POST = ifelse(var %in% c("wage_st2", "fte2"), 1, 0))


reg_nj_wage <- lm(value ~ low_wage * POST,
                  data = dados_nj_long %>% filter(var %in% c("wage_st","wage_st2")))
summary(reg_nj_wage)


reg_nj_fte <- lm(value ~ low_wage * POST,
                 data = dados_nj_long %>% filter(var %in% c("fte","fte2")))
summary(reg_nj_fte)



#e.3

dados_PA <- minwage %>%
  filter(state == 0) %>%
  mutate(low_wage = ifelse(wage_st < 5, 1, 0))

dados_PA_long <- dados_PA %>%
  pivot_longer(
    cols = c(wage_st, wage_st2, fte, fte2),
    names_to = "var",
    values_to = "value"
  ) %>%
  mutate(POST = ifelse(var %in% c("wage_st2", "fte2"), 1, 0))

reg_PA_wage <- lm(value ~ low_wage * POST,
                  data = dados_PA_long %>% filter(var %in% c("wage_st","wage_st2")))
summary(reg_PA_wage)

reg_PA_fte <- lm(value ~ low_wage * POST,
                 data = dados_PA_long %>% filter(var %in% c("fte","fte2")))
summary(reg_PA_fte)

##comparação de médias 


#variável low_wage
# Extrair coeficientes e erros-padrão
coef_nj <- coef(reg_nj_wage)["low_wage"]
coef_pa <- coef(reg_PA_wage)["low_wage"]
se_nj <- summary(reg_nj_wage)$coefficients["low_wage", "Std. Error"]
se_pa <- summary(reg_PA_wage)$coefficients["low_wage", "Std. Error"]

# Teste de igualdade: Z = (coef_nj - coef_pa) / sqrt(se_nj^2 + se_pa^2)
z_stat <- (coef_nj - coef_pa) / sqrt(se_nj^2 + se_pa^2)
p_value <- 2 * pnorm(-abs(z_stat))

cat("Coeficiente NJ:", round(coef_nj, 4), "\n")
cat("Coeficiente PA:", round(coef_pa, 4), "\n")
cat("Estatística Z:", round(z_stat, 4), "\n")
cat("p-valor:", round(p_value, 4), "\n")


#variável de interação 
##comparação de médias

# Extrair coeficientes e erros-padrão
coef_nj1 <- coef(reg_nj_wage)["low_wage*POST"]
coef_pa1 <- coef(reg_PA_wage)["low_wage*POST"]
se_nj1 <- summary(reg_nj_wage)$coefficients["low_wage*POST", "Std. Error"]
se_pa1 <- summary(reg_PA_wage)$coefficients["low_wage*POST", "Std. Error"]

# Teste de igualdade: Z = (coef_nj - coef_pa) / sqrt(se_nj^2 + se_pa^2)
z_stat1 <- (coef_nj1 - coef_pa1) / sqrt(se_nj1^2 + se_pa1^2)
p_value1 <- 2 * pnorm(-abs(z_stat1))

cat("Coeficiente NJ:", round(coef_nj1, 4), "\n")
cat("Coeficiente PA:", round(coef_pa1, 4), "\n")
cat("Estatística Z:", round(z_stat1, 4), "\n")
cat("p-valor:", round(p_value1, 4), "\n")




##==========
###Q4
##==========
library(plm)
library(readxl)
library(dplyr)
library(lmtest)
library(sandwich)
library(fixest)
library(stargazer)
library(did)
library(tidyverse)
library(ggplot2)
library(lfe)

guns <- read_xlsx("guns.xlsx")


#a.4 ln(vio)1 contra shall e uma regressão de ln(vio) contra shall, 
#incarc_rate,density, avginc, pop, pb1064, pw1064 e pm1029.

modelo1 <- lm(log(vio) ~ shall, data = guns)
summary(modelo1)


modelo2 <- lm(log(vio) ~ shall + incarc_rate + density + avginc + pop
              + pb1064 + pw1064 + pm1029,
              data = guns)
summary(modelo2)


#O coeficiente de shall na segunda regressão mede a variação percentual esperada na taxa de crimes violentos associada à adoção da lei, 
#controlando por fatores socioeconômicos.
#A estimativa não é causal devido a possíveis variáveis omitidas (ex.: cultura local, políticas policiais).
#Comparar magnitude e significância entre os dois modelos. 
#Se o coeficiente mudar muito com a inclusão de controles, isso sugere que a regressão simples era viesada.


#b.4 adição de efeitos fixos

modelo1ef <- feols(log(vio) ~ shall | stateid + year, data = guns)
summary(modelo1ef)



modelo2ef <- feols(log(vio) ~ shall + incarc_rate + density + avginc + pop
              + pb1064 + pw1064 + pm1029 | stateid + year,
              data = guns)
summary(modelo2ef)

#Modelos com efeitos fixos são mais críveis porque controlam por características invariantes 
#no tempo de cada estado e por tendências temporais comuns.


#c.4 modelo de estudos de evento: tendências paralelas 

# Classificar os estados em 4 grupos conforme o artigo
guns <- guns %>%
  group_by(stateid) %>%
  mutate(
    first_shall_year = ifelse(any(shall == 1), min(year[shall == 1]), NA)
  ) %>%
  ungroup() %>%
  mutate(
    group = case_when(
      is.na(first_shall_year) ~ "Nunca adotou",
      first_shall_year < 77 ~ "Antes de 1977",
      first_shall_year >= 77 & first_shall_year <= 89 ~ "1977–1989",
      first_shall_year > 89 ~ "Após 1989",
      TRUE ~ "Outro"
    )
  )

# Calcular média de log(vio) por ano e grupo
if("pop" %in% names(guns)) {
  trend_summary <- guns %>%
    group_by(year, group) %>%
    summarise(
      mean_lnvio = weighted.mean(log(vio), pop, na.rm = TRUE),
      .groups = "drop"
    )
} else {
  trend_summary <- guns %>%
    group_by(year, group) %>%
    summarise(
      mean_lnvio = mean(log(vio), na.rm = TRUE),
      .groups = "drop"
    )
}

# definir ordem e cores para os grupos
group_levels <- c("Nunca adotou", "Antes de 1977", "1977–1989", "Após 1989")
trend_summary$group <- factor(trend_summary$group, levels = group_levels)

group_colors <- c(
  "Nunca adotou" = "black",
  "Antes de 1977" = "blue",
  "1977–1989" = "green",
  "Após 1989" = "red"
)

# Criar gráfico 
p_unified <- ggplot(trend_summary, aes(x = year, y = mean_lnvio, color = group, group = group)) +
  geom_line(size = 1.2) +
  geom_point(size = 2, alpha = 0.7) +
  
  # Linhas verticais para marcar períodos (opcional)
  geom_vline(xintercept = c(77, 90), linetype = "dotted", color = "gray50", alpha = 0.7) +
  
  # Texto para marcar os cortes
  annotate("text", x = 1977, y = max(trend_summary$mean_lnvio), 
           label = "1977", vjust = -0.5, color = "gray30", fontface = "bold") +
  annotate("text", x = 1990, y = max(trend_summary$mean_lnvio), 
           label = "1990", vjust = -0.5, color = "gray30", fontface = "bold") +
  
  # Ajustes visuais
  labs(
    title = "Taxa de Crimes Violentos por Grupo de Adoção da Lei Shall-Issue",
    subtitle = "Média de ln(vio) ao longo do tempo",
    x = "Ano",
    y = "Média ln(vio)",
    color = "Grupo de Adoção"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "bottom",
    legend.box = "horizontal",
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold")
  ) +
  scale_color_manual(values = group_colors) +
  scale_x_continuous(breaks = seq(1970, 2000, by = 5)) +
  guides(color = guide_legend(nrow = 2, byrow = TRUE))


print(p_unified)

#Verificar quantos estados em cada grupo
guns %>%
  group_by(stateid) %>%
  summarise(group = first(group)) %>%
  count(group)

# Verificar anos de tratamento
guns %>%
  filter(!is.na(first_shall_year)) %>%
  group_by(stateid) %>%
  summarise(first_shall_year = first(first_shall_year)) %>%
  count(first_shall_year) %>%
  arrange(first_shall_year)

# Verificar se há dados para todos os anos
table(guns$year)

# Garantir que todos os grupos apareçam na legenda
trend_summary <- trend_summary %>%
  complete(year, group, fill = list(mean_lnvio = NA))

# Definir cores e ordem dos grupos
group_levels <- c("Nunca adotou", "Antes de 1977", "1977–1989", "Após 1989")
group_colors <- c(
  "Nunca adotou" = "black",
  "1977–1989" = "darkgreen",
  "Após 1989" = "red"
)

# Criar gráfico
p_final <- ggplot(trend_summary, aes(x = year, y = mean_lnvio, color = group, group = group)) +
  geom_line(size = 1.2, na.rm = TRUE) +
  geom_point(size = 2, alpha = 0.7, na.rm = TRUE) +
  labs(
    title = "Taxa de Crimes Violentos por Grupo de Adoção da Lei Shall-Issue",
    subtitle = "Média de ln(vio) ao longo do tempo",
    x = "Ano",
    y = "Média ln(vio)",
    color = "Grupo de Adoção"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "bottom",
    legend.box = "horizontal",
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold")
  ) +
  scale_color_manual(values = group_colors, drop = FALSE) +  # drop=FALSE mantém todos os grupos
  scale_x_continuous(breaks = seq(1970, 2000, by = 5)) +
  guides(color = guide_legend(nrow = 2, byrow = TRUE))

print(p_final)



##====
#event study
# -----------------------------------------------------------------------------

setDT(guns)
# Criar log da variável de resultado (Crimes Violentos)
# É comum usar log para normalizar a distribuição e interpretar como %
guns[, ln_vio := log(vio)]

# Identificar o ano do tratamento (Cohorts)
# Para cada estado, descobrimos qual foi o primeiro ano em que 'shall' == 1
# Se o estado nunca teve a lei (soma de shall é 0), first_treat será 0
guns[, first_treat := 0] 
treat_years <- guns[shall == 1, .(min_year = min(year)), by = stateid]
guns[treat_years, on = "stateid", first_treat := i.min_year]

# Criar variável "Time to Treatment" (Tempo relativo ao tratamento)
# Para os nunca tratados, definimos um valor arbitrário negativo longe (ex: -1000)
# para que não interfira no plot do event study
guns[, time_to_treat := ifelse(first_treat == 0, -1000, year - first_treat)]

# 2. Análise TWFE Clássica (Pacote plm)
# -----------------------------------------------------------------------------

# Preparar dados para painel
dat.p = pdata.frame(guns, index = c("stateid", "year"))

# Definição dos controles
controls_formula <- "incarc_rate + density + avginc + pop + pm1029 + pw1064 + pb1064"

# Modelo Pooled (sem efeitos fixos)
formula_pooled <- as.formula(paste("ln_vio ~ shall +", controls_formula))
reg1 = plm(formula_pooled, data = dat.p, model="pooling")

# Modelo com Efeitos Fixos de Estado (Within)
reg3 = plm(formula_pooled, data = dat.p, model="within")

# Modelo TWFE (Efeitos fixos de Estado e Ano)
reg4 = plm(formula_pooled, data = dat.p, model="within", effect = "twoways")

# Tabela de Resultados
stargazer(reg1, reg3, reg4, 
          title = "Resultados TWFE Clássicos - Lei Shall Issue",
          column.labels = c("Pooled", "FE Estado", "TWFE"),
          dep.var.labels = "Log Violent Crime",
          keep.stat = c("n","rsq"),
          type="text") 
# Nota: type="text" para visualizar no console. Mude para "html" ou "latex" se preferir.


#Callaway & Sant'Anna (2021) - Pacote did
# -----------------------------------------------------------------------------


# Estimativa ATT(g,t) - Average Treatment Effect on the Treated por grupo e tempo
# Nota: gname deve ser 0 para nunca tratados. Já fizemos isso na coluna 'first_treat'.

mw.attgt <- att_gt(yname = "ln_vio",
                   tname = "year",
                   idname = "stateid",
                   gname = "first_treat",
                   # Controles (xformla). Use ~1 se não quiser controles.
                   # Nota: O pacote did usa o valor base (pré-tratamento) dos controles.
                   xformla = ~shall + incarc_rate + density + avginc + pop
                   + pb1064 + pw1064 + pm1029, 
                   data = guns,
                   control_group = "nevertreated") # ou "notyettreated"

# Resumo dos resultados agregados
# summary(mw.attgt)

# Plotar os resultados grupo-tempo (pode ser poluído com muitos grupos)
# ggdid(mw.attgt)

# Agregação Dinâmica (Event Study)
# Isso cria o gráfico comparável ao iplot do fixest
mw.dyn <- aggte(mw.attgt, type = "dynamic", na.rm = TRUE)

print("Resumo Agregado Dinâmico (CS):")
summary(mw.dyn)

# Plotar o Event Study do Callaway & Sant'Anna
ggdid(mw.dyn, 
      title = "Event Study: Callaway & Sant'Anna",
      xlab = "Tempo relativo à aprovação da lei",
      ylab = "Efeito no Log Crime Violento")


#d.4 

length(unique(guns$first_treat))

#e.4

out_vio <- att_gt(
  yname = "ln_vio",
  tname = "year",
  idname = "stateid",
  gname = "first_treat",
  data = guns,
  est_method = "dr",  # "dr" para regressão duplamente robusta, "reg" para regressão simples
  control_group = "nevertreated",  
  anticipation = 0  # assuma que não há antecipação do tratamento
)

summary(out_vio)

#f.4 

agg_simple_vio <- aggte(out_vio, type = "simple")
summary(agg_simple_vio)

#g.4

guns <- guns %>% mutate(
  ln_rob = log(rob),  
  ln_mur = log(mur)
)


#rob
out_rob <- att_gt(
  yname = "ln_rob",
  tname = "year",
  idname = "stateid",
  gname = "first_treat",
  data = guns,
  est_method = "dr",  
  control_group = "nevertreated",  
  anticipation = 0  
)

agg_simple_rob <- aggte(out_rob, type = "simple")
summary(agg_simple_rob)

# mur
out_mur <- att_gt(
  yname = "ln_mur",
  tname = "year",
  idname = "stateid",
  gname = "first_treat",
  data = guns,
  est_method = "dr",  
  control_group = "nevertreated",  
  anticipation = 0  
)

agg_simple_mur <- aggte(out_mur, type = "simple")
summary(agg_simple_mur)

##==========
#Q5 variáveis instrumentais 
##==========
library(readxl)
library(dplyr)
library(lmtest)
library(sandwich)
library(AER)        # ivreg
library(stargazer)

card <- read_xlsx("CARD.xlsx")

##a.5 
#o instrumento, nearc4,  precisa ser exógeno e relevante. A fim de ser relevante, ele precisa ser 
# significativamente correlacionado com a variável endógena, educação. Isso pode ser avaliado a partir 
#de uma regressão de primeiro estágio, nearc4 precisa ser significativo a fim de ser considerado um instrumento relevante.
#Já a condição de exclusão não pode ser testada diretamente, sendo necessário uma discussão 
#acerca da sua validade. Essencialmente, a ideia seria mostrar que nearc4 não está correlacionado com o 
#termo de interesse, pois isto traria o problema original mais uma vez. Assim, deve-se argumentar
#de que forma morar perto de uma faculdade com cursos de 4 anos (nearc4) 
#afeta o salário (lwage) apenas através do aumento da educação (educ)


#b.5

m1 <- lm(lwage ~ educ + exper + expersq + black + south + smsa, data = card)

#modelo com variáveis regionais
m2 <- lm(lwage ~ educ + exper + expersq + black + south + smsa
         + reg661 + reg662 + reg663 + reg664 + reg665 + reg666 + reg667 + reg668 + smsa66, data = card)

#modelo com educação parental
m3 <- lm(lwage ~ educ + exper + expersq + black + south + smsa
         + reg661 + reg662 + reg663 + reg664 + reg665 + reg666 + reg667 + reg668 + smsa66
         + fatheduc + motheduc, data = card)
#modelo com dummies para quem mora com os pais e para mães solo
m4 <- lm(lwage ~ educ + exper + expersq + black + south + smsa 
         + reg661 + reg662 + reg663 + reg664 + reg665 + reg666 + reg667 + reg668+ smsa66
         + fatheduc + motheduc 
         + momdad14 + sinmom14, data = card)


#organizando a tabela com as 4 regressões 

stargazer(
  m1, m2, m3, m4,
  type = "text",
  keep = c("educ", "exper", "black", "south", "smsa", "expersq"),
  title = "Retorno da Educação — MQO",
  dep.var.labels = "log do salário",
  notes = "Todos os modelos incluem exper, expersq, black, south e smsa"
) ##preciso refazer paa manter apenas as variáveis do modelo 1 e apenas indicar o que incluímos nos controles



#c.5

#Conforme sugerido no item a.5, o problema apresentado por essas regressões é que educ é uma variável endógena, 
#dado que indivíduos com maior aptidão, disciplina, motivação, entre outras características não observáveis (e neste caso, omitidas)
#tenderão a ter melhores resultados em desempenho educacional e, consequentemente, em nível salarial.
#Assim, o viés é positivo, uma superestimação do real efeito.


#d.5 estimações utilizando a forma reduzida -> troca educ por nearc4

m1r <- lm(lwage ~ nearc4 + exper + expersq + black + south + smsa, data = card)

#modelo com variáveis regionais
m2r <- lm(lwage ~ nearc4 + exper + expersq + black + south + smsa
         + reg661 + reg662 + reg663 + reg664 + reg665 + reg666 + reg667 + reg668 + smsa66, data = card)

#modelo com educação parental
m3r <- lm(lwage ~ nearc4 + exper + expersq + black + south + smsa
         + reg661 + reg662 + reg663 + reg664 + reg665 + reg666 + reg667 + reg668 + smsa66
         + fatheduc + motheduc, data = card)
#modelo com dummies para quem mora com os pais e para mães solo
m4r <- lm(lwage ~ nearc4 + exper + expersq + black + south + smsa 
         + reg661 + reg662 + reg663 + reg664 + reg665 + reg666 + reg667 + reg668+ smsa66
         + fatheduc + motheduc 
         + momdad14 + sinmom14, data = card)

#tabela
stargazer(
  m1r, m2r, m3r, m4r,
  type = "text",
  keep = c("^educ$", "^exper$", "^black$", "^south$", "^smsa$", "^expersq$", "Constant"),
  title = "Forma Reduzida — Salários",
  dep.var.labels = "log do salário"
)


#e.5 primeiro estágio -> agora, substituímos lwage por educ


m1e <- lm(educ ~ nearc4 + exper + expersq + black + south + smsa, data = card)

#modelo com variáveis regionais
m2e <- lm(educ ~ nearc4 + exper + expersq + black + south + smsa
          + reg661 + reg662 + reg663 + reg664 + reg665 + reg666 + reg667 + reg668 + smsa66, data = card)

#modelo com educação parental
m3e <- lm(educ ~ nearc4 + exper + expersq + black + south + smsa
          + reg661 + reg662 + reg663 + reg664 + reg665 + reg666 + reg667 + reg668 + smsa66
          + fatheduc + motheduc, data = card)

#modelo com dummies para quem mora com os pais e para mães solo
m4e <- lm(educ ~ nearc4 + exper + expersq + black + south + smsa 
          + reg661 + reg662 + reg663 + reg664 + reg665 + reg666 + reg667 + reg668+ smsa66
          + fatheduc + motheduc 
          + momdad14 + sinmom14, data = card)

#tabela
stargazer(
  m1e, m2e, m3e, m4e,
  type = "text",
  keep = c("nearc4", "exper", "black", "south", "smsa", "expersq"),
  title = "Primeiro estágio — educação",
  dep.var.labels = "log do salário"
)


#f.5 utilizando nearc4 como instrumento (IV) para educação (MQ2E)



iv1 <- ivreg(lwage ~ educ + exper + expersq + black + south + smsa |
             nearc4 + exper + expersq + black + south + smsa, data = card)

#modelo com variáveis regionais
iv2 <- ivreg(lwage ~ educ + exper + expersq + black + south + smsa
          + reg661 + reg662 + reg663 + reg664 + reg665 + reg666 + reg667 + reg668 + smsa66 |
            nearc4 + exper + expersq + black + south + smsa, data = card)

#modelo com educação parental
iv3 <- ivreg(lwage ~ educ + exper + expersq + black + south + smsa
          + reg661 + reg662 + reg663 + reg664 + reg665 + reg666 + reg667 + reg668 + smsa66
          + fatheduc + motheduc |
            nearc4 + exper + expersq + black + south + smsa, data = card)

#modelo com dummies para quem mora com os pais e para mães solo
iv4 <- ivreg(lwage ~ educ + exper + expersq + black + south + smsa 
          + reg661 + reg662 + reg663 + reg664 + reg665 + reg666 + reg667 + reg668+ smsa66
          + fatheduc + motheduc 
          + momdad14 + sinmom14 |
            nearc4 + exper + expersq + black + south + smsa, data = card)

stargazer(
  iv1, iv2, iv3,iv4,
  type = "text",
  keep = c("educ", "exper", "black", "south", "smsa", "expersq"),
  title = "Retorno salariais da educação via MQ2E",
  dep.var.labels = "log do salário"
)


#g.5 
#A hipótese de exclusão ,devemos nos recordar, diz respeito ao instrumento não estar correlacionado
#com o termo do erro. Neste caso, estar próximo de um campus poderia estar correlacionado ä maior dinamicidade 
#econômica do entorno da universidade. Exemplo: uma universidade federal cujo principal campus fica na 
#capital do estado. Assim, seria esperado salários maiores sistematicamente dada a localização .
#Além disso, os níveis de produtividade locais podem ser maiores que em outras regiões ,
#justificando a existencia de um campus no local. Isso também afetaria o nível salarial.
#Mais relevante ainda é que famílias que valorizam educação tenderão a viver mais próximas dessas regiões 
#criando um viés de selecao na amostra.


#h.5 

iqreg <- lm(IQ ~ nearc4, data = card)
summary(iqreg)  #como nearc4 é significativo, há violação da hipótese de exclusão 
#pois o instrumento está afetando os salários através de outras variáveis


#i.5 

iq2 <- lm(IQ ~ nearc4 + smsa66 +
            reg661 + reg662 + reg663 + reg664 + reg665 + reg666 + reg667 + reg668,
          data = card)

summary(iq2) #nearc4 deixa de ser significativo 



## Q6

library(sandwich)
library(lmtest)
library(stargazer)
library(conleyreg)

mita <- read.csv("mitaData.csv")
head(mita)

#b,6

#termos polinomiais 
mita <- mita %>%
  mutate(
    x2 = lon^2,
    y2 = lat^2,
    xy = lon * lat,
    x3 = lon^3,
    y3 = lat^3,
    x2y = lon^2 * lat,
    xy2 = lon * lat^2,
    dpot2 = dpot^2,
    dpot3 = dpot^3
  )

mean_slope <- mean(mita$slope)

#Modelos a serem estimados

#i) d_bnd menor que 100 km; ii) d_band
#menor que 75 km; iii) d_band menor que 50 km

# Rodar regressões para diferentes distancias 

mita100 <- mita |> filter(d_bnd < 100)
mita75 <- mita |> filter(d_bnd < 75)
mita50 <- mita |> filter(d_bnd < 50)


# Regressões

reg100 <- feols(lhhequiv ~ pothuan_mita + x + y + x2 + y2 + xy + 
                  x3 + y3 + x2y + xy2 + elv_sh + slope + 
                  infants + children + adults + bfe4_1 + bfe4_2 + bfe4_3,
                data = mita100,
                cluster = ~district)

# Modelo para amostra <75 km
reg75 <- feols(lhhequiv ~ pothuan_mita + x + y + x2 + y2 + xy + 
                 x3 + y3 + x2y + xy2 + elv_sh + slope + 
                 infants + children + adults + bfe4_1 + bfe4_2 + bfe4_3,
               data = mita75,
               cluster = ~district)

# Modelo para amostra <50 km
reg50 <- feols(lhhequiv ~ pothuan_mita + x + y + x2 + y2 + xy + 
                 x3 + y3 + x2y + xy2 + elv_sh + slope + 
                 infants + children + adults + bfe4_1 + bfe4_2 + bfe4_3,
               data = mita50,
               cluster = ~district)


# Tabela formatada
modelsummary(
  list("<100 km of bound" = reg100, "<75 km of bound" = reg75, "<50 km of bound"= reg50),
  title = "Regressões por distância ",
  stars = TRUE,
  output = "markdown"  # ou "latex", "markdown", "gt", etc.
)



#c.6 

pot100 <- feols(lhhequiv ~ pothuan_mita  + dpot + dpot2 + dpot3 + elv_sh + slope + 
                  infants + children + adults + bfe4_1 + bfe4_2 + bfe4_3,
                data = mita100,
                cluster = ~district)

# Modelo para amostra <75 km
pot75 <- feols(lhhequiv ~ pothuan_mita + + dpot + dpot2 + dpot3 + elv_sh + slope + 
                 infants + children + adults + bfe4_1 + bfe4_2 + bfe4_3,
               data = mita75,
               cluster = ~district)

# Modelo para amostra <50 km
pot50 <- feols(lhhequiv ~ pothuan_mita + + dpot + dpot2 + dpot3+ elv_sh + slope + 
                 infants + children + adults + bfe4_1 + bfe4_2 + bfe4_3,
               data = mita50,
               cluster = ~district)


# Tabela formatada
modelsummary(
  list("<100 km of bound" = pot100, "<75 km of bound" = pot75, "<50 km of bound"= pot50),
  title = "Regressões por distância (Potosí)",
  stars = TRUE,
  output = "markdown"  # ou "latex", "markdown", "gt", etc.
)




