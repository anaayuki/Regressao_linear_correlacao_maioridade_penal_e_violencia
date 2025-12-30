
library(usethis)
usethis::create_github_token()
usethis::use_git()
usethis::use_github()

gitcreds::gitcreds_set()

# Carrega o arquivo .tab como um data frame
banco_de_dados <- read.delim("maioridade.tab")


install.packages("dplyr")
library(dplyr)


banco_de_dados_limpo <- banco_de_dados %>%
  select(
    cname,
    ginet_solt,
    ginmar_solt,
    DesempregoLongo,
    IDH,
    Homi_number,
    Homi_number_UNODC,
    Homi_rate,
    Homi_rate_UNODC,
    ACR_Hazel,
    ACR_Cipriani,
    ACM_Hazel,
    ACM_GV
  ) %>%
  na.omit()


install.packages("stargazer")
library(stargazer)
stargazer(modelo_1_maioridade, type = "text")

install.packages(c("ggplot2", "tidyr", "dplyr"))
library(ggplot2)
library(tidyr)
library(dplyr)

banco_de_dados_comparado <- banco_de_dados %>%
  select(ACM_Hazel, ACM_GV) %>%
  pivot_longer(
    cols = everything(), 
    names_to = "Fonte_Dado", 
    values_to = "Idade_Maioridade_Penal"
  ) %>%
  na.omit()

grafico_histograma_comparado <- ggplot(
  banco_de_dados_comparado, 
  aes(x = Idade_Maioridade_Penal, fill = Fonte_Dado)
) +
  # Criar Histograma
  geom_histogram(
    bins = 10, # Número de barras (ajuste se necessário)
    position = "identity",
    alpha = 0.7, 
    color = "black"
  ) +
  # Dividir em painéis (um para cada fonte)
  facet_wrap(~ Fonte_Dado, ncol = 1) + 
  
  # Adicionar a Linha da Média para cada painel
  geom_vline(
    # Calcular a média dentro do dataframe
    data = banco_de_dados_comparado %>% 
      group_by(Fonte_Dado) %>% 
      summarise(media = mean(Idade_Maioridade_Penal, na.rm = TRUE)),
    aes(xintercept = media),
    linetype = "dashed", 
    color = "red", 
    size = 1
  ) +
  
  # 3.2. Ajustes estéticos
  labs(
    title = "Distribuição da Idade da Maioridade Penal por Fonte de Dados",
    subtitle = "Comparação entre Hazel (2008) e Grand Valley (2012)",
    x = "Idade da Maioridade Penal (Anos)",
    y = "Frequência (Contagem de Países)",
    fill = "Fonte"
  ) +
  theme_bw() +
  scale_fill_manual(
    values = c("ACM_Hazel" = "lightblue", "ACM_GV" = "darkred"),
    labels = c("ACM_Hazel" = "Hazel (2008)", "ACM_GV" = "Grand Valley (2012)")
  ) +
  # Garantir que o eixo X tenha ticks claros para as idades
  scale_x_continuous(breaks = seq(min(banco_de_dados_comparado$Idade_Maioridade_Penal), 
                                  max(banco_de_dados_comparado$Idade_Maioridade_Penal), 
                                  by = 1))

# 3.3. Exibir o gráfico
print(grafico_histograma_comparado)


install.packages("sf")
install.packages("rnaturalearth")
install.packages("viridis")
install.packages("rnaturalearthdata")

library(ggplot2)
library(dplyr)
library(sf)          # Para dados espaciais (Shapefiles)
library(rnaturalearth)# Para obter o mapa mundial
library(readr)
library(rnaturalearthdata)
library(viridis)

# Para criar o Mapa 1
mapa_mundial <- ne_countries(scale = "medium", returnclass = "sf") %>%
  select(sovereignt, geometry)

# Criar o novo banco apenas com a coluna Homi_number_UNODC
banco_homicidios_UNODC <- banco_de_dados %>%
  select(cname, Homi_rate_UNODC)

# Criar o banco removendo países que não têm dados (NAs)
banco_homicidios_UNODC_limpo <- banco_de_dados %>%
  select(cname, Homi_rate_UNODC) %>%
  na.omit()

dados_mapa <- mapa_mundial %>%
  left_join(banco_homicidios_UNODC_limpo, by = c("sovereignt" = "cname"))

ggplot(dados_mapa) +
  geom_sf(aes(fill = Homi_rate_UNODC), color = "white", size = 0.1) +
  scale_fill_viridis_c(option = "viridis", name = "Nº Homicídios (UNODC)") +
  theme_void() +
  labs(title = "Taxa de Homicídios por 100 mil habitates, por país")

#para criar o mapa 2

# Criar o novo banco apenas com a coluna acm_hazel: Idade de maioridade penal, fonte Hazel.
banco_maioridade_Hazel <- banco_de_dados %>%
  select(cname, ACM_Hazel)

# Criar o banco removendo países que não têm dados (NAs)
banco_maioridade_Hazel_limpo <- banco_de_dados %>%
  select(cname, ACM_Hazel) %>%
  na.omit()

dados_mapa_2 <- mapa_mundial %>%
  left_join(banco_maioridade_Hazel_limpo, by = c("sovereignt" = "cname"))

ggplot(dados_mapa_2) +
  geom_sf(aes(fill = ACM_Hazel), color = "white", size = 0.1) +
  scale_fill_viridis_c(option = "viridis", name = "Idade maioridade penal (Hazel)") +
  theme_void() +
  labs(title = "Idade Maioridade Penal nos países")


# para criar o mapa 3

# Criar o novo banco apenas com a coluna acr_hazel: Idade de responsabilidade penal, fonte Hazel.
banco_responsabilidade_Hazel <- banco_de_dados %>%
  select(cname, ACR_Hazel)

# Criar o banco removendo países que não têm dados (NAs)
banco_responsabilidade_Hazel_limpo <- banco_de_dados %>%
  select(cname, ACR_Hazel) %>%
  na.omit()

dados_mapa_3 <- mapa_mundial %>%
  left_join(banco_responsabilidade_Hazel_limpo, by = c("sovereignt" = "cname"))

ggplot(dados_mapa_3) +
  geom_sf(aes(fill = ACR_Hazel), color = "white", size = 0.1) +
  scale_fill_viridis_c(option = "viridis", name = "Idade responsabilidade penal (Hazel)") +
  theme_void() +
  labs(title = "Idade Responsabilidade Criminal nos países")


#para criar a figura 2
library(tidyr)

banco_de_dados_comparado_ACR <- banco_de_dados %>%
  select(ACR_Hazel, ACR_Cipriani) %>%
  pivot_longer(
    cols = everything(), 
    names_to = "Fonte_Dado", 
    values_to = "Idade_Responsabilidade_Criminal"
  ) %>%
  na.omit()

banco_de_dados_comparado_ACR <- banco_de_dados_comparado_ACR %>%
  filter(!(Idade_Responsabilidade_Criminal == 999 & Fonte_Dado == "ACR_Cipriani"))

grafico_histograma_comparado_ACR <- ggplot(
  banco_de_dados_comparado_ACR, 
  aes(x = Idade_Responsabilidade_Criminal, fill = Fonte_Dado)
) +
  # 1. Ajuste no histograma: binwidth = 1 garante uma barra por idade
  geom_histogram(
    binwidth = 1, 
    position = "identity",
    alpha = 0.7, 
    color = "black"
  ) +
  
  facet_wrap(~ Fonte_Dado, ncol = 1) + 
  
  # 2. Correção da herança (inherit.aes = FALSE)
  geom_vline(
    data = banco_de_dados_comparado_ACR %>% 
      group_by(Fonte_Dado) %>% 
      summarise(media = mean(Idade_Responsabilidade_Criminal, na.rm = TRUE)),
    aes(xintercept = media),
    inherit.aes = FALSE, # IMPORTANTE: ignora o 'x' do ggplot principal
    linetype = "dashed", 
    color = "red", 
    linewidth = 1 # 'size' foi substituído por 'linewidth' em versões recentes
  ) +
  
  labs(
    title = "Distribuição da Idade da Responsabilidade Criminal por Fonte de Dados",
    subtitle = "Comparação entre Hazel (2008) e Cipriani",
    x = "Idade da Responsabilidade Criminal (Anos)",
    y = "Frequência (Contagem de Países)",
    fill = "Fonte"
  ) +
  theme_bw() +
  scale_fill_manual(
    values = c("ACR_Hazel" = "lightblue", "ACR_Cipriani" = "darkred"),
    labels = c("ACR_Hazel" = "Hazel (2008)", "ACR_Cipriani" = "Cipriani")
  ) +
  
  # 3. Correção dos limites (na.rm = TRUE)
  scale_x_continuous(
    breaks = seq(
      min(banco_de_dados_comparado_ACR$Idade_Responsabilidade_Criminal, na.rm = TRUE), 
      max(banco_de_dados_comparado_ACR$Idade_Responsabilidade_Criminal, na.rm = TRUE), 
      by = 1
    )
  )

print(grafico_histograma_comparado_ACR)

# para fazer a figura 3

# Realiza o teste de correlação de Pearson Hazel e Hazel

teste_pearson_Hazel_Hazel <- cor.test(banco_responsabilidade_Hazel$ACR_Hazel, banco_maioridade_Hazel$ACM_Hazel)

print(teste_pearson_Hazel_Hazel)



teste_pearson_Hazel_GV <- cor.test(banco_de_dados$ACR_Hazel, banco_de_dados$ACM_GV)
print(teste_pearson_Hazel_GV)


teste_pearson_Hazel_GV <- cor.test(banco_de_dados$ACR_Cipriani, banco_de_dados$ACM_Hazel)
print(teste_pearson_Hazel_GV)


teste_pearson_Hazel_GV <- cor.test(banco_de_dados$ACR_Cipriani, banco_de_dados$ACM_GV)
print(teste_pearson_Hazel_GV)


library(ggplot2)
install.packages("patchwork")
library(patchwork)



criar_dispersao_final <- function(df, var_x, var_y, titulo, stats) {
  # Extrai as colunas do banco de dados e cria um data frame temporário limpo
  df_plot <- data.frame(
    x = df[[var_x]], 
    y = df[[var_y]]
  ) %>% filter(!is.na(x), !is.na(y)) # Remove valores vazios para não dar erro
  
  ggplot(df_plot, aes(x = x, y = y)) +
    geom_point(shape = 1, size = 2) +
    labs(
      title = titulo,
      subtitle = stats,
      x = "Maioridade Penal",
      y = "Responsabilidade Criminal"
    ) +
    theme_bw() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "italic", size = 10),
      plot.subtitle = element_text(hjust = 0.5, size = 9),
      panel.grid = element_blank()
    )
}

# G1: Hazel / Hazel
g1 <- criar_dispersao_final(banco_de_dados, "ACM_Hazel", "ACR_Hazel", 
                            "Hazel (2008) / Hazel (2008)", 
                            "r = 0,461 / p-valor = 0,000 / n = 54")

# G2: Hazel / Grand Valley
g2 <- criar_dispersao_final(banco_de_dados, "ACM_GV", "ACR_Hazel", 
                            "Hazel (2008) / Grand Valley (2012)", 
                            "r = 0,043 / p-valor = 0,712 / n = 76")

# G3: Cipriani / Hazel
g3 <- criar_dispersao_final(banco_de_dados, "ACM_Hazel", "ACR_Cipriani", 
                            "Cipriani (2009) / Hazel (2008)", 
                            "r = 0,279 / p-valor = 0,043 / n = 53")

# G4: Cipriani / Grand Valley
g4 <- criar_dispersao_final(banco_de_dados, "ACM_GV", "ACR_Cipriani", 
                            "Cipriani (2009) / Grand Valley (2012)", 
                            "r = -0,022 / p-valor = 0,811 / n = 119")

library(patchwork)

figura_3_final <- (g1 + g2) / (g3 + g4) +
  plot_annotation(
    title = "Figura 3\nCorrelação entre idade de responsabilidade\ncriminal e a de maioridade penal",
    caption = "Fonte: Gráficos elaborados pelos autores com base em Hazel (2008), Cipriani (2009) e Grand Valley State University (2012).",
    theme = theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 12),
      plot.caption = element_text(hjust = 0, size = 8)
    )
  )

print(figura_3_final)

#Para fazer o modelo de regressão e gerar a tabela 3:

# Executando a regressão linear múltipla (MQO)
modelo_regressao_tabela3 <- lm(Homi_rate_UNODC ~ ACM_Hazel + IDH + ginet_solt + DesempregoLongo, 
                       data = banco_de_dados)

# Visualizando os resultados (Coeficientes, t, p-valor)
summary(modelo_regressao_tabela3)

lm.beta(modelo_regressao_tabela3)

install.packages("lm.beta")
library(lm.beta)



#para fazer a tabela 4 

modelo_regressao_tabela4 <- lm(Homi_rate_UNODC ~ ACM_GV + IDH + ginet_solt + DesempregoLongo, 
                     data = banco_de_dados)
summary(modelo_regressao_tabela4)

lm.beta(modelo_regressao_tabela4)

#para fazer a tabela 5
modelo_regressao_tabela5 <- lm(Homi_rate_UNODC ~ ACR_Hazel + IDH + ginet_solt + DesempregoLongo, 
                               data = banco_de_dados)
summary(modelo_regressao_tabela5)


#para fazer a tabela 6

modelo_regressao_tabela6 <- lm(Homi_rate_UNODC ~ ACR_Cipriani + IDH + ginet_solt + DesempregoLongo, 
                               data = banco_de_dados)
summary(modelo_regressao_tabela6)



# Transforma todos os valores 999 da coluna ACM_Hazel em NA
banco_de_dados$ACR_Cipriani[banco_de_dados$ACR_Cipriani == 999] <- NA
