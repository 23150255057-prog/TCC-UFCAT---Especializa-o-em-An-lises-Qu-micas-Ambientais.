> Unificada %>%
+     group_by(`Ano de referência`) %>%
+     summarise(
+         media = mean(`Valor LD`, na.rm = TRUE),
+         mediana = median(`Valor LD`, na.rm = TRUE),
+         maximo = max(`Valor LD`, na.rm = TRUE),
+         minimo = min(`Valor LD`, na.rm = TRUE),
+         desvio_padrao = sd(`Valor LD`, na.rm = TRUE),
+         n = n()
+     )
# A tibble: 3 × 7
  `Ano de referência`  media mediana maximo minimo desvio_padrao     n
                <dbl>  <dbl>   <dbl>  <dbl>  <dbl>         <dbl> <int>
1                2020 0.0325    0.03   0.06  0.006        0.0195    22
2                2021 2.09      0.06  60.6   0.006       10.8       62
3                2022 3.76      0.06  60.6   0.006       14.3       68
1. Ver distribuição com boxplot
Para visualizar se há outliers e comparar anos:
ggplot(Unificada, aes(x = factor(`Ano de referência`), y = `Valor LD`)) +
    geom_boxplot(fill = "lightblue") +
    labs(title = "Distribuição de Valor LD por Ano",
         x = "Ano de Referência", y = "Valor LD") +
    theme_minimal()

2. Filtrar por parâmetro
Para cada tipo de agrotóxico, use:
Unificada %>%
    group_by(Parâmetro, `Ano de referência`) %>%
    summarise(
        media = mean(`Valor LD`, na.rm = TRUE),
        n = n()
    ) %>%
    arrange(desc(media))
3. Exportar os resultados para Excel
Se quiser salvar essa tabela como Excel ou CSV:
write.csv(Unificada %>%
    group_by(`Ano de referência`) %>%
    summarise(
        media = mean(`Valor LD`, na.rm = TRUE),
        mediana = median(`Valor LD`, na.rm = TRUE),
        maximo = max(`Valor LD`, na.rm = TRUE),
        minimo = min(`Valor LD`, na.rm = TRUE),
        desvio_padrao = sd(`Valor LD`, na.rm = TRUE),
        n = n()
    ),
    file = "resumo_por_ano.csv", row.names = FALSE)
1. Estatísticas por Parâmetro (agrotóxico) e Ano
Por substância e ano, incluindo média, mediana, máximo etc.:
resumo_por_parametro <- Unificada %>%
  group_by(Parâmetro, `Ano de referência`) %>%
  summarise(
    media = mean(`Valor LD`, na.rm = TRUE),
    mediana = median(`Valor LD`, na.rm = TRUE),
    maximo = max(`Valor LD`, na.rm = TRUE),
    minimo = min(`Valor LD`, na.rm = TRUE),
    desvio_padrao = sd(`Valor LD`, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

# Exportar
write.csv(resumo_por_parametro,
          "C:/Users/priscila.teodoro/Desktop/resumo_por_parametro.csv",
          row.names = FALSE)
2. Gráfico de Boxplot por Agrotóxico e Ano
Se quiser ver a distribuição dos valores LD por substância ao longo dos anos:
ggplot(Unificada, aes(x = factor(`Ano de referência`), y = `Valor LD`)) +
  geom_boxplot(fill = "lightgreen") +
  facet_wrap(~Parâmetro, scales = "free_y") +
  labs(title = "Distribuição dos Valores LD por Parâmetro e Ano",
       x = "Ano", y = "Valor LD") +
  theme_minimal(base_size = 10)
💡 Pode demorar um pouco para gerar, dependendo do número de substâncias.
3. Frequência de Detecção por Parâmetro
Para saber quais agrotóxicos foram detectados com mais frequência:
frequencia_parametros <- Unificada %>%
  group_by(Parâmetro) %>%
  summarise(deteccoes = sum(!is.na(`Valor LD`)), .groups = "drop") %>%
  arrange(desc(deteccoes))

print(frequencia_parametros)
4. Comparar com o Valor Máximo Permitido (VMP)
Você tem os VMPs de cada substância? Se sim, podemos fazer uma comparação automática. Exemplo:
# Suponha que você tenha uma tabela com os VMPs
vmps <- data.frame(
  Parâmetro = c("Glifosato + AMPA", "Atrazina", "Simazina"),
  VMP = c(0.5, 0.002, 0.002) # valores em µg/L (exemplo)
)

comparacao <- Unificada %>%
  left_join(vmps, by = "Parâmetro") %>%
  mutate(acima_do_limite = `Valor LD` > VMP)

# Ver quantas vezes cada parâmetro ultrapassou o VMP
comparacao %>%
  group_by(Parâmetro) %>%
  summarise(
    total = n(),
    acima_VMP = sum(acima_do_limite, na.rm = TRUE),
    percentual_acima = round(100 * acima_VMP / total, 1),
    .groups = "drop"
  )
library(dplyr)

resumo_parametros <- Unificada %>%
  left_join(vmps, by = "Parâmetro") %>%
  mutate(acima_do_limite = `Valor LD` > VMP) %>%
  group_by(Parâmetro) %>%
  summarise(
    total_amostras = n(),
    qtd_acima_vmp = sum(acima_do_limite, na.rm = TRUE),
    perc_acima_vmp = round(100 * qtd_acima_vmp / total_amostras, 1),
    media_valorLD = round(mean(`Valor LD`, na.rm = TRUE), 3),
    mediana_valorLD = round(median(`Valor LD`, na.rm = TRUE), 3),
    max_valorLD = round(max(`Valor LD`, na.rm = TRUE), 3),
    min_valorLD = round(min(`Valor LD`, na.rm = TRUE), 3),
    .groups = "drop"
  ) %>%
  arrange(desc(perc_acima_vmp))

write.csv(resumo_parametros, "tabela_completa_resumo_parametros.csv", row.names = FALSE)
1. Teste Kruskal-Wallis para comparar Valor LD entre parâmetros
Para muitos parâmetros e valores repetidos, esse teste não pressupõe normalidade.
library(dplyr)

# Filtrar só parâmetros com mais de 1 amostra e variação para evitar erro
parametros_validos <- Unificada %>%
  group_by(Parâmetro) %>%
  filter(n() > 1) %>%
  filter(sd(`Valor LD`, na.rm = TRUE) > 0) %>%
  distinct(Parâmetro) %>%
  pull()

# Rodar Kruskal-Wallis entre parâmetros
kruskal_result <- kruskal.test(`Valor LD` ~ Parâmetro, data = Unificada %>% filter(Parâmetro %in% parametros_validos))
print(kruskal_result)
2. Análise do efeito do ano e parâmetro na concentração (Valor LD) — Kruskal-Wallis por ano
anos <- unique(Unificada$`Ano de referência`)

for (ano in anos) {
  cat("\nAno:", ano, "\n")
  dados_ano <- Unificada %>% filter(`Ano de referência` == ano, Parâmetro %in% parametros_validos)
  print(kruskal.test(`Valor LD` ~ Parâmetro, data = dados_ano))
}
3. Modelo logístico para efeito do ano e parâmetro na chance de ultrapassar VMP
Modela a variável binária acima_do_limite.
library(broom)
library(lme4)

# Preparar dados, tirar linhas sem VMP
dados_modelo <- Unificada %>%
  left_join(vmps, by = "Parâmetro") %>%
  filter(!is.na(VMP)) %>%
  mutate(acima_do_limite = as.integer(`Valor LD` > VMP),
         Ano = factor(`Ano de referência`),
         Parametro = factor(Parâmetro))

# Modelo logístico simples (efeitos fixos)
modelo_logit <- glm(acima_do_limite ~ Parametro + Ano, data = dados_modelo, family = binomial)
summary(modelo_logit)

# Para extrair odds ratios
exp(cbind(OddsRatio = coef(modelo_logit), confint(modelo_logit)))
Kruskal-Wallis rank sum test

data:  Valor LD by Parâmetro
Kruskal-Wallis chi-squared = 21.288, df = 4, p-value = 0.0002776
1. Instalar e carregar o pacote para o Dunn test
install.packages("FSA")  # só se não tiver instalado
library(FSA)
2. Rodar o teste post-hoc Dunn para múltiplas comparações
dunn_res <- dunnTest(`Valor LD` ~ Parâmetro, data = comparacao %>% filter(Parâmetro %in% c("Atrazina", "Glifosato + AMPA", "Simazina", "Alacloro", "Aldicarbe + Aldicarbesulfona + Aldicarbesulfóxido")),
                     method = "bonferroni")  # ajuste Bonferroni para múltiplos testes

print(dunn_res)
3. Gráfico com boxplots para visualizar as diferenças
library(ggplot2)

ggplot(comparacao %>% filter(Parâmetro %in% c("Atrazina", "Glifosato + AMPA", "Simazina", "Alacloro", "Aldicarbe + Aldicarbesulfona + Aldicarbesulfóxido")),
       aes(x = Parâmetro, y = `Valor LD`)) +
  geom_boxplot(fill = "lightblue") +
  labs(title = "Distribuição dos Valores LD por Parâmetro",
       x = "Parâmetro",
       y = "Valor LD (µg/L)") +
  theme_minimal()
