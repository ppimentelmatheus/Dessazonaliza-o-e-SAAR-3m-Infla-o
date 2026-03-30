#######################################################################
################ Série de Serviços e Industriais Subjacentes BCB ################

# Pacotes -----------------------------------------------------------------

library(tidyverse)
library(fabletools)
library(readxl)
library(dplyr)
library(feasts)
library(GetBCBData)
library(lubridate)
library(slider)


# Funções Acumular série 12 Meses -----------------------------------------

## 12 meses acumulada

roll_12m = function(x){
  slide_dbl(
    x,
    ~ (prod(1 + .x/100) -1) * 100,
    .before = 11,
    .complete = TRUE
  )
}

# SAAR

saar_3m = function(x){
  slide_dbl(
    x,
    ~ (prod(1 + .x/100)^4 - 1) * 100,
    .before = 2,
    .complete = TRUE
  ) 
} 
 

# Coleta de dados ---------------------------------------------------------

raw_bcb = GetBCBData::gbcbd_get_series(
  id = c(433, 29683, 29684),
  first.date = "2003-01-01",
  format.data = 'wide',
  use.memoise = FALSE
)

bcb_data = raw_bcb %>% 
  dplyr::rename('date' = ref.date,
                "ipca" = `id = 433`,
                'EX3_servicos' = `id = 29683`,
                'EX3_industriais' = `id = 29684`) |> 
  dplyr::mutate(date = tsibble::yearmonth(date)) |> 
  tsibble::as_tsibble(index = "date")


modelo_ser = fabletools::model(.data = bcb_data, x13 = feasts::X_13ARIMA_SEATS(EX3_servicos))
modelo_ind = fabletools::model(.data = bcb_data, x13 = feasts::X_13ARIMA_SEATS(EX3_industriais))


# Extrair a série ajustada
servicos_as <- components(modelo_ser) %>%
  as_tibble() %>%
  select(date, servicos_as = season_adjust) |> 
  dplyr::mutate(date = as.Date(date))

industria_as = components(modelo_ind) |> as_tibble() |> 
  select(date, industria_as = season_adjust) |> 
  dplyr::mutate(date = as.Date(date))

bcb_data = bcb_data |> left_join(servicos_as, by = "date")
bcb_data = bcb_data |> left_join(industria_as, by = 'date')


# Visualizar séries -------------------------------------------------------

ggplot2::ggplot(bcb_data, aes(x=date,))+
  geom_line(aes(y=EX3_servicos, colour = "EX3_servicos"))+
  geom_line(aes(y=servicos_as, colour = "Servicos Subjacentes Dessazonalizado"))+
  scale_color_manual("", values = c("EX3_servicos" = "red",
                                    "Servicos Subjacentes Dessazonalizado" = "darkblue"))+
  theme(legend.position = "bottom",
        panel.background = element_rect((fill = "white")))

# Acumular 12 meses -------------------------------------------------------

df_12m = bcb_data |> 
  arrange(date) |> 
  dplyr::mutate(across(c(ipca, servicos_as, industria_as), roll_12m, .names = "{.col}_12m"))

df_12m = df_12m |> 
  arrange(date) |> 
  dplyr::mutate(across(c(servicos_as, industria_as), saar_3m, .names = "{.col}_saar_3m"))


ggplot2::ggplot(df_12m, aes(x=date,))+
  geom_line(aes(y=servicos_as_12m, colour = "Servicos subjacentes"))+
  geom_line(aes(y=industria_as_12m, colour = "Industrial subjacente"))+
  scale_color_manual("", values = c("Servicos subjacentes" = "red",
                                    "Industrial subjacente" = "darkblue"))+
  theme(legend.position = "bottom",
        panel.background = element_rect((fill = "white")))


ggplot2::ggplot(df_12m, aes(x=date,))+
  geom_line(aes(y=df_12m$servicos_as_saar_3m, colour = "Servicos subjacentes"))+
  geom_line(aes(y=df_12m$industria_as_saar_3m, colour = "Industrial subjacente"))+
  scale_color_manual("", values = c("Servicos subjacentes" = "red",
                                    "Industrial subjacente" = "darkblue"))+
  theme(legend.position = "bottom",
        panel.background = element_rect((fill = "white")))  

  

  