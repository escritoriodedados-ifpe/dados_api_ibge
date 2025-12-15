library(httr)
library(jsonlite)
library(dplyr)
library(tidyverse)
library(ggplot2)

#Agregados
url =  "https://servicodados.ibge.gov.br/api/v3/agregados?periodo=P5[202001]" # nivel municipio

response = GET(url)

dados_json <- content(response, "text", encoding = "UTF-8")
dados_brutos <- fromJSON(dados_json)





# Definindo a função
consultarapi_ibge <- function(comprimento, largura) {
  area <- comprimento * largura
  # Retorno implícito (sem usar return())
  area 
}

consultarapi_ibge <- function(agregado_ibge, va_ibge) {
  url_ibge <- paste0("https://servicodados.ibge.gov.br/api/v3/agregados/",agregado_ibge,"/periodos/2022/variaveis/",va_ibge,"?localidades=N6[N3[26]]|N3[26]&classificacao=58[95253]" )
  response <- GET(url_ibge)
  resultado_df <- data.frame()
 
   if (http_status(response)$category == "Success") {
  
    dados_json <- content(response, "text", encoding = "UTF-8")
    dados_brutos <- fromJSON(dados_json)
  
    if (is.null(dados_brutos) || length(dados_brutos) == 0) {
     cat("A API retornou um resultado vazio ou nulo.\n")
    } else {
        dados = dados_brutos[[4]]
        resultado_df= dados[[1]]$series
     }

  }
return(resultado_df)
}

graf_top10 <- function (df){


munic_nome = df[[1]]$localidade$nome
valor = as.integer(df[[1]]$serie[[1]])

tb = data.frame(munic_nome,valor)

tb = tb[tb$munic_nome != "Pernambuco",]


tb20= tb%>%
  arrange(desc(valor))%>%
  slice_head(n = 20)%>%
  mutate(categoria = fct_reorder(munic_nome, valor))

graf=tb20%>%
      ggplot(aes(x=categoria,y=valor,label = valor))+
      geom_bar(stat = "identity")+
      geom_label()+
      coord_flip()
return(graf)
}


#10089- População residente, total e quilombola, por sexo e grupos de idade, segundo localização e situação do domicílio

#Variavel
#93- População residente
#1000093- População residente - percentual do total geral
#4709- Pessoas quilombolas
#1004709- Pessoas quilombolas - percentual do total geral
#4728- Percentual de pessoas quilombolas no total de população residente

agregado_ibge=9591
va_ibge=8862

df = consultarapi_ibge(agregado_ibge,va_ibge)

graf_top10(df)

