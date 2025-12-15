library(httr)
library(jsonlite)
library(dplyr)
library(tidyverse)
library(ggplot2)

#carregar municícipios com campi IFPE




# definição da função consulta

consultarapi_ibge <- function(agregado_ibge, va_ibge,cl_ibge,cat_ibge) {
  url_ibge <- paste0("https://servicodados.ibge.gov.br/api/v3/agregados/",agregado_ibge,"/periodos/2022/variaveis/",va_ibge,"?localidades=N6[N3[26]]|N3[26]&classificacao=",cl_ibge,"[",cat_ibge,"]")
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


graf_top20 <- function (df){


munic_nome = df[[1]]$localidade$nome
valor = as.integer(df[[1]]$serie[[1]])

tb = data.frame(munic_nome,valor)

tb_PE = tb[tb$munic_nome != "Pernambuco",] # para retirar o valor consolidado em Pernambuclo


tb20= tb_PE%>%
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

#classe 2 - Sexo
#6794- Total
#4- Homens
#5- Mulheres

#classe 58 - Grupo de idade
#95253- Total
#1140- 0 a 4 anos
#1141- 5 a 9 anos
#1142- 10 a 14 anos
#1143- 15 a 19 anos
#1144- 20 a 24 anos
#1145- 25 a 29 anos
#1146- 30 a 34 anos
#1147- 35 a 39 anos
#1148- 40 a 44 anos
#1149- 45 a 49 anos
#1150- 50 a 54 anos
#1151- 55 a 59 anos
#1152- 60 a 64 anos
#1153- 65 a 69 anos
#1154- 70 a 74 anos
#1155- 75 a 79 anos
#6802- 80 a 84 anos
#6803- 85 a 89 anos
#92963- 90 a 94 anos
#92964- 95 a 99 anos
#92965- 100 anos ou mais

#selecionar parametro da função
agregado_ibge=10089 # tabela de dados agredados
va_ibge=93 # variàvel

cl_ibge=2 # classe
cat_ibge=6794 # código da categoria 

# consulta em tabela: População residente, sexo e grupo de idade

df_residente = consultarapi_ibge(agregado_ibge,va_ibge,cl_ibge,cat_ibge)

df_homens = consultarapi_ibge(agregado_ibge,va_ibge,cl_ibge,cat_ibge=4)
df_mulheres = consultarapi_ibge(agregado_ibge,va_ibge,cl_ibge,cat_ibge=5)




# tabela geral por numinicípio

cod_munic = df_residente[[1]]$localidade$id
munic_nome = df_residente[[1]]$localidade$nome
pop_resd = as.integer(df_residente[[1]]$serie[[1]])
homens = as.integer(df_homens[[1]]$serie[[1]])
mulheres = as.integer(df_mulheres[[1]]$serie[[1]])
tb = data.frame(cod_munic,munic_nome,pop_resd,homens,mulheres)

# incluir grupo de idade
cod_grupoidade = c(1140:1155,6802:6803,92963:92965)
cl_ibge = 58
for (i in cod_grupoidade){
  cat_ibge= i
  df = consultarapi_ibge(agregado_ibge,va_ibge,cl_ibge,cat_ibge)
  valor= as.integer(df[[1]]$serie[[1]])
  tb = cbind(tb,grupo= valor)
}

view(tb)


 
graf_top20(df_residente)

