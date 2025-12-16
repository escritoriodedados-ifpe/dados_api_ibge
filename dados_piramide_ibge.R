
library(httr)
library(dplyr)

# paramentos das consulta a tabela de população residente por sexo, Faixa Etária segundo o município
table_id = "10089"
variable_id = "93"
periodo = "2022"
location_id = "N6[N3[26]]"
classification_id = "2[4,5]|58[1140,1141,1142,1143,1144,1145,1146,1147,1148,1149,1150,1151,1152,1153,1154,1155,6802,6803,92963,92964,92965]"

url <- paste0(
  "https://servicodados.ibge.gov.br/api/v3/agregados/", table_id,
  "/periodos/", periodo,
  "/variaveis/", variable_id,
  "?localidades=", location_id,
  "&classificacao=", classification_id
)

response <- GET(url)

status_code(response)


data <- content(response, "parsed", encoding = "UTF-8")

dfj = list()

for (j in 1: length(data[[1]]$resultados)){
  
  resultado_principal <- data[[1]]$resultados[[j]]
      
  raw_series <- resultado_principal$series
  
  df_list <- list()
  
    for (i in 1:length(raw_series)) {
        municipio_nome_completo <- raw_series[[i]]$localidade$nome
        municipio_id <- raw_series[[i]]$localidade$id
        sexo_desc = resultado_principal$classificacoes[[1]]$categoria[[1]]
        FaixaEtaria_desc = resultado_principal$classificacoes[[2]]$categoria[[1]]
        
        valor_str <- raw_series[[i]]$serie
        
        df_list[[length(df_list) + 1]] <- data.frame(
          Municipio = municipio_nome_completo,
          CodigoMunicipio = municipio_id,
          Sexo = sexo_desc,
          Faixa_etaria = FaixaEtaria_desc ,
          Valor = as.character(valor_str),
          stringsAsFactors = FALSE)
        
      }
      dfj<- bind_rows(df_list)
      
      if (j==1) { df = dfj
      }else{ 
        df <- rbind(df,dfj)
        }
      
}      

# converter variavel dimensão Valor para numerico
df <- df %>%
  mutate(
    Valor = as.numeric(gsub("\\.", "", Valor))
  )

# Carregar lista de municipio por região imediata de PE

ri = readxl:: read_excel("RELATORIO_DTB_BRASIL_2024_MUNICIPIOS_PE.xlsx")


df_ri = data.frame(cod_ri=ri$'Região Geográfica Imediata',CodigoMunicipio = ri$'Código Município Completo')


df = merge(df,df_ri)


print("Dados processados com sucesso:")
print(head(df)) # Mostra as primeiras linhas do data.frame resultante

write.csv(df,"dados_piramede_ibge.csv")


ri_id = "260002"


# piramide etária
dados=df%>%
  filter(cod_ri==ri_id)%>%
  group_by(cod_ri, Faixa_etaria,Sexo) %>% summarise(total.pop = sum(Valor,na.rm = TRUE)) %>%
  group_by(cod_ri) %>% mutate(p.pop = total.pop/sum(total.pop,na.rm = TRUE)*100)

dados["Faixa_fator"]=as.factor(dados$Faixa_etaria)
# ordenar as faixas etárias
ordem_faixa=c("0 a 4 anos","5 a 9 anos","10 a 14 anos",    
"15 a 19 anos","20 a 24 anos","25 a 29 anos",    
"30 a 34 anos","35 a 39 anos","40 a 44 anos",    
"45 a 49 anos","50 a 54 anos","55 a 59 anos",    
"60 a 64 anos","65 a 69 anos","70 a 74 anos",    
"75 a 79 anos","80 a 84 anos","85 a 89 anos",    
"90 a 94 anos","95 a 99 anos","100 anos ou mais")

dados$Faixa_etaria= factor(dados$Faixa_etaria,
                                levels= ordem_faixa)
dados=dados%>%
  arrange(Faixa_etaria)

h.pop = subset(dados,dados$Sexo=="Homens")$p.pop
m.pop = subset(dados,dados$Sexo=="Mulheres")$p.pop
age = unique(df$Faixa_etaria)

library(DescTools)

PlotPyramid(h.pop, 
            m.pop,
            ylab = age, space = 0, col = c("cornflowerblue", "indianred"),
            xlim=c(-5,5),
            main="Pirâmide etária",
            lxlab="Homem", rxlab="Mulher", gapwidth=0, ylab.x=-5 )
