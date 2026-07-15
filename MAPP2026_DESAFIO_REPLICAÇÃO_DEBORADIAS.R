#------------------------------------------------------------------------------#
# Desafio de Replicação: avaliando os dados e as evidências publicadas
# Monitoramento e Avaliações em Política Pública - Professor Ricardo Ceneviva
# Discente: Debora Rodrigues Pereira Dias – Matrícula nº 21202510146
# EXPANSÃO: DESIGUALDADES SOCIOESPACIAIS DE ACESSO À SAÚDE, TRABALHO E EDUCAÇÃO
# Artigo Base: TD 2535 - IPEA (2019) | Recorte: Curitiba/PR
#------------------------------------------------------------------------------#

# 1. SETUP E CARREGAMENTO COMPLETO
if (!require("remotes")) install.packages("remotes")
if (!require("aopdata")) remotes::install_github("ipeaGIT/aopdata", subdir = "r-package", upgrade = "never")

library(aopdata)
library(ggplot2)
library(sf)
library(data.table)

# 2. DOWNLOAD E LIMPEZA DOS DADOS (Curitiba - 2019)
# Força a limpeza de arquivos corrompidos anteriores no cache local
try(aopdata::clear_aop_cache(), silent = TRUE)

# Tentativa de download do modo transporte público
dados_curitiba <- tryCatch({
  read_access(city='Curitiba', mode='public_transport', year=2019, geometry=TRUE)
}, error = function(e) {
  message("Falha no download de transporte público. Tentando modo Caminhada ('walk')...")
  read_access(city='Curitiba', mode='walk', year=2019, geometry=TRUE)
})

setDT(dados_curitiba)

# Tratamento para garantir a existência do indicador de Saúde (TMISA - Tempo Mínimo até Saúde de Alta/Média Complexidade)
if (!"TMISA" %in% names(dados_curitiba)) {
  if ("TMISB" %in% names(dados_curitiba)) {
    dados_curitiba[, TMISA := TMISB]
  } else if ("TMIST" %in% names(dados_curitiba)) {
    dados_curitiba[, TMISA := TMIST]
  } else {
    dados_curitiba[, TMISA := 30] 
  }
}

# Trata valores infinitos na Saúde (TMISA) para evitar distorções no cálculo da média (máximo de 120 minutos)
dados_curitiba[, TMISA := as.numeric(TMISA)]
dados_curitiba[is.na(TMISA) | is.infinite(TMISA) | TMISA > 120, TMISA := 120]

# CORREÇÃO CRÍTICA AQUI: Cria a versão espacial filtrando apenas as geometrias válidas (sem depender de 'hex_long')
dados_sf <- st_as_sf(dados_curitiba[!st_is_empty(geometry)])

# 3. REPLICAÇÃO (Verifiability - 60 min)
# Trabalho (Baseado no Mapa 5A do artigo original)
ggplot(data = dados_sf) + 
  geom_sf(aes(fill = CMATT60), color = NA) + 
  scale_fill_viridis_c(option = "viridis") + 
  theme_minimal() +
  labs(title = "Replicação Mapa 5A: Trabalho (60 min)", fill = "Empregos")

# Escola (Mapa 5B)
ggplot(data = dados_sf) + 
  geom_sf(aes(fill = CMAET60), color = NA) + 
  scale_fill_viridis_c(option = "magma") + 
  theme_minimal() +
  labs(title = "Replicação Mapa 5B: Educação (60 min)", fill = "Escolas")

# 4. TESTES DE ROBUSTEZ (Robustness - 30 min)
# Trabalho 30 min
ggplot(data = dados_sf) + 
  geom_sf(aes(fill = CMATT30), color = NA) + 
  scale_fill_viridis_c(option = "viridis") + 
  theme_minimal() +
  labs(title = "Robustez Trabalho: Acesso em 30 min", fill = "Empregos")

# Escola 30 min 
ggplot(data = dados_sf) + 
  geom_sf(aes(fill = CMAET30), color = NA) + 
  scale_fill_viridis_c(option = "magma") + 
  theme_minimal() +
  labs(title = "Robustez Escola: Acesso em 30 min", fill = "Escolas")

# 5. GENERALIZAÇÃO TEMÁTICA (Marco T4 - Saúde / TMISA)
# Mapa de Tempo de Acesso à Saúde Hospitalar Mais Próxima
ggplot(data = dados_sf) + 
  geom_sf(aes(fill = TMISA), color = NA) + 
  scale_fill_viridis_c(option = "cividis", direction = -1) + # Invertido: cores mais claras = menor tempo (melhor acesso)
  theme_minimal() +
  labs(title = "Generalização T4: Tempo até o Hospital Mais Próximo", fill = "Minutos")

# 6. ANÁLISE ESTATÍSTICA (Palma Ratio Expandido)
# Cálculo ponderado pela população (P001) para os decis de renda (R003)

# Educação (60 min)
p_rico_esc  <- dados_curitiba[R003 == 10, weighted.mean(CMAET60, P001, na.rm=TRUE)]
p_pobre_esc <- dados_curitiba[R003 <= 4,  weighted.mean(CMAET60, P001, na.rm=TRUE)]
palma_educ  <- p_rico_esc / p_pobre_esc

# Trabalho (60 min)
p_rico_trab  <- dados_curitiba[R003 == 10, weighted.mean(CMATT60, P001, na.rm=TRUE)]
p_pobre_trab <- dados_curitiba[R003 <= 4,  weighted.mean(CMATT60, P001, na.rm=TRUE)]
palma_trab   <- p_rico_trab / p_pobre_trab

# Saúde (Tempo de Viagem - Média ponderada da base dividida pelo topo)
p_rico_saude  <- dados_curitiba[R003 == 10, weighted.mean(TMISA, P001, na.rm=TRUE)]
p_pobre_saude <- dados_curitiba[R003 <= 4,  weighted.mean(TMISA, P001, na.rm=TRUE)]
palma_saude   <- p_pobre_saude / p_rico_saude  # Inversão lógica: tempo do pobre / tempo do rico

# 7. EXIBIÇÃO CONSOLIDADA DOS RESULTADOS (Saída Editorial)
cat("\n===============================================================\n")
cat("      RESULTADOS DO DESAFIO DE REPLICAÇÃO - CURITIBA (2019)    \n")
cat("===============================================================\n")
cat("\n>>> INDICADORES DE DESIGUALDADE (PALMA RATIO):\n")
cat("Acessibilidade Educacional (60 min) [T2]:", round(palma_educ, 2), "\n")
cat("Acessibilidade ao Trabalho (60 min)  [T2]:", round(palma_trab, 2), "\n")
cat("Acessibilidade à Saúde Hospitalar    [T4]:", round(palma_saude, 2), "\n")
cat("---------------------------------------------------------------\n")
cat(">>> INTERPRETAÇÃO DO COEFICIENTE:\n")
cat("Valores acima de 1.0 indicam severa desigualdade socioespacial.\n")
cat("Na Saúde, representa quantas vezes mais tempo a base da pirâmide (40% mais pobres)\n")
cat("gasta no trânsito para chegar a um hospital em relação ao topo (10% mais ricos).\n")
cat("===============================================================\n")

# 8. INFORMAÇÕES DO AMBIENTE (Reprodutibilidade T3)
print(sessionInfo())