********************************************************************************
* Análise Pense 2024 - 							Análise em: 08.09.2026
* Uso de Serviço - SES							Banco: PeNSE_Uso_Serviço_2024_BANCO
********************************************************************************

*-------------------------------------------------------------------------------
* Excluir alunos não frequentes (ind_expansao == 0): não foram entrevistados de
* fato, não fazem parte da amostra analítica (mantidos pelo IBGE só para os pesos)

keep if ind_expansao == 1


*-------------------------------------------------------------------------------
* Desfecho - Artigo 1 - Dor Dente
* Dor dental - Variável b10002
generate dor_dente = b10002
recode dor_dente -2=. -9=. 3=. 2=0
la val dor_dente dor_dente
la define dor_dente 0"Não" 1"Sim"

*Desfecho - Artigo 2 - Uso de Serviços
* Última Consulta odontológica: b10003
generate uso_serviço = b10003
recode uso_serviço -2=. -9=. 1=0 2/4=1
la val uso_serviço uso_serviço
la define uso_serviço 0"Não" 1"usou 12 meses"

*-------------------------------------------------------------------------------
* Idade: idade_agreg
generate idade_cat = idade_agreg
recode idade_cat -9=. 1=0 2=1 3=2 4=3
la val idade_cat idade_cat
la define idade_cat 0"<13" 1"13 a 15" 2"16 a 17" 3">=18"

* Sexo: b01001a
generate sexo = b01001a
recode sexo 2=0
la val sexo sexo
la define sexo 0"Fem" 1"Masc"

* Raça: b01002
generate raça = b01002
recode raça 1=0 2=1 3=2 4=3 5=4 -2=. -9=.
la val raça raça
la define raça 0"branca" 1"Preta" 2"Amarela" 3"Parda" 4"indigena" 

* Região: regiao
la val regiao regiao 
la define regiao 1"Norte" 2"Nordeste" 3"Sudeste" 4"Sul" 5"Centro-Oeste"


*-------------------------------------------------------------------------------
* Bens
* Celular: b01014
generate celular = b01014
recode celular -2=. -9=. 2=0

* Computador
generate computador = b01015b
recode computador -2=. -9=. 2=0
ta computador

* Carro: b01017
generate carro = b01017
recode carro -2=. -9=. 2=0

* Moto: b01018a
generate moto = b01018a
recode moto -2=. -9=. 2=0

* Internet: b01016
generate internet = b01016
recode internet -2=. -9=. 2=0

* Educação
* Escolaridade da Mãe: b01008b
generate escolaridade_mae = b01008b
recode escolaridade_mae -9=. -2=. 8=. 1=0 2=1 3=2 4=3 5=4 6=5 7=6
la val escolaridade_mae escolaridade_mae
la define escolaridade_mae 0"Não Estudou" 1"Não terminou o Ensino Fundamental" 2"Terminou o Ensino Fundamental" 3"Não terminou o Ensino Médio" 4"Terminou o Ensino Médio" 5"Não terminou o Ensino Superior" 6"Terminou o Ensino Superior"

* Tipo de escola: dep_admin
generate tipo_escola = dep_admin
recode tipo_escola 1=0 2=1 
la val tipo_escola tipo_escola
la define tipo_escola 0"Pública" 1"Privada"
ta tipo_escola

* Condições de habitação
* Número de moradores
generate n_moradores = b01010a
recode n_moradores -9=. -2=.

* Número de banheiros
generate n_banheiro = b01019a
recode n_banheiro -9=. -2=.

* Empregada Doméstica
generate empregada_domestica = b01020a
recode empregada_domestica -9=. -2=. 2=0

*-------------------------------------------------------------------------------
* Versões em tercil de n_moradores e n_banheiro — para uso exclusivo na tabela de missing (apenas em função de representar melhor, invés de usar Mean-SD)
xtile n_moradores_ter = n_moradores, nq(3)
xtile n_banheiro_ter  = n_banheiro,  nq(3)
*-------------------------------------------------------------------------------


*-------------------------------------------------------------------------------
********************************************************************************
* ANÁLISE FATORIAL EXPLORATÓRIA E CONFIRMATÓRIA
********************************************************************************
* Exploratória
factor escolaridade_mae tipo_escola n_moradores n_banheiro empregada_domestica carro moto computador celular internet
factor escolaridade_mae tipo_escola n_banheiro empregada_domestica carro computador celular internet, factor(1)

* Confirmatória
*sem (SES -> bens escola rendafamiliar), method(mlmv)
gsem (escolaridade_mae <- SES, ologit) (tipo_escola <- SES, logit) (n_banheiro <- SES) (empregada_domestica <- SES, logit) (carro <- SES, logit) (computador <- SES, logit) (celular <- SES, logit) (internet <- SES, logit), latent(SES)


* Gerando o Fator
predict fator_ses, latent(SES)
xtile SES = fator_ses, nq(5)

* Cargas padronizadas
*sem, standardized

* Índices de Modificação
*estat mindices

* Ajuste global do modelo (fit)
*estat gof, stats(all)


* Pontos de corte recomendados
* https://imaging.mrc-cbu.cam.ac.uk/statswiki/FAQ/thresholds


/****************************************************************************************
EXPLICAÇÃO PADRONIZAÇÃO DAS CARGAS FATORIAIS APÓS GSEM

O comando gsem estima coeficientes não padronizados. Para compará-los às cargas
fatoriais padronizadas (como as apresentadas pelo lavaan ou Mplus), é necessário
padronizá-los manualmente.

Sejam:

λ  = coeficiente estimado para o indicador
ψ  = variância do fator latente (var(SES))
θ  = variância residual da variável contínua

-----------------------------------------------------------------------------------------
1. INDICADORES CONTÍNUOS (família Gaussian)

Para variáveis contínuas, a carga padronizada é:

                λ × √ψ
λ_pad = -----------------------------
        √( λ²×ψ + θ )

onde:

λ = coeficiente do gsem
ψ = var(SES)
θ = variância residual da variável

Exemplo:

display (0.4169136*sqrt(2.453872)) sqrt(0.4169136^2*2.453872 + 0.5146936)

-----------------------------------------------------------------------------------------
2. INDICADORES BINÁRIOS OU ORDINAIS (logit/ologit)

Nos modelos logísticos a variância residual não é estimada.

Assume-se

Var(erro) = π²/3 = 3.289868

Assim, a carga padronizada é:

                    λ × √ψ
λ_pad = ------------------------------------------
        √( λ²×ψ + π²/3 )

No Stata, π pode ser obtido por _pi.

Exemplo:

display (1.735488*sqrt(2.453872)) sqrt(1.735488^2*2.453872 + (_pi^2/3))

-----------------------------------------------------------------------------------------
INTERPRETAÇÃO

As cargas padronizadas variam aproximadamente entre -1 e +1.

Valores usuais:

<0.30      indicador fraco
0.30-0.49  moderado
0.50-0.69  bom
≥0.70      forte

Essas cargas são diretamente comparáveis entre indicadores e representam a correlação
padronizada entre cada variável observada e o fator latente.

Referências:
Bollen KA. Structural Equations with Latent Variables. Wiley, 1989.
Muthén B. Latent Variable Analysis. Psychometrika, 1984.
****************************************************************************************/

********************************************************************************
*COMANDO para padronização da carga fatorial de cada variável
********************************************************************************
*Comandos prontos para cada variável observavel da PeNSE 2024

*--------------------------------------------------------------------------------
*1. INDICADORES CONTÍNUOS (família Gaussian) - comando:
*display (λ*sqrt(ψ)) / sqrt(λ^2*ψ + θ)

*N_banheiro:
display (0.4374996*sqrt(2.29457)) / sqrt(0.4374996^2*2.29457 + 0.502242)

*Apenas para registro não entrou na latente
*N_moradores
display (-.0996485*sqrt(3.050411)) / sqrt(-.0996485^2*3.050411 + 1.95118)

*-------------------------------------------------------------------------------
*2. INDICADORES BINÁRIOS OU ORDINAIS (logit/ologit) - comando:
*display (λ*sqrt(ψ)) / sqrt(λ^2*ψ + (_pi^2/3))

*Escolaridade_mae:
*COM REMOÇÃO DO IND_EXPNAO:
display (1.136578*sqrt(2.29457)) / sqrt(1.136578^2*2.29457 + (_pi^2/3))
*SEM REMOÇÃO:
display (1.133692*sqrt(2.303062)) / sqrt(1.133692^2*2.303062 + (_pi^2/3))

*Tipo_escola:
display (1.805923*sqrt(2.29457)) / sqrt(1.805923^2*2.29457 + (_pi^2/3))

*Empregada_domestica
display (1*sqrt(2.29457)) / sqrt(1^2*2.29457 + (_pi^2/3))

*Carro
display (1.423324*sqrt(2.29457)) / sqrt(1.423324^2*2.29457 + (_pi^2/3))

*Computador
display (1.725878*sqrt(2.29457)) / sqrt(1.725878^2*2.29457 + (_pi^2/3))

*Celular
display (0.7194129*sqrt(2.29457)) / sqrt(0.7194129^2*2.29457 + (_pi^2/3))

*Internet
display (1.62878*sqrt(2.29457)) / sqrt(1.62878^2*2.29457 + (_pi^2/3))

*Apenas para registro não entrou na latente
*Moto
display (-.1670843*sqrt(3.050411)) / sqrt(-.1670843^2*3.050411 + (_pi^2/3))
********************************************************************************

********************************************************************************
*COMANDO para calcular o "erro de mensuração" (δ)
********************************************************************************
/*******************************************************************************
O que é erro de mensuração
a fração da variância do indicador que não tem origem no construto latente (SES) que ele deveria estar medindo. Em outras palavras, é tudo que faz aquele indicador ser uma medida imperfeita de posição socioeconômica.

Exemplo: imprecisão na coleta: o adolescente respondeu errado, não sabia a renda/escolaridade da mãe, houve erro de codificação do questionário, etc. Isso é ruído aleatório puro.

*Fórmula: δ = 1 − λ²
λ — carga fatorial padronizada
λ² — variância explicada (communalidade): Elevar λ ao quadrado converte a correlação em proporção de variância explicada
1 — variância total do indicador - Como o indicador está numa métrica padronizada, sua variância total é, por definição, igual a 1 (100%)

*******************************************************************************/

*Escolaridade_mae
display 1 - ^2

*Tipo_escola 
display 1 - ^2

*N_banheiro
display 1 - ^2

*Empregada_domestica
display 1 - ^2

*Carro 
display 1 - ^2

*Computador
display 1 - ^2

*Celular
display 1 - ^2

*Internet
display 1 - ^2


********************************************************************************
* Verificação das variáveis com missing
********************************************************************************
* Frequência de missing
misstable summarize regiao sexo idade_cat raça escolaridade_mae tipo_escola n_moradores n_banheiro empregada_domestica carro moto computador celular internet uso_serviço

local N = _N
misstable summarize regiao sexo idade_cat raça escolaridade_mae tipo_escola n_moradores n_banheiro empregada_domestica carro moto computador celular internet uso_serviço , generate(miss_)
foreach var of varlist miss_* {
    quietly summarize `var'
    display "`var': " r(mean)*100 "% missing"
}


*Calcular os Standardized Mean Differences (SMDs) Diferenças padronizadas das médias para Attition Level Evaluation

* Geral a variável missing (presença / ausência)
generate escola_missing = escolaridade_mae
recode escola_missing 0/max=1
recode escola_missing .=0 if escola_missing==.
la val escola_missing escola_missing
la define escola_missing 0"missing" 1"Não Missing"
ta escola_missing, missing

generate uso_serviço_missing = uso_serviço
recode uso_serviço_missing 0/max=1
recode uso_serviço_missing .=0 if uso_serviço_missing==.
la val uso_serviço_missing uso_serviço_missing
la define uso_serviço_missing 0"missing" 1"Não Missing"
ta uso_serviço_missing



* 1. Instalar o pacote stddiff
* ssc install stddiff

// 2. Calcular SMDs para todas as variáveis contínuas
* stddiff varlist, by(grupo)     // varlist são suas variáveis de interesse. grupo é a variável que indica se o participante foi seguido ou perdido (0 = seguido, 1 = perdido)

// 2. Calcular SMDs para todas as variáveis CATEGÓRICAS. Tem que adicionar o "i."
* stddiff i.varlist, by(grupo)   

stddiff  i.regiao i.sexo i.idade_cat i.raça i.tipo_escola i.n_moradores_ter i.n_banheiro_ter i.empregada_domestica i.carro i.moto i.computador i.celular i.internet i.uso_serviço , by(escola_missing)

stddiff  i.regiao i.sexo i.idade_cat i.raça i.escolaridade_mae i.tipo_escola i.n_moradores_ter i.n_banheiro_ter i.empregada_domestica i.carro i.moto i.computador i.celular i.internet, by(uso_serviço_missing)


* Interpretação:
* SMD < 0,1 → Diferença desprezível.
* 0,1 – 0,3 → Pequena diferença.
* 0,3 – 0,5 → Diferença moderada.
* > 0,5 → Grande diferença.

********************************************************************************
* MCAREST - TEST - Little's MCAR
********************************************************************************
*display "`c(sysdir_personal)'"
* discard

* Testando os missing da SES
mcartest empregada_domestica n_banheiro tipo_escola escolaridade_mae carro computador internet celular uso_serviço
* Se der p significativo, as perdas nao são aleatórias e se rejeita MCAR

* Avalidar CMD: Conditional Data Missingnes
* Testando se o padrão de missing é explicado pelas variáveis observadas:
mcartest escolaridade_mae tipo_escola internet carro computador celular n_banheiro empregada_domestica = i.idade_cat i.sexo i.raça i.regiao uso_serviço
* Mesmo após ajustar pelas covariáveis incluídas, há evidência de que o padrão de missing não é completamente explicado por essas variáveis observadas.


********************************************************************************
* Descritiva
********************************************************************************
svyset escola [pweight=peso_aluno_freq] , strata(estrato_exp) vce(linearized) singleunit(certainty) 

* Tabela 1 - Descrição da população
ta regiao
ta sexo
ta idade_cat
ta raça
ta uso_serviço

svy: prop i.regiao
svy: prop i.sexo
svy: prop i.idade_cat
svy: prop i.raça
svy: prop i.uso_serviço

*Tabela 2 - Proporção de dor dentária de acordo com as covariaveis
svy: prop uso_serviço if regiao==1
svy: prop uso_serviço if regiao==2
svy: prop uso_serviço if regiao==3
svy: prop uso_serviço if regiao==4
svy: prop uso_serviço if regiao==5

svy: prop uso_serviço if sexo==0
svy: prop uso_serviço if sexo==1

svy: prop uso_serviço if idade_cat==0
svy: prop uso_serviço if idade_cat==1
svy: prop uso_serviço if idade_cat==2
svy: prop uso_serviço if idade_cat==3

svy: prop uso_serviço if raça==0
svy: prop uso_serviço if raça==1
svy: prop uso_serviço if raça==2
svy: prop uso_serviço if raça==3
svy: prop uso_serviço if raça==4



********************************************************************************
siilogit SES uso_serviço [w=peso_aluno_freq]

siilogit_adj SES uso_serviço [w=peso_aluno_freq], adj(i.idade_cat)



********************************************************************************
* MICE
********************************************************************************
/*Verificar quais tem missing
ta regiao, m
ta sexo, m
ta idade_cat, m
ta raça, m
ta escolaridade_mae, m
ta tipo_escola, m
ta n_banheiro, m
ta empregada_domestica, m
ta carro, m
ta computador, m
ta celular, m
ta internet, m
ta uso_serviço, m
ta n_moradores, m
ta moto, m
*/


* Variáveis SES
//   empregada_domestica n_banheiro escolaridade_mae carro computador internet celular      
//   Sem missing: tipo_escola

// uso_serviço   raça idade_cat uso_serviço   
// Sem Missing:  regiao sexo

*-------------------------------------------------------------------------------
* Limpar configuração (se precisar)
mi stset, clear

* Definir para colocar as variáveis/bancos no formato long
* Em mlong, "observações completas não são repetidas". Só as incompletas ganham uma cópia física separada em cada banco (m=1 a 40); as completas continuam armazenadas fisicamente como m=0 (banco original), e são reaproveitadas quando qualquer comando monta a "visão" de m=1, m=2, etc.
mi set mlong 

* Variáveis que serão imputadas
mi register imputed  empregada_domestica n_banheiro escolaridade_mae carro computador internet celular raça idade_cat 

* Variáveis preditoras
mi register regular regiao sexo tipo_escola

mi impute chained ///
	(ologit, augment)   n_banheiro escolaridade_mae  idade_cat ///
	(logit, augment)   empregada_domestica carro computador internet celular ///
	(mlogit, augment)  raça   ///
    = i.regiao i.sexo i.tipo_escola, add(40) rseed(21) force

	
	
**** SELECIONAR MELHOR MODELO ****
* Se for ordinal                 Usar    (ologit)
* Se for multinomial (sem ordem) Usar    (mlogit)
* Se for contínua                Usar    (regress)
* Se for Binária                 Usar    (logit)

*A notação i. só se aplica a variáveis preditoras. Pra quem está sendo imputada, é a palavra-chave do método (ologit, mlogit, regress, logit) que diz ao Stata como tratar a distribuição daquela variável

* Testar esse abaixo:

*mi impute chained ///
*    (regress) crowding rendafamiliar idade ///
*    (ologit, augment) escola bens idade_cat ///
*    (logit) sexo ///
*    = crowding rendafamiliar idade escola bens idade_cat sexo ///
*      i.regiao i.raça, add(40) rseed(21)


********************************************************************************
* Qualquer recategorização aqui vai precisar ser feita usando "mi xeq:"
* ----------------------------------------------------------------------
* Criando os desfechos como decil
*mi xeq: xtile posição_social_10 = pos_social, nq(10)

* ---------------------------------------------------------------------------


********************************************************************************
* IPW - Inverse Probability of Weighting
********************************************************************************
* É importante criar o IPW em dados sem missig (preditores) pois se nao ele nao consegue estimar
* os pesos das pessoas com missing ele só estima de quem tem os dados completos. detalhe importante
*Reconde usado para deixar "tem dado" como referência (0) e "missing" como evento (1)

mi xeq: generate missing = uso_serviço_missing
mi xeq: recode missing 1=0 0=1
mi xeq: la val missing missing 
mi xeq: la define missing 0"Acompanhado" 1"missing"


//   empregada_domestica n_banheiro  escolaridade_mae carro computador internet celular      
//   Sem missing: tipo_escola

// uso_serviço   raça idade_cat uso_serviço 
// Sem Missing:  regiao sexo

mi xeq: logit missing i.regiao i.sexo i.idade_cat i.raça i.escolaridade_mae i.tipo_escola i.n_banheiro i.empregada_domestica i.carro i.computador i.celular i.internet              
mi xeq: predict p_missing, pr
mi xeq: generate p_obs = 1 - p_missing

* Estabilizar pesos. Vamos ver a média
*mi xeq: mean p_obs
* Aqui é necessário mudar pelo valor médio
*mi xeq: generate iptw_stab = 0.82 / p_obs

* Aqui faz automático: 
mi xeq: summarize p_obs
mi xeq: egen mean_p = mean(p_obs)
mi xeq: generate iptw_stab = mean_p / p_obs
mi xeq: summarize iptw_stab


* Como tinha alguns missing values nos preditores, alguns missing permaneceram. 
* então vou precisar ajustar pois geraram alguns IPTW missing.
mi xeq: replace iptw_stab = 1 if iptw_stab==.
mi xeq: summarize iptw_stab


********************************************************************************
* ANÁLISE FATORIAL EXPLORATÓRIA E CONFIRMATÓRIA dentro do MICE
********************************************************************************
capture drop SES

/*Dá um ponto de partida para o gsem começar e oculta o andamento da tela (para diminuir o tempo)
* ajustar uma vez no m=0 e guardar os coeficientes
* Valores iniciais: ajustar uma vez no m=0 e guardar os coeficientes (matriz b0)
* from(b0) só muda o ponto de partida da busca, não o resultado final.
* nolog oculta o andamento das iterações na tela.
* Conferido no m=1 (2024): com e sem from(b0), log-likelihood = -752433.76 e
* coeficientes iguais até a 5ª casa decimal; 2 iterações em vez de 11.
* ATENÇÃO: o b0 vale só para este modelo e este ano. Se mudar os indicadores
* ou o banco, refazer o ajuste no m=0.
**********/

mi xeq 0: gsem (empregada_domestica <- SES, logit) (n_banheiro <- SES) (tipo_escola <- SES, logit) (escolaridade_mae <- SES, ologit) (carro <- SES, logit) (computador <- SES, logit) (internet <- SES, logit) (celular <- SES, logit), latent(SES) ; matrix b0 = e(b)

* Rodar em todas as imputações partindo dessa solução
mi xeq: gsem (empregada_domestica <- SES, logit) (n_banheiro <- SES) (tipo_escola <- SES, logit) (escolaridade_mae <- SES, ologit) (carro <- SES, logit) (computador <- SES, logit) (internet <- SES, logit) (celular <- SES, logit), latent(SES) from(b0) nolog ; predict fator_ses, latent(SES) ; xtile SES_5 = fator_ses, nq(5)

* Conferir: as médias devem diferir entre m=1, 2 e 3
mi xeq 1 2 3: summarize fator_ses if miss_SES==1


/*Deixei tudo na mesma linha porque:
*Por causa do predict. Ele não recalcula o modelo, só usa as estimativas do último gsem que está na memória (o e()) para calcular o escore de cada pessoa. 
1. O mi xeq: gsem roda o modelo em m=0, 1, 2… até 40. Ao terminar, o que sobra na memória é o modelo da última imputação (m=40). 
2. O mi xeq: predict percorre m=0 a 40 de novo, mas, até onde eu entendo, aplicaria o modelo do m=40 aos dados de cada imputação. Os escores de todas as imputações sairiam de uma mesma solução do gsem, e não do modelo ajustado em cada uma.

*Antes:
mi xeq: gsem (empregada_domestica <- SES, logit) (n_banheiro <- SES) (tipo_escola <- SES, logit) (escolaridade_mae <- SES, ologit) (carro <- SES, logit) (computador <- SES, logit) (internet <- SES, logit) (celular <- SES, logit) , latent(SES) 

* Gerando o Fator
mi xeq: predict fator_ses, latent(SES)
mi xeq: xtile SES_5 = fator_ses, nq(5)
*******************************************************************************/


/*******************************************************************************
*Explicação para construção da variável latente com dados faltantes:

*Porque o valor muda para a pessoa que tem todos os dados nos bancos imputados:
Mesmo pra quem tem os 8 indicadores idênticos em todo m (as pessoas completas), o SES_5 final delas pode variar ligeiramente entre m=1, m=2, m=3... — não porque o dado delas mude, mas porque o λ e o var(SES) do modelo são reestimados em cada m, usando a amostra inteira daquele m, depois é gerado o valor SES de cada uma individualmente. Como as pessoas com dado imputado entram com valores diferentes em cada m, isso pode puxar ligeiramente os parâmetros do modelo (e, por consequência, os pontos de corte dos quintis no xtile) — o que pode, em casos raros, empurrar uma pessoa completa de um quintil pro vizinho entre uma imputação e outra, mesmo com o dado bruto dela sem mudar nada.

*Porque mesmo com missing a pessoa tem seu SES calculado:
Se a pessoa não tem todos os indicadores completos (banco original com missing) não entra no calculo do SEM.
Porém quando usamos gsem (exclusão por equação) funciona diferente: se uma pessoa não tem escolaridade_mae, ela só não contribui pra ajustar a equação de escolaridade — mas continua contribuindo normalmente pras outras 7 equações (carro, computador, internet, celular, empregada doméstica, banheiro, tipo de escola), e o predict consegue calcular um fator_ses/SES_5 pra ela, baseado nos 7 indicadores que ela tem, mesmo faltando 1.

********************************************************************************/

********************************************************************************
* Análise de Iniquidade
********************************************************************************
* Ajustar pesos com IPW (aqui a gente multiplica os pesos)
mi xeq: generate peso = peso_aluno_freq * iptw_stab 
* para o CIX a gente nao pode usar pesos com casas decimais, ele só funciona com pesos inteiros. Então precisaremos arredonda:
mi xeq: gen peso2 = round(peso)

*Checar se difere entre bancos (não pode ser igual)
mi xeq 1 2 3: summarize peso iptw_stab


* SALVAL BANCO AQUI

********************************************************************************
*--------------------- DOR DENTAL ----------------------------------------------
********************************************************************************
*O siilogit e o CIX excluem listwise de quem não tem o desfecho observado (dor_dente) — comporta-se como um comando de regressão padrão nesse aspecto, diferente do gsem (que tem a exceção documentada da exclusão por equação)

//Sobre o siilogit:
*Só compara os dois extremos (mais pobres e mais ricos)
* Variável de posição socioeconômica: precisa ser uma variável ordenada (ex.: quintis de SEP, escolaridade categorizada); precisa ordenar do mais pobre pro mais rico
* Aceita [if]/[in] para restringir por subgrupo
* O SII assume uma relação aproximadamente linear entre os subgrupos da variável de desigualdade e o desfecho.
* siilogit foi desenhado especificamente para desfechos binários.

//Sobre o CIX:
*Usa toda a distribuição, não só os estremos
*CIX negativo: a curva fica acima da linha → o desfecho (dor de dente) está concentrado entre os mais pobres.
*CIX positivo: a curva fica abaixo da linha → concentrado entre os mais ricos.
*CIX = 0: sem desigualdade relacionada a SES, a curva coincide com a linha.
*******************************************************************************/

* Comando: siilogit <variável de posição socioeconômica> <variável de saúde> [if] [in] [pesos]

* SII
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 [w=peso], nograph

/*CIX
mi estimate, cmdok: cixr SES_5 uso_serviço if idade_cat==0 [w=peso2], nograph corrected
mi estimate, cmdok: cixr SES_5 uso_serviço if idade_cat==1 [w=peso2], nograph corrected
mi estimate, cmdok: cixr SES_5 uso_serviço if idade_cat==2 [w=peso2], nograph corrected
mi estimate, cmdok: cixr SES_5 uso_serviço if idade_cat==3 [w=peso2], nograph corrected

//Sobre o CIX:
*Usa toda a distribuição, não só os estremos
*CIX negativo: a curva fica acima da linha → o desfecho (dor de dente) está concentrado entre os mais pobres.
*CIX positivo: a curva fica abaixo da linha → concentrado entre os mais ricos.
*CIX = 0: sem desigualdade relacionada a SES, a curva coincide com a linha.

*/

*Para calcular o valor de p automatico do RII
program rii_p
    tempname b V
    matrix `b' = e(b_mi)
    matrix `V' = e(V_mi)
    local rii = `b'[1,1]
    local se  = sqrt(`V'[1,1])
    local z   = (`rii' - 1)/`se'
    local p   = 2*normal(-abs(`z'))
    if `p' < 0.001 {
        local ptxt "< 0.001"
    }
    else {
        local ptxt = "= " + string(`p', "%5.3f")
    }
    display "RII = " %6.3f `rii' "   EP = " %8.5f `se' "   z = " %7.2f `z' "   p " "`ptxt'"
end


*RII (Ponto de nulidade é 1 e não zero aqui)
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 [w=peso], nograph rii
rii_p


********************************************************************************
* Análise de Sensibilidade Pattern-Mixture
********************************************************************************
* Criar indicador de valores imputados (1 se imputado, 0 se observado)
*As variáveis sem missing do banco 0 tem preservado a origem de cada linha — quem foi "emprestado" do banco 0 para o banco 1-40 continua marcado como _mi_m==0 enquanto os valores imputados do banco viram imputado==1
*Com isso o comando imputado==1 já é uma restrição por pessoa, não por banco inteiro (porque as linhas herdadas sem missing do banco 0 não são afetadas, ficam somente as linhas imputadas nos bancos 1-40).
*mi passive: generate imputado = (_mi_m > 0)

* Indicador combinado: a linha tinha pelo menos um dos 7 indicadores imputáveis de SES faltando originalmente no banco 0 (tipo_escola é regular/sem missing, por isso não entra aqui). Isso separa "imputado por causa do SES" de "imputado só por raça/idade".
* 1 = missing, 0 = completo; estava invertido apenas em escola_missing e dor_dente_missing

egen miss_SES = rowmax(miss_escolaridade_mae miss_n_banheiro miss_empregada_domestica miss_carro miss_computador miss_celular miss_internet)
	
mi register regular miss_SES


********************************************************************************
* Maior
********************************************************************************
*Gerar renda_maior
mi passive: generate SES_5_maior = SES_5

* Adicionar um aumento nas variável renda_corrigida, mas só nas variáveis imputadas
*mi passive: replace SES_5_maior = SES_5_maior + 1 if ((missing==1) & (imputado==1) & ( miss_SES))

*O comando imputado estava aumentando o SES no banco 0 também, invés de filtrar só para os bancos de 1-40, usei esse no lugar:
mi xeq 1/40: replace SES_5_maior = SES_5_maior + 1 if (miss_SES==1)  

* Limitar ao máximo da escala
mi passive: replace SES_5_maior = 5 if SES_5_maior > 5


* SII
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==0 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==1 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==2 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==3 [w=peso], nograph


/*CIX
mi estimate, cmdok: cixr SES_5_maior uso_serviço if idade_cat==0 [w=peso2], nograph corrected
mi estimate, cmdok: cixr SES_5_maior uso_serviço if idade_cat==1 [w=peso2], nograph corrected
mi estimate, cmdok: cixr SES_5_maior uso_serviço if idade_cat==2 [w=peso2], nograph corrected
mi estimate, cmdok: cixr SES_5_maior uso_serviço if idade_cat==3 [w=peso2], nograph corrected
*/

*RII (Ponto de nulidade é 1 e não zero aqui)
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==0 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==1 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==2 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==3 [w=peso], nograph rii
rii_p



********************************************************************************
* Menor
********************************************************************************
*Gerar renda_menor
mi passive: generate SES_5_menor = SES_5

* Adicionar um aumento nas variável renda_corrigida, mas só nas variáveis imputadas
*mi passive: replace SES_5_menor = SES_5_menor - 1 if ((missing==1) & (imputado==1))

*O comando imputado estava aumentando o SES no banco 0 também, invés de filtrar só para os bancos de 1-40, usei esse no lugar:
mi xeq 1/40: replace SES_5_menor = SES_5_menor - 1 if (miss_SES==1)

* Limitar ao máximo da escala
mi passive: replace SES_5_menor = 1 if SES_5_menor < 1


* SII
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==0 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==1 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==2 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==3 [w=peso], nograph


/*CIX
mi estimate, cmdok: cixr SES_5_menor uso_serviço if idade_cat==0 [w=peso2], nograph corrected
mi estimate, cmdok: cixr SES_5_menor uso_serviço if idade_cat==1 [w=peso2], nograph corrected
mi estimate, cmdok: cixr SES_5_menor uso_serviço if idade_cat==2 [w=peso2], nograph corrected
mi estimate, cmdok: cixr SES_5_menor uso_serviço if idade_cat==3 [w=peso2], nograph corrected
*/

*RII (Ponto de nulidade é 1 e não zero aqui)
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==0 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==1 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==2 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==3 [w=peso], nograph rii
rii_p



********************************************************************************
*   COMPLETE CASES ANÁLISE
********************************************************************************
* Análise de casos completos (banco 0, sem imputação)

*SII
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==0 [w=peso], nograph
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==1 [w=peso], nograph
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==2 [w=peso], nograph
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==3 [w=peso], nograph


*RII
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==0 [w=peso], nograph rii
rii_p 
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==1 [w=peso], nograph rii
rii_p
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==2 [w=peso], nograph rii
rii_p
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==3 [w=peso], nograph rii
rii_p


*Valor de p do RII
* <13 anos
display "z = " (1.590699 - 1)/.0598379
display "p = " 2*normal(-abs((1.590699 - 1)/.0598379))
* 13 a 15 anos
display "z = " (1.598385 - 1)/.0307488
display "p = " 2*normal(-abs((1.598385 - 1)/.0307488))
* 16 a 17 anos
display "z = " (1.433601 - 1)/.0339475
display "p = " 2*normal(-abs((1.433601 - 1)/.0339475))
* >=18 anos
display "z = " (1.109966 - 1)/.0672022
display "p = " 2*normal(-abs((1.109966 - 1)/.0672022))


/*CIX
mi xeq 0: cixr SES_5 uso_serviço if idade_cat==0 [w=peso2], nograph corrected
mi xeq 0: cixr SES_5 uso_serviço if idade_cat==1 [w=peso2], nograph corrected
mi xeq 0: cixr SES_5 uso_serviço if idade_cat==2 [w=peso2], nograph corrected
mi xeq 0: cixr SES_5 uso_serviço if idade_cat==3 [w=peso2], nograph corrected
*/



********************************************************************************
* Resultados dos Gráficos
********************************************************************************
mi svyset escola [pweight=peso_aluno_freq],  vce(linearized) singleunit(certainty)

* Dor Dental
mi xeq 0: svy: prop uso_serviço if SES_5==1 & idade_cat==0
mi xeq 0: svy: prop uso_serviço if SES_5==2 & idade_cat==0
mi xeq 0: svy: prop uso_serviço if SES_5==3 & idade_cat==0
mi xeq 0: svy: prop uso_serviço if SES_5==4 & idade_cat==0
mi xeq 0: svy: prop uso_serviço if SES_5==5 & idade_cat==0

mi xeq 0: svy: prop uso_serviço if SES_5==1 & idade_cat==1
mi xeq 0: svy: prop uso_serviço if SES_5==2 & idade_cat==1
mi xeq 0: svy: prop uso_serviço if SES_5==3 & idade_cat==1
mi xeq 0: svy: prop uso_serviço if SES_5==4 & idade_cat==1
mi xeq 0: svy: prop uso_serviço if SES_5==5 & idade_cat==1

mi xeq 0: svy: prop uso_serviço if SES_5==1 & idade_cat==2
mi xeq 0: svy: prop uso_serviço if SES_5==2 & idade_cat==2
mi xeq 0: svy: prop uso_serviço if SES_5==3 & idade_cat==2
mi xeq 0: svy: prop uso_serviço if SES_5==4 & idade_cat==2
mi xeq 0: svy: prop uso_serviço if SES_5==5 & idade_cat==2

mi xeq 0: svy: prop uso_serviço if SES_5==1 & idade_cat==3
mi xeq 0: svy: prop uso_serviço if SES_5==2 & idade_cat==3
mi xeq 0: svy: prop uso_serviço if SES_5==3 & idade_cat==3
mi xeq 0: svy: prop uso_serviço if SES_5==4 & idade_cat==3
mi xeq 0: svy: prop uso_serviço if SES_5==5 & idade_cat==3



******************************************************
* Comparação das desigualdades entre anos - PeNSE
* Desfecho: uso de serviço odontológico nos últimos 12 meses
* Delta = estimativa do ano mais recente - estimativa do ano anterior
* Teste de Wald assumindo amostras independentes
******************************************************
capture program drop comp_anos
program comp_anos
    args rotulo b1 se1 b2 se2 fmt
    local delta = `b2' - `b1'
    local sed   = sqrt(`se1'^2 + `se2'^2)
    local low   = `delta' - invnormal(0.975)*`sed'
    local high  = `delta' + invnormal(0.975)*`sed'
    local z     = `delta'/`sed'
    local p     = 2*normal(-abs(`z'))
    if `p' < 0.001 {
        local ptxt "< 0.001"
    }
    else {
        local ptxt = "= " + string(`p', "%5.3f")
    }
    display "`rotulo'"
    display "   Delta = " `fmt' `delta' "   IC95% = (" `fmt' `low' ", " `fmt' `high' ")   p " "`ptxt'"
end

* Argumentos: rótulo  coef_ano1  EP_ano1  coef_ano2  EP_ano2  formato

******************************************************
* SII (pontos percentuais)
******************************************************
* ---------- 2015 vs 2019 ----------
comp_anos "SII <13 anos      2015-2019" 29.9 2.81151 29.6 2.05048 %6.1f
comp_anos "SII 13-15 anos    2015-2019" 29.8 2.47932 28.7 1.07813 %6.1f
comp_anos "SII 16-17 anos    2015-2019" 20.4 3.17903 24.1 1.41916 %6.1f
comp_anos "SII >=18 anos     2015-2019" 15.7 6.74465 12.8 3.28437 %6.1f

* ---------- 2015 vs 2024 ----------
comp_anos "SII <13 anos      2015-2024" 29.9 2.81151 29.2 2.15375 %6.1f
comp_anos "SII 13-15 anos    2015-2024" 29.8 2.47932 30.0 1.12136 %6.1f
comp_anos "SII 16-17 anos    2015-2024" 20.4 3.17903 23.1 1.4653  %6.1f
comp_anos "SII >=18 anos     2015-2024" 15.7 6.74465 7.8  3.73053 %6.1f

* ---------- 2019 vs 2024 ----------
comp_anos "SII <13 anos      2019-2024" 29.6 2.05048 29.2 2.15375 %6.1f
comp_anos "SII 13-15 anos    2019-2024" 28.7 1.07813 30.0 1.12136 %6.1f
comp_anos "SII 16-17 anos    2019-2024" 24.1 1.41916 23.1 1.4653  %6.1f
comp_anos "SII >=18 anos     2019-2024" 12.8 3.28437 7.8  3.73053 %6.1f

******************************************************
* RII (razão; valor nulo = 1)
******************************************************
* ---------- 2015 vs 2019 ----------
comp_anos "RII <13 anos      2015-2019" 1.57 .0742024 1.56 .0532309 %6.2f
comp_anos "RII 13-15 anos    2015-2019" 1.58 .066507  1.56 .0286393 %6.2f
comp_anos "RII 16-17 anos    2015-2019" 1.34 .0638314 1.44 .0330328 %6.2f
comp_anos "RII >=18 anos     2015-2019" 1.26 .1294183 1.22 .065962  %6.2f

* ---------- 2015 vs 2024 ----------
comp_anos "RII <13 anos      2015-2024" 1.57 .0742024 1.59 .0598326 %6.2f
comp_anos "RII 13-15 anos    2015-2024" 1.58 .066507  1.60 .0307463 %6.2f
comp_anos "RII 16-17 anos    2015-2024" 1.34 .0638314 1.43 .0339443 %6.2f
comp_anos "RII >=18 anos     2015-2024" 1.26 .1294183 1.13 .0671989 %6.2f

* ---------- 2019 vs 2024 ----------
comp_anos "RII <13 anos      2019-2024" 1.56 .0532309 1.59 .0598326 %6.2f
comp_anos "RII 13-15 anos    2019-2024" 1.56 .0286393 1.60 .0307463 %6.2f
comp_anos "RII 16-17 anos    2019-2024" 1.44 .0330328 1.43 .0339443 %6.2f
comp_anos "RII >=18 anos     2019-2024" 1.22 .065962  1.13 .0671989 %6.2f



/* ANÁLISE ANTERIOR DOS ANOS - MANUAL
******************************************************
* Comparison of inequality estimates: PeNSE 2015 vs 2024
* Outcome: Use of dental services in the last 12 months
* Delta = Estimate_2024 - Estimate_2015
* Wald test assuming independent samples
******************************************************

******************************************************
* SII - Slope Index of Inequality
******************************************************

*Age <13 years
local beta2015 = 29.8
local se2015   = 2.81151
local beta2024 = 29.2
local se2024   = 2.21713

local delta = `beta2024' - `beta2015'
local sed = sqrt(`se2015'^2 + `se2024'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "SII - <13 years"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "

*Age 13 to 15 years
local beta2015 = 30.0
local se2015   = 2.47932
local beta2024 = 29.8
local se2024   = 1.14717

local delta = `beta2024' - `beta2015'
local sed = sqrt(`se2015'^2 + `se2024'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "SII - 13 to 15 years"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


*Age 16 to 17 years
local beta2015 = 20.4
local se2015   = 3.17903
local beta2024 = 23.2
local se2024   = 1.48207

local delta = `beta2024' - `beta2015'
local sed = sqrt(`se2015'^2 + `se2024'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "SII - 16 to 17 years"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


*Age >=18 years
local beta2015 = 15.7
local se2015   = 6.74465
local beta2024 = 7.8
local se2024   = 3.74689

local delta = `beta2024' - `beta2015'
local sed = sqrt(`se2015'^2 + `se2024'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "SII - >=18 years"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


********************************************************************************
* CIX - Concentration Index of Inequalities
********************************************************************************

*Age <13 years
local beta2015 = 23.9
local se2015   = 2.21526
local beta2024 = 21.3
local se2024   = 1.59282

local delta = `beta2024' - `beta2015'
local sed = sqrt(`se2015'^2 + `se2024'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "CIX - <13 years"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


*Age 13 to 15 years
local beta2015 = 23.9
local se2015   = 1.90066
local beta2024 = 21.6
local se2024   = 0.84605

local delta = `beta2024' - `beta2015'
local sed = sqrt(`se2015'^2 + `se2024'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "CIX - 13 to 15 years"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


*Age 16 to 17 years
local beta2015 = 17.1
local se2015   = 2.61333
local beta2024 = 16.1
local se2024   = 1.09481

local delta = `beta2024' - `beta2015'
local sed = sqrt(`se2015'^2 + `se2024'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "CIX - 16 to 17 years"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


*Age >=18 years
local beta2015 = 13.3
local se2015   = 5.29668
local beta2024 = 6.5
local se2024   = 2.51484

local delta = `beta2024' - `beta2015'
local sed = sqrt(`se2015'^2 + `se2024'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "CIX - >=18 years"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


******************************************************
* Comparison of inequality estimates: PeNSE 2015 vs 2019
* Outcome: Use of dental services in the last 12 months
* Delta = Estimate_2019 - Estimate_2015
* Wald test assuming independent samples
******************************************************

******************************************************
* SII - Slope Index of Inequality
******************************************************

*Age <13 years
local beta2015 = 29.8
local se2015   = 2.81151
local beta2019 = 29.6
local se2019   = 2.09194

local delta = `beta2019' - `beta2015'
local sed = sqrt(`se2015'^2 + `se2019'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "SII - <13 years - 2015-2019"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


*Age 13 to 15 years
local beta2015 = 30.0
local se2015   = 2.47932
local beta2019 = 28.7
local se2019   = 1.09892

local delta = `beta2019' - `beta2015'
local sed = sqrt(`se2015'^2 + `se2019'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "SII - 13 to 15 years - 2015-2019"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


*Age 16 to 17 years
local beta2015 = 20.4
local se2015   = 3.17903
local beta2019 = 24.2
local se2019   = 1.43910

local delta = `beta2019' - `beta2015'
local sed = sqrt(`se2015'^2 + `se2019'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "SII - 16 to 17 years - 2015-2019"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


*Age >=18 years
local beta2015 = 15.7
local se2015   = 6.74465
local beta2019 = 12.8
local se2019   = 3.34001

local delta = `beta2019' - `beta2015'
local sed = sqrt(`se2015'^2 + `se2019'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "SII - >=18 years - 2015-2019"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


********************************************************************************
* CIX - Concentration Index of Inequalities
********************************************************************************

*Age <13 years
local beta2015 = 23.9
local se2015   = 2.21526
local beta2019 = 23.3
local se2019   = 1.59712

local delta = `beta2019' - `beta2015'
local sed = sqrt(`se2015'^2 + `se2019'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "CIX - <13 years - 2015-2019"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


*Age 13 to 15 years
local beta2015 = 23.9
local se2015   = 1.90066
local beta2019 = 21.8
local se2019   = 0.80387

local delta = `beta2019' - `beta2015'
local sed = sqrt(`se2015'^2 + `se2019'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "CIX - 13 to 15 years - 2015-2019"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


*Age 16 to 17 years
local beta2015 = 17.1
local se2015   = 2.61333
local beta2019 = 18.1
local se2019   = 1.06700

local delta = `beta2019' - `beta2015'
local sed = sqrt(`se2015'^2 + `se2019'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "CIX - 16 to 17 years - 2015-2019"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


*Age >=18 years
local beta2015 = 13.3
local se2015   = 5.29668
local beta2019 = 7.2
local se2019   = 2.17118

local delta = `beta2019' - `beta2015'
local sed = sqrt(`se2015'^2 + `se2019'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "CIX - >=18 years - 2015-2019"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "



******************************************************
* Comparison of inequality estimates: PeNSE 2019 vs 2024
* Outcome: Use of dental services in the last 12 months
* Delta = Estimate_2024 - Estimate_2019
* Wald test assuming independent samples
******************************************************

******************************************************
* SII - Slope Index of Inequality
******************************************************

*Age <13 years
local beta2019 = 29.6
local se2019   = 2.09194
local beta2024 = 29.2
local se2024   = 2.21713

local delta = `beta2024' - `beta2019'
local sed = sqrt(`se2019'^2 + `se2024'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "SII - <13 years - 2019-2024"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


*Age 13 to 15 years
local beta2019 = 28.7
local se2019   = 1.09892
local beta2024 = 29.8
local se2024   = 1.14717

local delta = `beta2024' - `beta2019'
local sed = sqrt(`se2019'^2 + `se2024'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "SII - 13 to 15 years - 2019-2024"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


*Age 16 to 17 years
local beta2019 = 24.2
local se2019   = 1.43910
local beta2024 = 23.2
local se2024   = 1.48207

local delta = `beta2024' - `beta2019'
local sed = sqrt(`se2019'^2 + `se2024'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "SII - 16 to 17 years - 2019-2024"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


*Age >=18 years
local beta2019 = 12.8
local se2019   = 3.34001
local beta2024 = 7.8
local se2024   = 3.74689

local delta = `beta2024' - `beta2019'
local sed = sqrt(`se2019'^2 + `se2024'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "SII - >=18 years - 2019-2024"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


********************************************************************************
* CIX - Concentration Index of Inequalities
********************************************************************************

*Age <13 years
local beta2019 = 23.3
local se2019   = 1.59712
local beta2024 = 21.3
local se2024   = 1.59282

local delta = `beta2024' - `beta2019'
local sed = sqrt(`se2019'^2 + `se2024'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "CIX - <13 years - 2019-2024"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


*Age 13 to 15 years
local beta2019 = 21.8
local se2019   = 0.80387
local beta2024 = 21.6
local se2024   = 0.84605

local delta = `beta2024' - `beta2019'
local sed = sqrt(`se2019'^2 + `se2024'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "CIX - 13 to 15 years - 2019-2024"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


*Age 16 to 17 years
local beta2019 = 18.1
local se2019   = 1.06700
local beta2024 = 16.1
local se2024   = 1.09481

local delta = `beta2024' - `beta2019'
local sed = sqrt(`se2019'^2 + `se2024'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "CIX - 16 to 17 years - 2019-2024"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "


*Age >=18 years
local beta2019 = 7.2
local se2019   = 2.17118
local beta2024 = 6.5
local se2024   = 2.51484

local delta = `beta2024' - `beta2019'
local sed = sqrt(`se2019'^2 + `se2024'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "*****************"
display "CIX - >=18 years - 2019-2024"
display "Delta = " %6.1f `delta'
display "95% CI = (" %6.1f `low' ", " %6.1f `high' ")"
display "p = " %6.3f `p'
display " "

*******************************************************************************/


********************************************************************************
* Análise de Iniquidade - RAÇA X IDADE
********************************************************************************

*-------------------------------- SII ---------------------------------
* <13 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==0 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==1 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==2 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==3 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==4 [w=peso], nograph

* 13 a 15 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==0 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==1 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==2 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==3 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==4 [w=peso], nograph

* 16 a 17 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==0 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==1 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==2 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==3 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==4 [w=peso], nograph

* >=18 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==0 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==1 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==2 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==3 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==4 [w=peso], nograph


*-------------------------------- RII ---------------------------------
* <13 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==0 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==1 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==2 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==3 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==4 [w=peso], nograph rii
rii_p

* 13 a 15 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==0 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==1 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==2 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==3 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==4 [w=peso], nograph rii
rii_p

* 16 a 17 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==0 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==1 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==2 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==3 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==4 [w=peso], nograph rii
rii_p

* >=18 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==0 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==1 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==2 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==3 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==4 [w=peso], nograph rii
rii_p


********************************************************************************
* Análise de Iniquidade - SEXO X IDADE
********************************************************************************

*-------------------------------- SII ---------------------------------
* <13 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & sexo==0 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & sexo==1 [w=peso], nograph

* 13 a 15 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & sexo==0 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & sexo==1 [w=peso], nograph

* 16 a 17 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & sexo==0 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & sexo==1 [w=peso], nograph

* >=18 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & sexo==0 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & sexo==1 [w=peso], nograph


*-------------------------------- RII ---------------------------------
* <13 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & sexo==0 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & sexo==1 [w=peso], nograph rii
rii_p

* 13 a 15 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & sexo==0 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & sexo==1 [w=peso], nograph rii
rii_p

* 16 a 17 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & sexo==0 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & sexo==1 [w=peso], nograph rii
rii_p

* >=18 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & sexo==0 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & sexo==1 [w=peso], nograph rii
rii_p



********************************************************************************
********************************************************************************
* Rodando RIDIT
********************************************************************************
********************************************************************************

********************************************************************************
* 1) RIDIT PONDERADO do SES_5 - AMOSTRA TOTAL (0 = mais pobre, 1 = mais rico)
********************************************************************************
mi xeq: egen tot_peso_tot = total(peso)
mi xeq: egen peso_SES_tot = total(peso), by(SES_5)
mi xeq: cumul SES_5 [aw=peso], gen(F_SES_tot) equal
mi xeq: gen rid_SES_tot = F_SES_tot - (peso_SES_tot/tot_peso_tot)/2

* Conferir (deve ir de ~0.1 a ~0.9)
mi xeq 1: bysort SES_5: sum rid_SES_tot

********************************************************************************
* 2) SII
********************************************************************************
* Base para comparar
mi estimate, cmdok: siilogit SES_5 uso_serviço [w=peso], nograph

* Sem interação (para comparar com o siilogit)
mi estimate, cmdok esampvaryok: regress uso_serviço rid_SES_tot [pw=peso]

* Análise Final Ajustado por Sexo e Idade
mi estimate, cmdok esampvaryok: regress uso_serviço c.rid_SES_tot##i.raça i.idade_cat i.sexo i.regiao [pw=peso]
mi test 1.raça#c.rid_SES_tot 2.raça#c.rid_SES_tot 3.raça#c.rid_SES_tot 4.raça#c.rid_SES_tot

mi estimate (SII_branca:   _b[rid_SES_tot]) ///
            (SII_preta:    _b[rid_SES_tot] + _b[1.raça#c.rid_SES_tot]) ///
            (SII_amarela:  _b[rid_SES_tot] + _b[2.raça#c.rid_SES_tot]) ///
            (SII_parda:    _b[rid_SES_tot] + _b[3.raça#c.rid_SES_tot]) ///
            (SII_indigena: _b[rid_SES_tot] + _b[4.raça#c.rid_SES_tot]), ///
    cmdok esampvaryok: regress uso_serviço c.rid_SES_tot##i.raça i.idade_cat i.sexo i.regiao [pw=peso]



/********************************************************************************
* 3) CIX (corrigido)
********************************************************************************
* Desfecho multiplicado por 8 x variância do ridit (em cada banco imputado)
mi xeq: summarize rid_SES_tot [aw=peso2] ; gen y_cix_tot = uso_serviço * 8 * r(Var)

* Base para comparar
mi estimate, cmdok: cixr SES_5 uso_serviço [w=peso2], nograph corrected

* O coeficiente do rid_SES_tot já é o CIX
mi estimate, cmdok esampvaryok: regress y_cix_tot rid_SES_tot [pw=peso2]

* Com interação por raça
mi estimate, cmdok esampvaryok: regress y_cix_tot c.rid_SES_tot##i.raça [pw=peso2]
mi test 1.raça#c.rid_SES_tot 2.raça#c.rid_SES_tot 3.raça#c.rid_SES_tot 4.raça#c.rid_SES_tot

* Análise Final Ajustado por Sexo e Idade
mi estimate, cmdok esampvaryok: regress y_cix_tot c.rid_SES_tot##i.raça i.idade_cat i.sexo [pw=peso2]
mi test 1.raça#c.rid_SES_tot 2.raça#c.rid_SES_tot 3.raça#c.rid_SES_tot 4.raça#c.rid_SES_tot

mi estimate (CIX_branca:   _b[rid_SES_tot]) ///
            (CIX_preta:    _b[rid_SES_tot] + _b[1.raça#c.rid_SES_tot]) ///
            (CIX_amarela:  _b[rid_SES_tot] + _b[2.raça#c.rid_SES_tot]) ///
            (CIX_parda:    _b[rid_SES_tot] + _b[3.raça#c.rid_SES_tot]) ///
            (CIX_indigena: _b[rid_SES_tot] + _b[4.raça#c.rid_SES_tot]), ///
    cmdok esampvaryok: regress y_cix_tot c.rid_SES_tot##i.raça i.idade_cat i.sexo [pw=peso2]


*Socioeconomic position (SES) was measured in quintiles and converted into a weighted ridit score, ranging from 0 (poorest) to 1 (richest), using the sampling weights. The absolute inequality in service use was estimated with the Slope Index of Inequality (SII), and the relative concentration of service use with the corrected Concentration Index (CIX, Erreygers). The SII was obtained from a linear regression of service use on the ridit score, and represents the absolute difference in the probability of service use between the richest and the poorest. The corrected CIX was obtained as 8 × the covariance between the outcome and the ridit score, estimated by regressing the rescaled outcome on the ridit score. To test whether inequality differed by race/ethnicity, we included an interaction between the ridit score and race/ethnicity. Models were adjusted for age group and sex, and used sampling weights and robust standard errors. Missing data were handled by multiple imputation (40 imputed datasets), with estimates combined by Rubin's rules. The overall interaction was tested with a multiple-imputation Wald test, and the race-specific SII (and CIX) were obtained as linear combinations of the main and interaction coefficients.
	
*/	
	
	
********************************************************************************
* 3) RII (Poisson, ligação log, variância robusta)
********************************************************************************
/*
NOTAS PARA LEMBRAR DEPOIS — POR QUE PRECISA EXPONENCIAR

1) O modelo é: ln(prevalência de uso) = a + b * ridit
   - topo da SEP (ridit = 1): prevalência = exp(a + b)
   - base da SEP (ridit = 0): prevalência = exp(a)
   - RII = topo / base = exp(b)
   -> O coeficiente do ridit é o ln(RII). Para ter o RII, use exp(coeficiente).

2) Sem a opção "eform", o Stata mostra a escala LOG (coluna "Coefficient").
   Exemplo (2024): coef = .488227 ; IC .4409 a .5355
   -> RII = exp(.488227) = 1,63 ; IC = exp(.4409) a exp(.5355) = 1,55 a 1,71
   Com "eform", a coluna vira "exp(b)" e já mostra o RII. NÃO há linha
   chamada "RII" na saída: a linha rid_SES_tot (com eform) É o RII.

3) O que exponenciar e o que NÃO exponenciar:
   - Exponenciar: o coeficiente e os DOIS limites do IC 95%.
   - NÃO exponenciar o erro-padrão (é do ln(RII); não vai para a tabela).
   - O p-valor pode ser usado como está: testar ln(RII) = 0 é o mesmo
     que testar RII = 1.
   - O IC do RII é assimétrico (calculado na escala log). Isso é esperado.

4) Interpretação:
   - RII: valor nulo = 1 (e não 0, como no SII). Significativo se o
     IC 95% NÃO incluir 1. RII > 1 = mais uso entre os de SEP mais alta.
     Ex.: RII = 1,63 -> prevalência no topo da SEP é 1,63 vez a da base (63% maior).
   - É razão de PREVALÊNCIAS (Poisson log), não odds ratio.
   - Sem "×100": o RII é reportado como razão (ex.: 1,63), não em p.p.

5) No modelo COM interação (c.rid_SES_tot##i.raça):
   - Linha rid_SES_tot = RII só dos BRANCOS (categoria de referência),
     não o RII geral.
   - Linhas raça#c.rid_SES_tot = RAZÃO DE RII (grupo / Branca).
     Nulo = 1. Razão < 1 com IC abaixo de 1 = gradiente relativo menor no
     grupo = "diminished returns" na escala relativa.
   - Linhas raça (sem #) = diferença entre grupos no ridit = 0 (mais pobres);
     não fazem parte da resposta ao revisor.
   - RII de cada grupo = exp(_b[rid_SES_tot] + _b[k.raça#c.rid_SES_tot])
     -> por isso os lincom abaixo usam "eform".

6) ATENÇÃO ao siilogit (opção rii): o p-valor que ele imprime testa RII = 0,
   não RII = 1, e o IC é combinado na escala linear (simétrico). Não usar
   esses p/IC. O RII sem interação daqui pode diferir um pouco do siilogit
   (logit vs Poisson), e isso é normal.

7) [pw=peso] não considera estratos e conglomerados (svy). Usar o mesmo
   método no SII e no RII, para os ICs serem comparáveis.
*/

* Sem interação (para comparar com siilogit, rii)
mi estimate, cmdok: siilogit SES_5 uso_serviço [w=peso], nograph rii
mi estimate, eform cmdok esampvaryok: poisson uso_serviço rid_SES_tot [pw=peso]

* Análise Final Ajustada por Sexo e Idade
* (com eform: linha rid_SES_tot = RII Branca; linhas raça#c.rid = razão de RII vs Branca)
mi estimate, eform post cmdok esampvaryok: ///
    poisson uso_serviço c.rid_SES_tot##i.raça i.idade_cat i.sexo i.regiao [pw=peso]

* Teste global da interação (H0: todas as razões de RII vs Branca = 1)
* Se der erro após o "post", rodar o modelo de novo sem "post" antes deste teste.
mi test 1.raça#c.rid_SES_tot 2.raça#c.rid_SES_tot 3.raça#c.rid_SES_tot 4.raça#c.rid_SES_tot

* RII específico de cada grupo (eform = já exponenciado; IC na escala log)
lincom _b[rid_SES_tot], eform                                  // Branca
lincom _b[rid_SES_tot] + _b[1.raça#c.rid_SES_tot], eform       // Preta
lincom _b[rid_SES_tot] + _b[2.raça#c.rid_SES_tot], eform       // Amarela
lincom _b[rid_SES_tot] + _b[3.raça#c.rid_SES_tot], eform       // Parda
lincom _b[rid_SES_tot] + _b[4.raça#c.rid_SES_tot], eform       // Indígena

* Razão de RII vs Branca (equivale à "diferença de SII vs White")
* (mesmos valores das linhas raça#c.rid_SES_tot da tabela com eform)
lincom _b[1.raça#c.rid_SES_tot], eform                         // Preta / Branca
lincom _b[2.raça#c.rid_SES_tot], eform                         // Amarela / Branca
lincom _b[3.raça#c.rid_SES_tot], eform                         // Parda / Branca
lincom _b[4.raça#c.rid_SES_tot], eform                         // Indígena / Branca

********************************************************************************
********************************************************************************
********************************************************************************



********************************************************************************
* Ajustes após peer review
********************************************************************************

********************************************************************************
* SES SEM ESCOLARIDADE
********************************************************************************
mi xeq 0: gsem (empregada_domestica <- SES_2, logit) (n_banheiro <- SES_2) (tipo_escola <- SES_2, logit) (carro <- SES_2, logit) (computador <- SES_2, logit) (internet <- SES_2, logit) (celular <- SES_2, logit), latent(SES_2) ; matrix b0 = e(b)

mi xeq: gsem (empregada_domestica <- SES_2, logit) (n_banheiro <- SES_2) (tipo_escola <- SES_2, logit) (carro <- SES_2, logit) (computador <- SES_2, logit) (internet <- SES_2, logit) (celular <- SES_2, logit), latent(SES_2) from(b0) nolog ; predict fator_ses_2, latent(SES_2) ; xtile SES_5_2 = fator_ses_2, nq(5)

* Conferir: as médias devem diferir entre m=1, 2 e 3
mi xeq 1 2 3: summarize fator_ses_2 if miss_SES==1



*----------------------- índices de desigualdade ------------------------------
* SII
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==0 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==1 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==2 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==3 [w=peso], nograph


*RII (Ponto de nulidade é 1 e não zero aqui)
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==0 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==1 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==2 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==3 [w=peso], nograph rii
rii_p



********************************************************************************
* SOMENTE ESCOLARIDADE
********************************************************************************

*----------------------- índices de desigualdade ------------------------------
* SII
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==0 [w=peso], nograph
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==1 [w=peso], nograph
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==2 [w=peso], nograph
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==3 [w=peso], nograph


*RII (Ponto de nulidade é 1 e não zero aqui)
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==0 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==1 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==2 [w=peso], nograph rii
rii_p
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==3 [w=peso], nograph rii
rii_p



********************************************************************************
********************************************************************************
* Análises de sensibildiade de raça
********************************************************************************
********************************************************************************

*-------------------------------------------------------------------------------
*  ===== 2024: probabilidades ajustadas por raça x quintil =====
*-------------------------------------------------------------------------------
* 0) Valor médio do ridit em cada quintil (ponderado), para usar nos pontos 
mi estimate, cmdok esampvaryok: mean rid_SES_tot [pw=peso], over(SES_5)

* 1) Modelo principal
mi estimate, cmdok esampvaryok: ///
    regress uso_serviço c.rid_SES_tot##i.raça i.idade_cat i.sexo i.regiao [pw=peso]

* 2) Probabilidade prevista por raça nos 5 quintis
mimrgns raça, at(rid_SES_tot=(0.1559 0.4661 0.7328 0.8921 0.9695)) predict(xb) cmdmargins

* 3) Gráfico (eixo x rotulado como quintil)
marginsplot, xdimension(rid_SES_tot) ///
    title("PeNSE 2024") ///
    ytitle("Adjusted probability of dental service use") ///
    xtitle("Socioeconomic position (quintiles)") ///
    xlabel(0.1559 "Q1" 0.4661 "Q2" 0.7328 "Q3" 0.8921 "Q4" 0.9695 "Q5") ///
    legend(rows(1)) name(g2024_main, replace)

* 4) Números para a tabela
matrix list r(table)


*-------------------------------------------------------------------------------
*  ===== Limitado aos 13-17 anos =====
*-------------------------------------------------------------------------------
* 0) Filtro: 13 a 17 anos
capture drop idade_cat_agrupado
capture label drop idade_cat_agrupado

mi xeq: gen byte idade_cat_agrupado = .
mi xeq: replace idade_cat_agrupado = 0 if idade_cat == 0
mi xeq: replace idade_cat_agrupado = 1 if inlist(idade_cat, 1, 2)
mi xeq: replace idade_cat_agrupado = 2 if idade_cat == 3

label define idade_cat_agrupado 0 "<13" 1 "13 a 17" 2 ">=18"
label values idade_cat_agrupado idade_cat_agrupado

* Conferir
mi xeq 1: tab idade_cat_agrupado
mi xeq 1: tab idade_cat idade_cat_agrupado

* 1) Quintis e ridit dentro de 13–17 anos
foreach v in SES_5_idade tot_peso_idade peso_SES_idade F_SES_idade rid_SES_idade {
    capture drop `v'
}

mi xeq: xtile SES_5_idade = fator_ses if idade_cat_agrupado==1, nq(5)
mi xeq: egen tot_peso_idade = total(peso) if idade_cat_agrupado==1
mi xeq: egen peso_SES_idade = total(peso) if idade_cat_agrupado==1, by(SES_5_idade)
mi xeq: cumul SES_5_idade [aw=peso] if idade_cat_agrupado==1, gen(F_SES_idade) equal
mi xeq: gen rid_SES_idade = F_SES_idade - (peso_SES_idade/tot_peso_idade)/2

* Conferir e guardar as médias por quintil (pontos do ridit)
mi xeq 1: bysort SES_5_idade: sum rid_SES_idade if idade_cat_agrupado==1
mi estimate, cmdok esampvaryok: mean rid_SES_idade [pw=peso] if idade_cat_agrupado==1, over(SES_5_idade)


* 2) SII/RII 
*Comparar com o siilogit
mi estimate, cmdok: siilogit SES_5_idade uso_serviço if idade_cat_agrupado==1 [w=peso], nograph
mi estimate, cmdok: siilogit SES_5_idade uso_serviço if idade_cat_agrupado==1 [w=peso], nograph rii

mi estimate, cmdok esampvaryok: regress uso_serviço rid_SES_idade if idade_cat_agrupado==1 [pw=peso]
mi estimate, eform cmdok esampvaryok: poisson uso_serviço rid_SES_idade if idade_cat_agrupado==1 [pw=peso]


*Rodar
mi estimate, cmdok esampvaryok: ///
    regress uso_serviço c.rid_SES_idade##i.raça i.idade_cat i.sexo i.regiao if idade_cat_agrupado==1 [pw=peso]
mi test 1.raça#c.rid_SES_idade 2.raça#c.rid_SES_idade 3.raça#c.rid_SES_idade 4.raça#c.rid_SES_idade

mi estimate (SII_branca:   _b[rid_SES_idade]) ///
            (SII_preta:    _b[rid_SES_idade] + _b[1.raça#c.rid_SES_idade]) ///
            (SII_amarela:  _b[rid_SES_idade] + _b[2.raça#c.rid_SES_idade]) ///
            (SII_parda:    _b[rid_SES_idade] + _b[3.raça#c.rid_SES_idade]) ///
            (SII_indigena: _b[rid_SES_idade] + _b[4.raça#c.rid_SES_idade]), ///
    cmdok esampvaryok: regress uso_serviço c.rid_SES_idade##i.raça i.idade_cat i.sexo i.regiao if idade_cat_agrupado==1 [pw=peso]

mi estimate, eform post cmdok esampvaryok: ///
    poisson uso_serviço c.rid_SES_idade##i.raça i.idade_cat i.sexo i.regiao if idade_cat_agrupado==1 [pw=peso]

mi test 1.raça#c.rid_SES_idade 2.raça#c.rid_SES_idade 3.raça#c.rid_SES_idade 4.raça#c.rid_SES_idade

lincom _b[rid_SES_idade], eform                                   // Branca
lincom _b[rid_SES_idade] + _b[1.raça#c.rid_SES_idade], eform      // Preta
lincom _b[rid_SES_idade] + _b[2.raça#c.rid_SES_idade], eform      // Amarela
lincom _b[rid_SES_idade] + _b[3.raça#c.rid_SES_idade], eform      // Parda
lincom _b[rid_SES_idade] + _b[4.raça#c.rid_SES_idade], eform      // Indígena

lincom _b[1.raça#c.rid_SES_idade], eform                          // Preta / Branca
lincom _b[2.raça#c.rid_SES_idade], eform                          // Amarela / Branca
lincom _b[3.raça#c.rid_SES_idade], eform                          // Parda / Branca
lincom _b[4.raça#c.rid_SES_idade], eform                          // Indígena / Branca


********************************************************************************
* CASOS OBSERVADOS (banco 0, sem imputação) - mesma lógica do siilogit
********************************************************************************

* 1) Amostra do siilogit: SES_5, desfecho e peso observados
capture drop amostra_obs
mi xeq 0: gen byte amostra_obs = !missing(SES_5, uso_serviço, peso)
mi xeq 0: tab amostra_obs

* 2) Ridit ponderado só nessa amostra
foreach v in tot_peso_obs peso_SES_obs F_SES_obs rid_SES_obs {
    capture drop `v'
}
mi xeq 0: egen tot_peso_obs = total(peso) if amostra_obs==1
mi xeq 0: egen peso_SES_obs = total(peso) if amostra_obs==1, by(SES_5)
mi xeq 0: cumul SES_5 [aw=peso] if amostra_obs==1, gen(F_SES_obs) equal
mi xeq 0: gen rid_SES_obs = F_SES_obs - (peso_SES_obs/tot_peso_obs)/2

* 3) Conferência contra o siilogit (amostra total, todas as idades)
mi xeq 0: siilogit SES_5 uso_serviço [w=peso], nograph
mi xeq 0: siilogit SES_5 uso_serviço [w=peso], nograph rii
mi xeq 0: regress uso_serviço rid_SES_obs [pw=peso]
mi xeq 0: poisson uso_serviço rid_SES_obs [pw=peso], irr

* 4) Interação por raça: SII
mi xeq 0: regress uso_serviço c.rid_SES_obs##i.raça i.idade_cat i.sexo i.regiao [pw=peso]
test 1.raça#c.rid_SES_obs 2.raça#c.rid_SES_obs 3.raça#c.rid_SES_obs 4.raça#c.rid_SES_obs

lincom _b[rid_SES_obs]                                   // SII Branca
lincom _b[rid_SES_obs] + _b[1.raça#c.rid_SES_obs]        // SII Preta
lincom _b[rid_SES_obs] + _b[2.raça#c.rid_SES_obs]        // SII Amarela
lincom _b[rid_SES_obs] + _b[3.raça#c.rid_SES_obs]        // SII Parda
lincom _b[rid_SES_obs] + _b[4.raça#c.rid_SES_obs]        // SII Indígena

* 5) Interação por raça: RII
mi xeq 0: poisson uso_serviço c.rid_SES_obs##i.raça i.idade_cat i.sexo i.regiao [pw=peso]
test 1.raça#c.rid_SES_obs 2.raça#c.rid_SES_obs 3.raça#c.rid_SES_obs 4.raça#c.rid_SES_obs

lincom _b[rid_SES_obs], eform                                // RII Branca
lincom _b[rid_SES_obs] + _b[1.raça#c.rid_SES_obs], eform     // RII Preta
lincom _b[rid_SES_obs] + _b[2.raça#c.rid_SES_obs], eform     // RII Amarela
lincom _b[rid_SES_obs] + _b[3.raça#c.rid_SES_obs], eform     // RII Parda
lincom _b[rid_SES_obs] + _b[4.raça#c.rid_SES_obs], eform     // RII Indígena

lincom _b[1.raça#c.rid_SES_obs], eform                       // Preta / Branca
lincom _b[2.raça#c.rid_SES_obs], eform                       // Amarela / Branca
lincom _b[3.raça#c.rid_SES_obs], eform                       // Parda / Branca
lincom _b[4.raça#c.rid_SES_obs], eform                       // Indígena / Branca


********************************************************************************
* Realizar as análises de sensibilidade - MAIOR
********************************************************************************
* ===== Criar SES_5_maior2 =====
capture drop SES_5_maior2
mi passive: generate SES_5_maior2 = SES_5

* Aumenta 1 só nos casos imputados, nos bancos 1-40
mi xeq 1/40: replace SES_5_maior2 = SES_5_maior2 + 1 if (miss_SES==1)

* Limita ao máximo da escala (sem transformar faltante em 5)
mi passive: replace SES_5_maior2 = 5 if SES_5_maior2 > 5 & SES_5_maior2 < .

mi xeq 1: tab SES_5 SES_5_maior2

* ===== Ridit a partir de SES_5_maior2 =====
foreach v in tot_peso_maior2 peso_SES_maior2 F_SES_maior2 rid_SES_maior2 {
    capture drop `v'
}
mi xeq: egen tot_peso_maior2 = total(peso)
mi xeq: egen peso_SES_maior2 = total(peso), by(SES_5_maior2)
mi xeq: cumul SES_5_maior2 [aw=peso], gen(F_SES_maior2) equal
mi xeq: gen rid_SES_maior2 = F_SES_maior2 - (peso_SES_maior2/tot_peso_maior2)/2

mi xeq 1: bysort SES_5_maior2: sum rid_SES_maior2

*Comparar
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==0 [w=peso], nograph
mi estimate, esampvaryok: regress uso_serviço rid_SES_maior2 if idade_cat==0 [pw=peso]

* ===== SII por raça =====
mi estimate, cmdok esampvaryok: ///
    regress uso_serviço c.rid_SES_maior2##i.raça i.idade_cat i.sexo i.regiao [pw=peso]
mi test 1.raça#c.rid_SES_maior2 2.raça#c.rid_SES_maior2 3.raça#c.rid_SES_maior2 4.raça#c.rid_SES_maior2

mi estimate (SII_branca:   _b[rid_SES_maior2]) ///
            (SII_preta:    _b[rid_SES_maior2] + _b[1.raça#c.rid_SES_maior2]) ///
            (SII_amarela:  _b[rid_SES_maior2] + _b[2.raça#c.rid_SES_maior2]) ///
            (SII_parda:    _b[rid_SES_maior2] + _b[3.raça#c.rid_SES_maior2]) ///
            (SII_indigena: _b[rid_SES_maior2] + _b[4.raça#c.rid_SES_maior2]), ///
    cmdok esampvaryok: regress uso_serviço c.rid_SES_maior2##i.raça i.idade_cat i.sexo i.regiao [pw=peso]

* ===== RII por raça =====
mi estimate, eform post cmdok esampvaryok: ///
    poisson uso_serviço c.rid_SES_maior2##i.raça i.idade_cat i.sexo i.regiao [pw=peso]
mi test 1.raça#c.rid_SES_maior2 2.raça#c.rid_SES_maior2 3.raça#c.rid_SES_maior2 4.raça#c.rid_SES_maior2

lincom _b[rid_SES_maior2], eform                                    // Branca
lincom _b[rid_SES_maior2] + _b[1.raça#c.rid_SES_maior2], eform      // Preta
lincom _b[rid_SES_maior2] + _b[2.raça#c.rid_SES_maior2], eform      // Amarela
lincom _b[rid_SES_maior2] + _b[3.raça#c.rid_SES_maior2], eform      // Parda
lincom _b[rid_SES_maior2] + _b[4.raça#c.rid_SES_maior2], eform      // Indígena

lincom _b[1.raça#c.rid_SES_maior2], eform                           // Preta / Branca
lincom _b[2.raça#c.rid_SES_maior2], eform                           // Amarela / Branca
lincom _b[3.raça#c.rid_SES_maior2], eform                           // Parda / Branca
lincom _b[4.raça#c.rid_SES_maior2], eform                           // Indígena / Branca


********************************************************************************
* Realizar as análises de sensibilidade - MENOR
********************************************************************************
* ===== Criar SES_5_menor2 =====
capture drop SES_5_menor2
mi passive: generate SES_5_menor2 = SES_5

* Diminui 1 só nos casos imputados, nos bancos 1-40
mi xeq 1/40: replace SES_5_menor2 = SES_5_menor2 - 1 if (miss_SES==1)

* Limita ao mínimo da escala
mi passive: replace SES_5_menor2 = 1 if SES_5_menor2 < 1

mi xeq 1: tab SES_5 SES_5_menor2

* ===== Ridit a partir de SES_5_menor2 =====
foreach v in tot_peso_menor2 peso_SES_menor2 F_SES_menor2 rid_SES_menor2 {
    capture drop `v'
}
mi xeq: egen tot_peso_menor2 = total(peso)
mi xeq: egen peso_SES_menor2 = total(peso), by(SES_5_menor2)
mi xeq: cumul SES_5_menor2 [aw=peso], gen(F_SES_menor2) equal
mi xeq: gen rid_SES_menor2 = F_SES_menor2 - (peso_SES_menor2/tot_peso_menor2)/2

mi xeq 1: bysort SES_5_menor2: sum rid_SES_menor2

*Comparar
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==0 [w=peso], nograph
mi estimate, esampvaryok: regress uso_serviço rid_SES_menor2 if idade_cat==0 [pw=peso]


* ===== SII por raça =====
mi estimate, cmdok esampvaryok: ///
    regress uso_serviço c.rid_SES_menor2##i.raça i.idade_cat i.sexo i.regiao [pw=peso]
mi test 1.raça#c.rid_SES_menor2 2.raça#c.rid_SES_menor2 3.raça#c.rid_SES_menor2 4.raça#c.rid_SES_menor2

mi estimate (SII_branca:   _b[rid_SES_menor2]) ///
            (SII_preta:    _b[rid_SES_menor2] + _b[1.raça#c.rid_SES_menor2]) ///
            (SII_amarela:  _b[rid_SES_menor2] + _b[2.raça#c.rid_SES_menor2]) ///
            (SII_parda:    _b[rid_SES_menor2] + _b[3.raça#c.rid_SES_menor2]) ///
            (SII_indigena: _b[rid_SES_menor2] + _b[4.raça#c.rid_SES_menor2]), ///
    cmdok esampvaryok: regress uso_serviço c.rid_SES_menor2##i.raça i.idade_cat i.sexo i.regiao [pw=peso]

* ===== RII por raça =====
mi estimate, eform post cmdok esampvaryok: ///
    poisson uso_serviço c.rid_SES_menor2##i.raça i.idade_cat i.sexo i.regiao [pw=peso]
mi test 1.raça#c.rid_SES_menor2 2.raça#c.rid_SES_menor2 3.raça#c.rid_SES_menor2 4.raça#c.rid_SES_menor2

lincom _b[rid_SES_menor2], eform                                    // Branca
lincom _b[rid_SES_menor2] + _b[1.raça#c.rid_SES_menor2], eform      // Preta
lincom _b[rid_SES_menor2] + _b[2.raça#c.rid_SES_menor2], eform      // Amarela
lincom _b[rid_SES_menor2] + _b[3.raça#c.rid_SES_menor2], eform      // Parda
lincom _b[rid_SES_menor2] + _b[4.raça#c.rid_SES_menor2], eform      // Indígena

lincom _b[1.raça#c.rid_SES_menor2], eform                           // Preta / Branca
lincom _b[2.raça#c.rid_SES_menor2], eform                           // Amarela / Branca
lincom _b[3.raça#c.rid_SES_menor2], eform                           // Parda / Branca
lincom _b[4.raça#c.rid_SES_menor2], eform                           // Indígena / Branca



********************************************************************************
* Measurement invariance of the socioeconomic construct
********************************************************************************
********************************************************************************
* Measurement invariance of the socioeconomic construct (banco 0) - PeNSE 2015
* Grupos: Branca (0), Preta (1), Parda (3)
********************************************************************************
estimates clear
capture constraint drop 1/200

preserve
mi extract 0, clear
keep if inlist(raça,0,1,3)
count    // confira o N do ano

*==============================================================
* 1) CONFIGURAL (sem restrições)
*==============================================================
gsem (empregada_domestica <- SES_inv, logit) (n_banheiro <- SES_inv)       ///
     (tipo_escola <- SES_inv, logit) (escolaridade_mae <- SES_inv, ologit) ///
     (carro <- SES_inv, logit) (computador <- SES_inv, logit)              ///
     (internet <- SES_inv, logit) (celular <- SES_inv, logit),             ///
     latent(SES_inv) group(raça) ginvariant(none) means(SES_inv@0)         ///
     iterate(300) difficult nolog
estimates store configural
matrix bconf = e(b)

*==============================================================
* 2) METRIC (cargas iguais) - restrições 1 a 14
*==============================================================
local k = 1
local ind "n_banheiro tipo_escola escolaridade_mae carro computador internet celular"
foreach v of local ind {
    foreach g in 1 3 {
        constraint define `k' [`v']`g'.raça#c.SES_inv = [`v']0bn.raça#c.SES_inv
        local ++k
    }
}
local n_carga = `k' - 1          // = 14

gsem (empregada_domestica <- SES_inv, logit) (n_banheiro <- SES_inv)       ///
     (tipo_escola <- SES_inv, logit) (escolaridade_mae <- SES_inv, ologit) ///
     (carro <- SES_inv, logit) (computador <- SES_inv, logit)              ///
     (internet <- SES_inv, logit) (celular <- SES_inv, logit),             ///
     latent(SES_inv) group(raça) ginvariant(none) means(SES_inv@0)         ///
     constraints(1/`n_carga') from(bconf, skip) iterate(300) difficult nolog
estimates store metrico
matrix bmet = e(b)

*==============================================================
* 3) SCALAR (cargas + constantes + limiares iguais; médias livres)
*    Mantém 1-14 (cargas) e acrescenta 15-40 e 100
*==============================================================
* Constantes iguais (7 indicadores x 2 grupos = 14) -> 15 a 28
local ind2 "empregada_domestica n_banheiro tipo_escola carro computador internet celular"
foreach v of local ind2 {
    foreach g in 1 3 {
        constraint define `k' [`v']`g'.raça = [`v']0bn.raça
        local ++k
    }
}

* Limiares do ologit iguais (6 cortes x 2 grupos = 12) -> 29 a 40
foreach c in 1 2 3 4 5 6 {
    foreach g in 1 3 {
        constraint define `k' [/escolaridade_mae]`g'.raça#c.cut`c' = [/escolaridade_mae]0bn.raça#c.cut`c'
        local ++k
    }
}
local n_total = `k' - 1          // = 40

* Média latente: 0 só na Branca; livre em Preta e Parda
constraint define 100 [/]mean(SES_inv)#0bn.raça = 0

gsem (empregada_domestica <- SES_inv, logit) (n_banheiro <- SES_inv)       ///
     (tipo_escola <- SES_inv, logit) (escolaridade_mae <- SES_inv, ologit) ///
     (carro <- SES_inv, logit) (computador <- SES_inv, logit)              ///
     (internet <- SES_inv, logit) (celular <- SES_inv, logit),             ///
     latent(SES_inv) group(raça) ginvariant(none)                          ///
     constraints(1/`n_total' 100) from(bmet, skip) iterate(300) difficult nolog
estimates store escalar

*==============================================================
* 4) COMPARAÇÕES
*==============================================================
di _n "=== Configural x Metric ==="
lrtest configural metrico
di _n "=== Metric x Scalar ==="
lrtest metrico escalar
di _n "=== Configural x Scalar ==="
lrtest configural escalar
estimates stats configural metrico escalar

restore


*********************************************************************************
*Comparação entre os anos
********************************************************************************
*Rodar em uma janela nova do stata

*------------------------------ p-valor sem ajuste ----------------------------
clear all
cd "C:\Users\danih\Documents\1. PENSE_2015_2019_2024\Artigos PeNSE\Artigo - Uso_Serviço+SES\Banco\Uso de Serviços - SES\Comparação entre anos_Raça"
log using "tabela18_v2.log", replace text

capture program drop pega
program define pega
    args medida ano eq
    quietly estimates use "int_`medida'_`ano'.ster"
    tempname b V
    matrix `b' = e(b)
    matrix `V' = e(V)
    local n1 = colnumb(`b', "`eq'rid_SES_tot")
    forvalues k = 1/4 {
        local n`=`k'+1' = colnumb(`b', "`eq'`k'.raça#c.rid_SES_tot")
    }
    matrix th`medida'`ano' = J(5,1,.)
    matrix Vt`medida'`ano' = J(5,5,.)
    forvalues i = 1/5 {
        matrix th`medida'`ano'[`i',1] = `b'[1,`n`i'']
        forvalues j = 1/5 {
            matrix Vt`medida'`ano'[`i',`j'] = `V'[`n`i'',`n`j'']
        }
    }
end

capture program drop mostra
program define mostra
    args rot d v tipo
    local se = sqrt(`v')
    local p  = 2*normal(-abs(`d'/`se'))
    local lo = `d' - invnormal(0.975)*`se'
    local hi = `d' + invnormal(0.975)*`se'
    if "`tipo'" == "SII" {
        display "`rot'" _col(24) %7.1f 100*`d' "  (" %6.1f 100*`lo' " a " %6.1f 100*`hi' ")   p = " %5.3f `p'
    }
    else {
        display "`rot'" _col(24) %7.2f exp(`d') "  (" %5.2f exp(`lo') " a " %5.2f exp(`hi') ")   p = " %5.3f `p'
    }
end

capture program drop compara
program define compara
    args medida a b
    matrix A = (1,0,0,0,0 \ 1,1,0,0,0 \ 1,0,1,0,0 \ 1,0,0,1,0 \ 1,0,0,0,1)
    matrix D5 = th`medida'`b' - th`medida'`a'
    matrix S5 = Vt`medida'`a' + Vt`medida'`b'
    matrix G  = A*D5
    matrix SG = A*S5*A'
    local nomes "Branca Preta Amarela Parda Indigena"
    display _n as result "=== `medida': `a' -> `b' ==="
    display as text "Delta por grupo (efeito do grupo)"
    forvalues i = 1/5 {
        local r : word `i' of `nomes'
        scalar dd = G[`i',1]
        scalar vv = SG[`i',`i']
        mostra "`r'" dd vv `medida'
    }
    display as text "Diferenca vs. Branca (interacao)"
    forvalues i = 2/5 {
        local r : word `i' of `nomes'
        scalar dd = D5[`i',1]
        scalar vv = S5[`i',`i']
        mostra "`r'" dd vv `medida'
    }
    matrix d4 = D5[2..5,1]
    matrix S4 = S5[2..5,2..5]
    matrix q  = d4'*invsym(S4)*d4
    display as text "Teste global (4 gl): chi2 = " %6.2f q[1,1] "   p = " %5.3f chi2tail(4, q[1,1])
end

capture program drop omnibus
program define omnibus
    args m
    matrix da  = th`m'2019[2..5,1] - th`m'2015[2..5,1]
    matrix db  = th`m'2024[2..5,1] - th`m'2019[2..5,1]
    matrix S15 = Vt`m'2015[2..5,2..5]
    matrix S19 = Vt`m'2019[2..5,2..5]
    matrix S24 = Vt`m'2024[2..5,2..5]
    matrix DD  = da \ db
    matrix T1  = S15 + S19
    matrix T2  = (-1)*S19
    matrix T3  = S19 + S24
    matrix VD  = (T1, T2 \ T2, T3)
    matrix q   = DD'*invsym(VD)*DD
    display _n as result "=== `m': omnibus (3 edicoes, 8 gl) ==="
    display as text "chi2 = " %6.2f q[1,1] "   p = " %5.3f chi2tail(8, q[1,1])
end

foreach ano in 2015 2019 2024 {
    pega SII `ano' ""
    pega RII `ano' "uso_serviço:"
}
foreach m in SII RII {
    compara `m' 2015 2019
    compara `m' 2019 2024
    compara `m' 2015 2024
    omnibus `m'
}

log close

*--------------------------- ajustado por holm ---------------------------------

capture program drop ajusta
program define ajusta
    * Precisa das variáveis: medida (família) e p
    capture drop k m p_bonf p_holm p_bh
    sort medida p
    by medida: gen int k = _n
    by medida: gen int m = _N
    * Bonferroni
    gen double p_bonf = min(1, p*m)
    * Holm
    gen double p_holm = min(1, (m-k+1)*p)
    by medida: replace p_holm = max(p_holm, p_holm[_n-1]) if _n>1
    * Benjamini-Hochberg
    gen double p_bh = min(1, p*m/k)
    gsort medida -k
    by medida: replace p_bh = min(p_bh, p_bh[_n-1]) if _n>1
    sort medida p
end

*--------------------------------------------------------------
* 1) TESTES CONJUNTOS (4 gl): família = 3 pares de anos, por medida
*--------------------------------------------------------------
clear
input str4 medida str10 par double chi2
"SII" "2015-2019"  7.63
"SII" "2019-2024"  6.94
"SII" "2015-2024" 12.16
"RII" "2015-2019"  6.60
"RII" "2019-2024"  6.85
"RII" "2015-2024" 10.92
end
gen double p = chi2tail(4, chi2)
ajusta
format p p_bonf p_holm p_bh %6.3f
list medida par chi2 p p_bonf p_holm p_bh, sepby(medida) noobs

*--------------------------------------------------------------
* 2) CONTRASTES POR GRUPO (diferença vs brancos):
*    família = 12 testes por medida (4 grupos x 3 pares)
*--------------------------------------------------------------
clear
input str4 medida str10 grupo str10 par double p
"SII" "Black"      "2015-2019" 0.016
"SII" "Black"      "2019-2024" 0.532
"SII" "Black"      "2015-2024" 0.005
"SII" "Asian"      "2015-2019" 0.375
"SII" "Asian"      "2019-2024" 0.359
"SII" "Asian"      "2015-2024" 0.806
"SII" "Mixed"      "2015-2019" 0.483
"SII" "Mixed"      "2019-2024" 0.140
"SII" "Mixed"      "2015-2024" 0.106
"SII" "Indigenous" "2015-2019" 0.503
"SII" "Indigenous" "2019-2024" 0.018
"SII" "Indigenous" "2015-2024" 0.026
"RII" "Black"      "2015-2019" 0.031
"RII" "Black"      "2019-2024" 0.524
"RII" "Black"      "2015-2024" 0.011
"RII" "Asian"      "2015-2019" 0.349
"RII" "Asian"      "2019-2024" 0.385
"RII" "Asian"      "2015-2024" 0.771
"RII" "Mixed"      "2015-2019" 0.651
"RII" "Mixed"      "2019-2024" 0.147
"RII" "Mixed"      "2015-2024" 0.164
"RII" "Indigenous" "2015-2019" 0.463
"RII" "Indigenous" "2019-2024" 0.018
"RII" "Indigenous" "2015-2024" 0.027
end
ajusta
format p p_bonf p_holm p_bh %6.3f
list medida grupo par p p_bonf p_holm p_bh, sepby(medida) noobs
