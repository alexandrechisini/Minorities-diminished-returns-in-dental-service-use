********************************************************************************
* Análise Pense 2015 - 							Análise em: 13-09-2025
* Uso de Serviços Odontológicos + SES			Banco: PeNSE_Uso_Serviço_2015_BANCO
********************************************************************************

*-------------------------------------------------------------------------------
* Desfecho - Artigo 1 - Dor Dente
* Dor dental - Variável vb10002
generate dor_dente = vb10002
recode dor_dente 99=. 3=. 2=0
la val dor_dente dor_dente
la define dor_dente 0"Não" 1"Sim"

*Desfecho - Artigo 2 - Uso de Serviços
* última Consulta odontológica: vb10003
generate uso_serviço = vb10003
recode uso_serviço 99=. 1=0 2/4=1
la val uso_serviço uso_serviço
la define uso_serviço 0"Não" 1"usou 12 meses"

*-------------------------------------------------------------------------------
* Idade: b01003
generate idade_cat = vb01003
recode idade_cat 11/12=0 13/15=1 16/17=2 18/19=3
la val idade_cat idade_cat
la define idade_cat 0"<13" 1"13 a 15" 2"16 a 17" 3">=18"

* Sexo: vb01001
generate sexo = vb01001
recode sexo 2=0
la val sexo sexo
la define sexo 0"Fem" 1"Masc"

* Raça: vb01002
generate raça = vb01002
recode raça 1=0 2=1 3=2 4=3 5=4 99=.
la val raça raça
la define raça 0"Branca" 1"Preta" 2"Amarela" 3"Parda" 4"indigena" 

* Região: regeogr
generate regiao = regeogr
la val regiao regiao
la define regiao 1"Norte" 2"Nordeste" 3"Sudeste" 4"Sul" 5"Centro-Oeste"

*-------------------------------------------------------------------------------
* Bens
* Celular: vb01014
generate celular = vb01014
recode celular 99=. 2=0

* Computador: vb01015a
generate computador = vb01015a
recode computador 99=. 2=0

* Carro: vb01017
generate carro = vb01017
recode carro 99=. 2=0

* Moto: vb01018
generate moto = vb01018
recode moto 99=. 2=0

* Internet: vb01016
generate internet = vb01016
recode internet 99=. 2=0

* Educação
* Escolaridade da Mãe: vb01008a
generate escolaridade_mae = vb01008a
recode escolaridade_mae 99=. 8=. 1=0 2=1 3=2 4=3 5=4 6=5 7=6
la val escolaridade_mae escolaridade_mae
la define escolaridade_mae 0"Não Estudou" 1"Não terminou o Ensino Fundamental" 2"Terminou o Ensino Fundamental" 3"Não terminou o Ensino Médio" 4"Terminou o Ensino Médio" 5"Não terminou o Ensino Superior" 6"Terminou o Ensino Superior"

* Tipo de escola: v0007
generate tipo_escola = v0007
recode tipo_escola 1=0 2=1 
la val tipo_escola tipo_escola
la define tipo_escola 0"Pública" 1"Privada"


* Condições de habitação
* Número de moradores: vb01010a
generate n_moradores = vb01010a
recode n_moradores 99=.

* Número de banheiros: vb01019
generate n_banheiro = vb01019
recode n_banheiro 99=.
la val n_banheiro n_banheiro
la define n_banheiro 1"Não tenho banheiro com chuveiro" 2"1" 3"2" 4"3" 5">=4"

* Empregada Doméstica: vb01020a
generate empregada_domestica = vb01020a
recode empregada_domestica 99=. 2=0


*-------------------------------------------------------------------------------
* Versões em tercil de n_moradores e n_banheiro
*para uso exclusivo na tabela de missing - apenas em função de representar melhor, invés de usar Mean-SD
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
*sem (SES ->  bens escola rendafamiliar), method(mlmv)
gsem (empregada_domestica <- SES, logit) (n_banheiro <- SES) (tipo_escola <- SES, logit) (escolaridade_mae <- SES, ologit) (carro <- SES, logit) (computador <- SES, logit) (internet <- SES, logit) (celular <- SES, logit), latent(SES) 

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
PADRONIZAÇÃO DAS CARGAS FATORIAIS APÓS GSEM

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
*Comandos prontos para cada variável observavel da PeNSE 2015

*--------------------------------------------------------------------------
*1. INDICADOR GAUSSIANO/IDENTITY - comando:
*display (λ*sqrt(ψ)) / sqrt(λ^2*ψ + θ)

*N_Banheiro
display (0.3453602*sqrt(2.450896)) / sqrt(0.3453602^2*2.450896 + 0.4446646)

*Apenas para registro não entrou na latente
*N_moradores
display (-.1423514*sqrt(2.396995)) / sqrt(-.1423514^2*2.396995 + 2.316657)


*--------------------------------------------------------------------------
*2. INDICADORES BINÁRIOS OU ORDINAIS (logit/ologit) - comando:
*display (λ*sqrt(ψ)) / sqrt(λ^2*ψ + (_pi^2/3))
*Ano: 2015 | ψ = var(SES) = 2.450896

*Escolaridade_mae:
display (0.9382486*sqrt(2.450896)) / sqrt(0.9382486^2*2.450896 + (_pi^2/3))

*Tipo_escola:
display (1.576924*sqrt(2.450896)) / sqrt(1.576924^2*2.450896 + (_pi^2/3))

*Empregada_domestica:
display (1*sqrt(2.450896)) / sqrt(1^2*2.450896 + (_pi^2/3))

*Carro:
display (1.027052*sqrt(2.450896)) / sqrt(1.027052^2*2.450896 + (_pi^2/3))

*Computador:
display (1.93142*sqrt(2.450896)) / sqrt(1.93142^2*2.450896 + (_pi^2/3))

*Celular:
display (0.6044141*sqrt(2.450896)) / sqrt(0.6044141^2*2.450896 + (_pi^2/3))

*Internet:
display (1.702575*sqrt(2.450896)) / sqrt(1.702575^2*2.450896 + (_pi^2/3))

*Apenas para registro não entrou na latente
*Moto:
display (-.1449382*sqrt(2.396995)) / sqrt(-.1449382^2*2.396995 + (_pi^2/3))

*--------------------------------------------------------------------------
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
display 1 - 0.629^2

*Tipo_escola 
display 1 - 0.806^2

*N_banheiro
display 1 - 0.683^2

*Empregada_domestica
display 1 - 0.653^2

*Carro 
display 1 - 0.663^2

*Computador
display 1 - 0.857^2

*Celular
display 1 - 0.462^2

*Internet
display 1 - 0.827^2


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
*Antes de rodar é preciso trasnformar em número, está com vírgula e o stata lê como texto
destring peso, replace dpcomma

svyset escola [pweight=peso] , strata(estrato_exp) vce(linearized) singleunit(certainty) 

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

*Tabela 2 - Proporção de uso de serviço de acordo com as covariaveis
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
//   escolaridade_mae n_banheiro empregada_domestica carro computador celular internet     
//   Sem missing: tipo_escola

// uso_serviço raça uso_serviço
// Sem Missing:  regiao sexo idade_cat

// Outros com missing: n_moradores moto

*-------------------------------------------------------------------------------
* Limpar configuração (se precisar)
mi stset, clear

* Definir para colocar as variáveis/bancos no formato long
* Em mlong, "observações completas não são repetidas". Só as incompletas ganham uma cópia física separada em cada banco (m=1 a 40); as completas continuam armazenadas fisicamente como m=0 (banco original), e são reaproveitadas quando qualquer comando monta a "visão" de m=1, m=2, etc.
mi set mlong 

* Variáveis que serão imputadas
mi register imputed escolaridade_mae n_banheiro empregada_domestica carro computador celular internet raça 

* Variáveis preditoras
mi register regular tipo_escola regiao sexo idade_cat

mi impute chained ///
	(ologit, augment)   n_banheiro escolaridade_mae ///
	(logit, augment)   empregada_domestica carro computador internet celular ///
	(mlogit, augment)  raça   ///
    = i.tipo_escola i.regiao i.sexo i.idade_cat, add(40) rseed(21) force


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
*Recode usado para deixar "tem dado" como referência (0) e "missing" como evento (1)

mi xeq: generate missing = uso_serviço_missing
mi xeq: recode missing 1=0 0=1
mi xeq: la val missing missing 
mi xeq: la define missing 0"Acompanhado" 1"missing"


//   empregada_domestica n_banheiro  escolaridade_mae carro computador internet celular      
//   Sem missing: tipo_escola

// uso_serviço   raça sexo idade_cat uso_serviço 
// Sem Missing:  regiao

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
* ANÁLISE FATORIAL CONFIRMATÓRIA dentro do MICE
********************************************************************************

* Valores iniciais (banco original, m=0)
mi xeq 0: gsem (empregada_domestica <- SES, logit) (n_banheiro <- SES) (tipo_escola <- SES, logit) (escolaridade_mae <- SES, ologit) (carro <- SES, logit) (computador <- SES, logit) (internet <- SES, logit) (celular <- SES, logit), latent(SES) ; matrix b0 = e(b)

* Rodar em todas as imputações partindo dessa solução
mi xeq: gsem (empregada_domestica <- SES, logit) (n_banheiro <- SES) (tipo_escola <- SES, logit) (escolaridade_mae <- SES, ologit) (carro <- SES, logit) (computador <- SES, logit) (internet <- SES, logit) (celular <- SES, logit), latent(SES) from(b0) nolog ; predict fator_ses, latent(SES) ; xtile SES_5 = fator_ses, nq(5)

* Conferir: as médias devem diferir entre m=1, 2 e 3
mi xeq 1 2 3: quietly summarize fator_ses if miss_SES==1 ; display "fator_ses mean = " %12.8f r(mean)
mi xeq 1 2 3: tab SES_5 if miss_SES==1


/*******************************************************************************
*Explicação para construção da variável latente com dados faltantes:

*Porque o valor muda para a pessoa que tem todos os dados nos bancos imputados:
Mesmo pra quem tem os 8 indicadores idênticos em todo m (as pessoas completas), o SES_5 final delas pode variar ligeiramente entre m=1, m=2, m=3... — não porque o dado delas mude, mas porque o λ e o var(SES) do modelo são reestimados em cada m, usando a amostra inteira daquele m, depois é gerado o valor SES de cada uma individualmente. Como as pessoas com dado imputado entram com valores diferentes em cada m, isso pode puxar ligeiramente os parâmetros do modelo (e, por consequência, os pontos de corte dos quintis no xtile) — o que pode, em casos raros, empurrar uma pessoa completa de um quintil pro vizinho entre uma imputação e outra, mesmo com o dado bruto dela sem mudar nada.

*Porque mesmo com missing a pessoa tem seu SES calculado:
Se a pessoa não tem todos os indicadores completos (banco original com missing) não entra no calculo do SEM.
Porém quando usamos gsem (exclusão por equação) funciona diferente: se uma pessoa não tem escolaridade_mae, ela só não contribui pra ajustar a equação de escolaridade — mas continua contribuindo normalmente pras outras 7 equações (carro, computador, internet, celular, empregada doméstica, banheiro, tipo de escola), e o predict consegue calcular um fator_ses/SES_5 pra ela, baseado nos 7 indicadores que ela tem, mesmo faltando 1.

********************************************************************************/

********************************************************************************
* Análise de Inequidade
********************************************************************************
* Ajustar pesos com IPW (aqui a gente multiplica os pesos)
mi xeq: generate peso1 = peso * iptw_stab 
* para o CIX a gente nao pode usar pesos com casas decimais, ele só funciona com pesos inteiros. Então precisaremos arredonda:
mi xeq: gen peso2 = round(peso1)


*Checar se difere entre bancos (não pode ser igual)
mi xeq 1 2 3: summarize peso1 iptw_stab



* SALVAL BANCO AQUI

*--------------------- DOR DENTAL ----------------------------------------------
/*******************************************************************************
O siilogit e o CIX excluem listwise de quem não tem o desfecho observado (dor_dente) — comporta-se como um comando de regressão padrão nesse aspecto, diferente do gsem (que tem a exceção documentada da exclusão por equação)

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
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 [w=peso1], nograph


*Para calcular o valor de p automático do RII
capture program drop rii_p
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


* RII (ponto de nulidade é 1 e não zero aqui)
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 [w=peso1], nograph rii
rii_p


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



********************************************************************************
********************************************************************************
********************************************************************************
********************************************************************************
* Análise de Sensibilidade Pattern-Mixture
********************************************************************************
* Criar indicador de valores imputados (1 se imputado, 0 se observado)
*As variáveis sem missing do banco 0 tem preservado a origem de cada linha — quem foi "emprestado" do banco 0 para o banco 1-40 continua marcado como _mi_m==0 enquanto os valores imputados do banco viram imputado==1
*Com isso o comando imputado==1 já é uma restrição por pessoa, não por banco inteiro (porque as linhas herdadas sem missing do banco 0 não são afetadas, ficam somente as linhas imputadas nos bancos 1-40).
*mi passive: generate imputado = (_mi_m > 0)



* Indicador combinado: linha tinha pelo menos um dos 7 indicadores imputáveis de SES faltando originalmente no banco 0 (tipo_escola é regular/sem missing, por isso não entra aqui). Isso separa "imputado por causa do SES" de "imputado só por raça/idade".
* 1 = missing, 0 = completo; estava invertido apenas em escola_missing e dor_dente_missing

egen miss_SES = rowmax(miss_escolaridade_mae miss_n_banheiro miss_empregada_domestica miss_carro miss_computador miss_celular miss_internet)
	
mi register regular miss_SES

********************************************************************************
* Maior
********************************************************************************
*Gerar renda_maior
mi passive: generate SES_5_maior = SES_5

* Adicionar um aumento nas variável renda_corrigida, mas só nas variáveis imputadas
*mi passive: replace SES_5_maior = SES_5_maior + 1 if ((missing==1) & (imputado==1)) 

*O comando imputado estava aumentando o SES no banco 0 também, invés de filtrar só para os bancos de 1-40, usei esse no lugar:
mi xeq 1/40: replace SES_5_maior = SES_5_maior + 1 if (miss_SES==1)

* Limitar ao máximo da escala
mi passive: replace SES_5_maior = 5 if SES_5_maior > 5


* Realizar as análises de sensibilidade - MAIOR
*--------------------- USO SERVIÇO ----------------------------------------------
* SII
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==1 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==2 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==3 [w=peso1], nograph

*RII (Ponto de nulidade é 1 e não zero aqui)
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==1 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==2 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==3 [w=peso1], nograph rii
rii_p



/*CIX
mi estimate, cmdok: cixr SES_5_maior uso_serviço if idade_cat==0 [w=peso2], nograph corrected
mi estimate, cmdok: cixr SES_5_maior uso_serviço if idade_cat==1 [w=peso2], nograph corrected
mi estimate, cmdok: cixr SES_5_maior uso_serviço if idade_cat==2 [w=peso2], nograph corrected
mi estimate, cmdok: cixr SES_5_maior uso_serviço if idade_cat==3 [w=peso2], nograph corrected
*/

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


* Realizar as análises de sensibilidade - MENOR
*---------------------  USO SERVIÇO ----------------------------------------------
* SII
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==1 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==2 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==3 [w=peso1], nograph

*RII (Ponto de nulidade é 1 e não zero aqui)
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==1 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==2 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==3 [w=peso1], nograph rii
rii_p



/*CIX
mi estimate, cmdok: cixr SES_5_menor uso_serviço if idade_cat==0 [w=peso2], nograph corrected
mi estimate, cmdok: cixr SES_5_menor uso_serviço if idade_cat==1 [w=peso2], nograph corrected
mi estimate, cmdok: cixr SES_5_menor uso_serviço if idade_cat==2 [w=peso2], nograph corrected
mi estimate, cmdok: cixr SES_5_menor uso_serviço if idade_cat==3 [w=peso2], nograph corrected
*/

********************************************************************************
*   COMPLETE CASES ANÁLISE (REVISAER ANTES DE RODAR) Peso????
********************************************************************************
* Análise de casos completos (banco 0, sem imputação)

*SII
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==0 [w=peso1], nograph
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==1 [w=peso1], nograph
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==2 [w=peso1], nograph
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==3 [w=peso1], nograph

*RII
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==0 [w=peso1], nograph rii
rii_p 
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==1 [w=peso1], nograph rii
rii_p
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==2 [w=peso1], nograph rii
rii_p
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==3 [w=peso1], nograph rii
rii_p


/*
*CIX
mi xeq 0: cixr SES_5 uso_serviço if idade_cat==0 [w=peso2], nograph corrected
mi xeq 0: cixr SES_5 uso_serviço if idade_cat==1 [w=peso2], nograph corrected
mi xeq 0: cixr SES_5 uso_serviço if idade_cat==2 [w=peso2], nograph corrected
mi xeq 0: cixr SES_5 uso_serviço if idade_cat==3 [w=peso2], nograph corrected
*/


*Valor de p do RII



********************************************************************************
* Resultados dos Gráficos
********************************************************************************
mi svyset escola [pweight=peso1],  vce(linearized) singleunit(certainty)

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




********************************************************************************
* Análise de Iniquidade - RAÇA X IDADE
********************************************************************************

*-------------------------------- SII ---------------------------------
* <13 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==1 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==2 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==3 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==4 [w=peso1], nograph

* 13 a 15 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==1 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==2 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==3 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==4 [w=peso1], nograph

* 16 a 17 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==1 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==2 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==3 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==4 [w=peso1], nograph

* >=18 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==1 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==2 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==3 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==4 [w=peso1], nograph


*-------------------------------- RII ---------------------------------
* <13 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==1 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==2 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==3 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==4 [w=peso1], nograph rii
rii_p

* 13 a 15 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==1 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==2 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==3 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==4 [w=peso1], nograph rii
rii_p

* 16 a 17 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==1 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==2 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==3 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==4 [w=peso1], nograph rii
rii_p

* >=18 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==1 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==2 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==3 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==4 [w=peso1], nograph rii
rii_p


********************************************************************************
*  ANÁLISE DE DESIGUALDADE - SEXO X IDADE
********************************************************************************

*-------------------------------- SII ---------------------------------
* <13 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & sexo==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & sexo==1 [w=peso1], nograph

* 13 a 15 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & sexo==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & sexo==1 [w=peso1], nograph

* 16 a 17 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & sexo==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & sexo==1 [w=peso1], nograph

* >=18 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & sexo==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & sexo==1 [w=peso1], nograph


*-------------------------------- RII ---------------------------------
* <13 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & sexo==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & sexo==1 [w=peso1], nograph rii
rii_p

* 13 a 15 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & sexo==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & sexo==1 [w=peso1], nograph rii
rii_p

* 16 a 17 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & sexo==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & sexo==1 [w=peso1], nograph rii
rii_p

* >=18 anos
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & sexo==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & sexo==1 [w=peso1], nograph rii
rii_p


********************************************************************************
* Rodando RIDIT
********************************************************************************
* 1) RIDIT PONDERADO do SES_5 - AMOSTRA TOTAL (0 = mais pobre, 1 = mais rico)
mi xeq: egen tot_peso_tot = total(peso1)
mi xeq: egen peso_SES_tot = total(peso1), by(SES_5)
mi xeq: cumul SES_5 [aw=peso1], gen(F_SES_tot) equal
mi xeq: gen rid_SES_tot = F_SES_tot - (peso_SES_tot/tot_peso_tot)/2

* Conferir (deve ir de ~0.1 a ~0.9)
mi xeq 1: bysort SES_5: sum rid_SES_tot

* 2) SII
* Base para comparar
mi estimate, cmdok: siilogit SES_5 uso_serviço [w=peso1], nograph

* Sem interação (para comparar com o siilogit)
mi estimate, cmdok esampvaryok: regress uso_serviço rid_SES_tot [pw=peso1]

* Análise Final Ajustado por Sexo, Idade e Região
mi estimate, cmdok esampvaryok: regress uso_serviço c.rid_SES_tot##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]
mi test 1.raça#c.rid_SES_tot 2.raça#c.rid_SES_tot 3.raça#c.rid_SES_tot 4.raça#c.rid_SES_tot

mi estimate (SII_branca:   _b[rid_SES_tot]) ///
            (SII_preta:    _b[rid_SES_tot] + _b[1.raça#c.rid_SES_tot]) ///
            (SII_amarela:  _b[rid_SES_tot] + _b[2.raça#c.rid_SES_tot]) ///
            (SII_parda:    _b[rid_SES_tot] + _b[3.raça#c.rid_SES_tot]) ///
            (SII_indigena: _b[rid_SES_tot] + _b[4.raça#c.rid_SES_tot]), ///
    cmdok esampvaryok: regress uso_serviço c.rid_SES_tot##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]


********************************************************************************
* 3) RII (Poisson, ligação log, variância robusta)
********************************************************************************
* Sem interação (para comparar com siilogit, rii)
mi estimate, cmdok: siilogit SES_5 uso_serviço [w=peso1], nograph rii
mi estimate, eform cmdok esampvaryok: poisson uso_serviço rid_SES_tot [pw=peso1]

* Análise Final Ajustada por Sexo, Idade e Região
* (com eform: linha rid_SES_tot = RII Branca; linhas raça#c.rid = razão de RII vs Branca)
mi estimate, eform post cmdok esampvaryok: ///
    poisson uso_serviço c.rid_SES_tot##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]

* Teste global da interação (H0: todas as razões de RII vs Branca = 1)
* Se der erro após o "post", rodar o modelo de novo sem "post" antes deste teste.
mi test 1.raça#c.rid_SES_tot 2.raça#c.rid_SES_tot 3.raça#c.rid_SES_tot 4.raça#c.rid_SES_tot

* RII específico de cada grupo (eform = já exponenciado; IC na escala log)
lincom _b[rid_SES_tot], eform                                  // Branca
lincom _b[rid_SES_tot] + _b[1.raça#c.rid_SES_tot], eform       // Preta
lincom _b[rid_SES_tot] + _b[2.raça#c.rid_SES_tot], eform       // Amarela
lincom _b[rid_SES_tot] + _b[3.raça#c.rid_SES_tot], eform       // Parda
lincom _b[rid_SES_tot] + _b[4.raça#c.rid_SES_tot], eform       // Indígena

* Razão de RII vs Branca
lincom _b[1.raça#c.rid_SES_tot], eform                         // Preta / Branca
lincom _b[2.raça#c.rid_SES_tot], eform                         // Amarela / Branca
lincom _b[3.raça#c.rid_SES_tot], eform                         // Parda / Branca
lincom _b[4.raça#c.rid_SES_tot], eform                         // Indígena / Branca




********************************************************************************	
********************************************************************************
* Ajustes após peer review - PeNSE 2015
********************************************************************************
********************************************************************************

********************************************************************************
* SES SEM ESCOLARIDADE
********************************************************************************
* Limpeza
foreach v in SES_2 fator_ses_2 SES_5_2 {
    capture drop `v'
}
capture matrix drop b0_2

* Valores iniciais (m=0)
mi xeq 0: gsem (empregada_domestica <- SES_2, logit) (n_banheiro <- SES_2) (tipo_escola <- SES_2, logit) (carro <- SES_2, logit) (computador <- SES_2, logit) (internet <- SES_2, logit) (celular <- SES_2, logit), latent(SES_2) ; matrix b0_2 = e(b)

* Todas as imputações
mi xeq: gsem (empregada_domestica <- SES_2, logit) (n_banheiro <- SES_2) (tipo_escola <- SES_2, logit) (carro <- SES_2, logit) (computador <- SES_2, logit) (internet <- SES_2, logit) (celular <- SES_2, logit), latent(SES_2) from(b0_2) nolog ; predict fator_ses_2, latent(SES_2) ; xtile SES_5_2 = fator_ses_2, nq(5)

* Conferir: as médias devem diferir entre m=1, 2 e 3
mi xeq 1 2 3: quietly summarize fator_ses_2 if miss_SES==1 ; display "fator_ses_2 mean = " %12.8f r(mean)


*----------------------- índices de desigualdade ------------------------------
* SII
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==1 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==2 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==3 [w=peso1], nograph

* RII (ponto de nulidade é 1 e não zero aqui)
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==1 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==2 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==3 [w=peso1], nograph rii
rii_p


********************************************************************************
* SOMENTE ESCOLARIDADE
********************************************************************************

*----------------------- índices de desigualdade ------------------------------
* SII
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==0 [w=peso1], nograph
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==1 [w=peso1], nograph
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==2 [w=peso1], nograph
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==3 [w=peso1], nograph

* RII (ponto de nulidade é 1 e não zero aqui)
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==1 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==2 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==3 [w=peso1], nograph rii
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
mi estimate, cmdok esampvaryok: mean rid_SES_tot [pw=peso1], over(SES_5)

* 1) Modelo principal
mi estimate, cmdok esampvaryok: ///
    regress uso_serviço c.rid_SES_tot##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]

* 2) Probabilidade prevista por raça nos 5 quintis
mimrgns raça, at(rid_SES_tot=(0.1209 0.3677 0.6004 0.7960 0.9422)) predict(xb) cmdmargins

* 3) Gráfico (eixo x rotulado como quintil)
marginsplot, xdimension(rid_SES_tot) ///
    title("PeNSE 2015") ///
    ytitle("Adjusted probability of dental service use") ///
    xtitle("Socioeconomic position (quintiles)") ///
    xlabel(0.1209 "Q1" 0.3677 "Q2" 0.6004 "Q3" 0.7960 "Q4" 0.9422 "Q5") ///
    legend(rows(1)) name(g2015_main, replace)

* 4) Números para a tabela
matrix list r(table)


*-------------------------------------------------------------------------------
*  ===== Limitado aos 13-17 anos =====
*-------------------------------------------------------------------------------
* ===== 0) Filtro: 13 a 17 anos =====
capture drop idade_cat_agrupado
capture label drop idade_cat_agrupado

mi xeq: gen byte idade_cat_agrupado = .
mi xeq: replace idade_cat_agrupado = 0 if idade_cat == 0
mi xeq: replace idade_cat_agrupado = 1 if inlist(idade_cat, 1, 2)
mi xeq: replace idade_cat_agrupado = 2 if idade_cat == 3

label define idade_cat_agrupado 0 "<13" 1 "13 a 17" 2 ">=18"
label values idade_cat_agrupado idade_cat_agrupado

* Conferir (esperado: 10.926 em "13 a 17")
mi xeq 1: tab idade_cat_agrupado
mi xeq 1: tab idade_cat idade_cat_agrupado

* ===== 1) Quintis e ridit dentro de 13–17 anos =====
foreach v in SES_5_idade tot_peso_idade peso_SES_idade F_SES_idade rid_SES_idade {
    capture drop `v'
}

mi xeq: xtile SES_5_idade = fator_ses if idade_cat_agrupado==1, nq(5)
mi xeq: egen tot_peso_idade = total(peso1) if idade_cat_agrupado==1
mi xeq: egen peso_SES_idade = total(peso1) if idade_cat_agrupado==1, by(SES_5_idade)
mi xeq: cumul SES_5_idade [aw=peso1] if idade_cat_agrupado==1, gen(F_SES_idade) equal
mi xeq: gen rid_SES_idade = F_SES_idade - (peso_SES_idade/tot_peso_idade)/2

* Conferir e guardar as médias por quintil (pontos do ridit)
mi xeq 1: bysort SES_5_idade: sum rid_SES_idade if idade_cat_agrupado==1
mi estimate, cmdok esampvaryok: mean rid_SES_idade [pw=peso1] if idade_cat_agrupado==1, over(SES_5_idade)

* ===== 2) SII/RII =====
*Para comparar com o siilogit
mi estimate, cmdok: siilogit SES_5_idade uso_serviço if idade_cat_agrupado==1 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5_idade uso_serviço if idade_cat_agrupado==1 [w=peso1], nograph rii

mi estimate, cmdok esampvaryok: regress uso_serviço rid_SES_idade if idade_cat_agrupado==1 [pw=peso1]
mi estimate, eform cmdok esampvaryok: poisson uso_serviço rid_SES_idade if idade_cat_agrupado==1 [pw=peso1]


*Rodar
mi estimate, cmdok esampvaryok: ///
    regress uso_serviço c.rid_SES_idade##i.raça i.idade_cat i.sexo i.regiao if idade_cat_agrupado==1 [pw=peso1]
mi test 1.raça#c.rid_SES_idade 2.raça#c.rid_SES_idade 3.raça#c.rid_SES_idade 4.raça#c.rid_SES_idade

mi estimate (SII_branca:   _b[rid_SES_idade]) ///
            (SII_preta:    _b[rid_SES_idade] + _b[1.raça#c.rid_SES_idade]) ///
            (SII_amarela:  _b[rid_SES_idade] + _b[2.raça#c.rid_SES_idade]) ///
            (SII_parda:    _b[rid_SES_idade] + _b[3.raça#c.rid_SES_idade]) ///
            (SII_indigena: _b[rid_SES_idade] + _b[4.raça#c.rid_SES_idade]), ///
    cmdok esampvaryok: regress uso_serviço c.rid_SES_idade##i.raça i.idade_cat i.sexo i.regiao if idade_cat_agrupado==1 [pw=peso1]

mi estimate, eform post cmdok esampvaryok: ///
    poisson uso_serviço c.rid_SES_idade##i.raça i.idade_cat i.sexo i.regiao if idade_cat_agrupado==1 [pw=peso1]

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
mi xeq 0: gen byte amostra_obs = !missing(SES_5, uso_serviço, peso1)
mi xeq 0: tab amostra_obs

* 2) Ridit ponderado só nessa amostra
foreach v in tot_peso_obs peso_SES_obs F_SES_obs rid_SES_obs {
    capture drop `v'
}
mi xeq 0: egen tot_peso_obs = total(peso1) if amostra_obs==1
mi xeq 0: egen peso_SES_obs = total(peso1) if amostra_obs==1, by(SES_5)
mi xeq 0: cumul SES_5 [aw=peso1] if amostra_obs==1, gen(F_SES_obs) equal
mi xeq 0: gen rid_SES_obs = F_SES_obs - (peso_SES_obs/tot_peso_obs)/2

* 3) Conferência contra o siilogit (amostra total, todas as idades)
mi xeq 0: siilogit SES_5 uso_serviço [w=peso1], nograph
mi xeq 0: siilogit SES_5 uso_serviço [w=peso1], nograph rii
mi xeq 0: regress uso_serviço rid_SES_obs [pw=peso1]
mi xeq 0: poisson uso_serviço rid_SES_obs [pw=peso1], irr

* 4) Interação por raça: SII
mi xeq 0: regress uso_serviço c.rid_SES_obs##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]
test 1.raça#c.rid_SES_obs 2.raça#c.rid_SES_obs 3.raça#c.rid_SES_obs 4.raça#c.rid_SES_obs

lincom _b[rid_SES_obs]                                   // SII Branca
lincom _b[rid_SES_obs] + _b[1.raça#c.rid_SES_obs]        // SII Preta
lincom _b[rid_SES_obs] + _b[2.raça#c.rid_SES_obs]        // SII Amarela
lincom _b[rid_SES_obs] + _b[3.raça#c.rid_SES_obs]        // SII Parda
lincom _b[rid_SES_obs] + _b[4.raça#c.rid_SES_obs]        // SII Indígena

* 5) Interação por raça: RII
mi xeq 0: poisson uso_serviço c.rid_SES_obs##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]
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
mi xeq: egen tot_peso_maior2 = total(peso1)
mi xeq: egen peso_SES_maior2 = total(peso1), by(SES_5_maior2)
mi xeq: cumul SES_5_maior2 [aw=peso1], gen(F_SES_maior2) equal
mi xeq: gen rid_SES_maior2 = F_SES_maior2 - (peso_SES_maior2/tot_peso_maior2)/2

mi xeq 1: bysort SES_5_maior2: sum rid_SES_maior2

*Comparar
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==0 [w=peso1], nograph
mi estimate: regress uso_serviço rid_SES_maior2 if idade_cat==0 [pw=peso1]


* ===== SII por raça =====
mi estimate, cmdok esampvaryok: ///
    regress uso_serviço c.rid_SES_maior2##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]
mi test 1.raça#c.rid_SES_maior2 2.raça#c.rid_SES_maior2 3.raça#c.rid_SES_maior2 4.raça#c.rid_SES_maior2

mi estimate (SII_branca:   _b[rid_SES_maior2]) ///
            (SII_preta:    _b[rid_SES_maior2] + _b[1.raça#c.rid_SES_maior2]) ///
            (SII_amarela:  _b[rid_SES_maior2] + _b[2.raça#c.rid_SES_maior2]) ///
            (SII_parda:    _b[rid_SES_maior2] + _b[3.raça#c.rid_SES_maior2]) ///
            (SII_indigena: _b[rid_SES_maior2] + _b[4.raça#c.rid_SES_maior2]), ///
    cmdok esampvaryok: regress uso_serviço c.rid_SES_maior2##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]

* ===== RII por raça =====
mi estimate, eform post cmdok esampvaryok: ///
    poisson uso_serviço c.rid_SES_maior2##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]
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
mi xeq: egen tot_peso_menor2 = total(peso1)
mi xeq: egen peso_SES_menor2 = total(peso1), by(SES_5_menor2)
mi xeq: cumul SES_5_menor2 [aw=peso1], gen(F_SES_menor2) equal
mi xeq: gen rid_SES_menor2 = F_SES_menor2 - (peso_SES_menor2/tot_peso_menor2)/2

mi xeq 1: bysort SES_5_menor2: sum rid_SES_menor2

*Comparar
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==0 [w=peso1], nograph
mi estimate: regress uso_serviço rid_SES_menor2 if idade_cat==0 [pw=peso1]

* ===== SII por raça =====
mi estimate, cmdok esampvaryok: ///
    regress uso_serviço c.rid_SES_menor2##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]
mi test 1.raça#c.rid_SES_menor2 2.raça#c.rid_SES_menor2 3.raça#c.rid_SES_menor2 4.raça#c.rid_SES_menor2

mi estimate (SII_branca:   _b[rid_SES_menor2]) ///
            (SII_preta:    _b[rid_SES_menor2] + _b[1.raça#c.rid_SES_menor2]) ///
            (SII_amarela:  _b[rid_SES_menor2] + _b[2.raça#c.rid_SES_menor2]) ///
            (SII_parda:    _b[rid_SES_menor2] + _b[3.raça#c.rid_SES_menor2]) ///
            (SII_indigena: _b[rid_SES_menor2] + _b[4.raça#c.rid_SES_menor2]), ///
    cmdok esampvaryok: regress uso_serviço c.rid_SES_menor2##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]

* ===== RII por raça =====
mi estimate, eform post cmdok esampvaryok: ///
    poisson uso_serviço c.rid_SES_menor2##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]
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
* Measurement invariance of the socioeconomic construct (banco 0) - PeNSE 2015
* Grupos: Branca (0), Preta (1), Parda (3)
********************************************************************************
estimates clear
capture constraint drop 1/50

preserve
mi extract 0, clear
keep if inlist(raça,0,1,3)

* Confira que o N é 15.240 antes de seguir
count

* 1) Configural
gsem (empregada_domestica <- SES_inv, logit) (n_banheiro <- SES_inv)       ///
     (tipo_escola <- SES_inv, logit) (escolaridade_mae <- SES_inv, ologit) ///
     (carro <- SES_inv, logit) (computador <- SES_inv, logit)              ///
     (internet <- SES_inv, logit) (celular <- SES_inv, logit),             ///
     latent(SES_inv) group(raça) ginvariant(none) means(SES_inv@0)         ///
     iterate(200) difficult nolog
estimates store configural
matrix bconf = e(b)

* 2) Metric (3 grupos: 14 constraints)
local ind "n_banheiro tipo_escola escolaridade_mae carro computador internet celular"
local k = 1
foreach v of local ind {
    foreach g in 1 3 {
        constraint define `k' [`v']`g'.raça#c.SES_inv = [`v']0bn.raça#c.SES_inv
        local ++k
    }
}

gsem (empregada_domestica <- SES_inv, logit) (n_banheiro <- SES_inv)       ///
     (tipo_escola <- SES_inv, logit) (escolaridade_mae <- SES_inv, ologit) ///
     (carro <- SES_inv, logit) (computador <- SES_inv, logit)              ///
     (internet <- SES_inv, logit) (celular <- SES_inv, logit),             ///
     latent(SES_inv) group(raça) ginvariant(none) means(SES_inv@0)         ///
     constraints(1/14) from(bconf, skip) iterate(300) difficult nolog
estimates store metrico

* 3) Comparação
lrtest configural metrico
estimates stats configural metrico

restore







