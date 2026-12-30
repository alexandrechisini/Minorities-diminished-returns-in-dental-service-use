clear all
set more off
capture log close
log using "Log_2015.smcl", replace
use "PeNSE_Uso_Serviço_2015_BANCO.dta", clear

destring peso, replace dpcomma

generate dor_dente = vb10002
recode dor_dente 99=. 3=. 2=0
la val dor_dente dor_dente
la define dor_dente 0"Não" 1"Sim"

generate uso_serviço = vb10003
recode uso_serviço 99=. 1=0 2/4=1
la val uso_serviço uso_serviço
la define uso_serviço 0"Não" 1"usou 12 meses"

generate idade_cat = vb01003
recode idade_cat 11/12=0 13/15=1 16/17=2 18/19=3
la val idade_cat idade_cat
la define idade_cat 0"<13" 1"13 a 15" 2"16 a 17" 3">=18"

generate sexo = vb01001
recode sexo 2=0
la val sexo sexo
la define sexo 0"Fem" 1"Masc"

generate raça = vb01002
recode raça 1=0 2=1 3=2 4=3 5=4 99=.
la val raça raça
la define raça 0"Branca" 1"Preta" 2"Amarela" 3"Parda" 4"indigena"

generate regiao = regeogr
la val regiao regiao
la define regiao 1"Norte" 2"Nordeste" 3"Sudeste" 4"Sul" 5"Centro-Oeste"

generate celular = vb01014
recode celular 99=. 2=0

generate computador = vb01015a
recode computador 99=. 2=0

generate carro = vb01017
recode carro 99=. 2=0

generate moto = vb01018
recode moto 99=. 2=0

generate internet = vb01016
recode internet 99=. 2=0

generate escolaridade_mae = vb01008a
recode escolaridade_mae 99=. 8=. 1=0 2=1 3=2 4=3 5=4 6=5 7=6
la val escolaridade_mae escolaridade_mae
la define escolaridade_mae 0"Não Estudou" 1"Não terminou o Ensino Fundamental" 2"Terminou o Ensino Fundamental" 3"Não terminou o Ensino Médio" 4"Terminou o Ensino Médio" 5"Não terminou o Ensino Superior" 6"Terminou o Ensino Superior"

generate tipo_escola = v0007
recode tipo_escola 1=0 2=1
la val tipo_escola tipo_escola
la define tipo_escola 0"Pública" 1"Privada"

generate n_moradores = vb01010a
recode n_moradores 99=.

generate n_banheiro = vb01019
recode n_banheiro 99=.
la val n_banheiro n_banheiro
la define n_banheiro 1"Não tenho banheiro com chuveiro" 2"1" 3"2" 4"3" 5">=4"

generate empregada_domestica = vb01020a
recode empregada_domestica 99=. 2=0

xtile n_moradores_ter = n_moradores, nq(3)
xtile n_banheiro_ter  = n_banheiro,  nq(3)

factor escolaridade_mae tipo_escola n_moradores n_banheiro empregada_domestica carro moto computador celular internet
factor escolaridade_mae tipo_escola n_banheiro empregada_domestica carro computador celular internet, factor(1)

gsem (empregada_domestica <- SES, logit) (n_banheiro <- SES) (tipo_escola <- SES, logit) (escolaridade_mae <- SES, ologit) (carro <- SES, logit) (computador <- SES, logit) (internet <- SES, logit) (celular <- SES, logit), latent(SES)

predict fator_ses, latent(SES)
xtile SES = fator_ses [aw=peso], nq(5)

display (0.3453602*sqrt(2.450896)) / sqrt(0.3453602^2*2.450896 + 0.4446646)

display (-.1423514*sqrt(2.396995)) / sqrt(-.1423514^2*2.396995 + 2.316657)

display (0.9382486*sqrt(2.450896)) / sqrt(0.9382486^2*2.450896 + (_pi^2/3))

display (1.576924*sqrt(2.450896)) / sqrt(1.576924^2*2.450896 + (_pi^2/3))

display (1*sqrt(2.450896)) / sqrt(1^2*2.450896 + (_pi^2/3))

display (1.027052*sqrt(2.450896)) / sqrt(1.027052^2*2.450896 + (_pi^2/3))

display (1.93142*sqrt(2.450896)) / sqrt(1.93142^2*2.450896 + (_pi^2/3))

display (0.6044141*sqrt(2.450896)) / sqrt(0.6044141^2*2.450896 + (_pi^2/3))

display (1.702575*sqrt(2.450896)) / sqrt(1.702575^2*2.450896 + (_pi^2/3))

display (-.1449382*sqrt(2.396995)) / sqrt(-.1449382^2*2.396995 + (_pi^2/3))

display 1 - 0.629^2

display 1 - 0.806^2

display 1 - 0.630^2

display 1 - 0.653^2

display 1 - 0.663^2

display 1 - 0.858^2

display 1 - 0.463^2

display 1 - 0.827^2

misstable summarize regiao sexo idade_cat raça escolaridade_mae tipo_escola n_moradores n_banheiro empregada_domestica carro moto computador celular internet uso_serviço

local N = _N
misstable summarize regiao sexo idade_cat raça escolaridade_mae tipo_escola n_moradores n_banheiro empregada_domestica carro moto computador celular internet uso_serviço , generate(miss_)
foreach var of varlist miss_* {
    quietly summarize `var'
    display "`var': " r(mean)*100 "% missing"
}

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

stddiff  i.regiao i.sexo i.idade_cat i.raça i.tipo_escola i.n_moradores_ter i.n_banheiro_ter i.empregada_domestica i.carro i.moto i.computador i.celular i.internet i.uso_serviço , by(escola_missing)

stddiff  i.regiao i.sexo i.idade_cat i.raça i.escolaridade_mae i.tipo_escola i.n_moradores_ter i.n_banheiro_ter i.empregada_domestica i.carro i.moto i.computador i.celular i.internet, by(uso_serviço_missing)

mcartest empregada_domestica n_banheiro tipo_escola escolaridade_mae carro computador internet celular uso_serviço

mcartest escolaridade_mae tipo_escola internet carro computador celular n_banheiro empregada_domestica = i.idade_cat i.sexo i.raça i.regiao uso_serviço

svyset escola [pweight=peso] , strata(estrato_exp) vce(linearized) singleunit(certainty)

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

siilogit SES uso_serviço [w=peso]

siilogit_adj SES uso_serviço [w=peso], adj(i.idade_cat)

mi stset, clear

clonevar uso_aux = uso_serviço

mi set mlong

mi register imputed escolaridade_mae n_banheiro empregada_domestica carro computador celular internet raça uso_aux

mi register regular tipo_escola regiao sexo idade_cat uso_serviço uso_serviço_missing

mi impute chained ///
	(ologit, augment)   n_banheiro escolaridade_mae ///
	(logit, augment)   empregada_domestica carro computador internet celular uso_aux ///
	(mlogit, augment)  raça   ///
    = i.tipo_escola i.regiao i.sexo i.idade_cat, add(40) rseed(21) force

mi xeq 0 1: count if missing(uso_serviço)

mi xeq: generate missing = uso_serviço_missing
mi xeq: recode missing 1=0 0=1
mi xeq: la val missing missing
mi xeq: la define missing 0"Acompanhado" 1"missing"

mi xeq: logit missing i.regiao i.sexo i.idade_cat i.raça i.escolaridade_mae i.tipo_escola i.n_banheiro i.empregada_domestica i.carro i.computador i.celular i.internet
mi xeq: predict p_missing, pr
mi xeq: generate p_obs = 1 - p_missing

mi xeq 0 1: count if missing(p_obs)

mi xeq: summarize p_obs
mi xeq: egen mean_p = mean(p_obs)
mi xeq: generate iptw_stab = mean_p / p_obs
mi xeq: summarize iptw_stab

mi xeq: replace iptw_stab = 1 if iptw_stab==.
mi xeq: summarize iptw_stab

drop fator_ses

mi xeq 0: gsem (empregada_domestica <- SES, logit) (n_banheiro <- SES) (tipo_escola <- SES, logit) (escolaridade_mae <- SES, ologit) (carro <- SES, logit) (computador <- SES, logit) (internet <- SES, logit) (celular <- SES, logit), latent(SES) ; matrix b0 = e(b)

mi xeq: gsem (empregada_domestica <- SES, logit) (n_banheiro <- SES) (tipo_escola <- SES, logit) (escolaridade_mae <- SES, ologit) (carro <- SES, logit) (computador <- SES, logit) (internet <- SES, logit) (celular <- SES, logit), latent(SES) from(b0) nolog ; predict fator_ses, latent(SES) ; xtile SES_5 = fator_ses [aw=peso], nq(5) ; xtile SES_5_nw = fator_ses, nq(5)
mi xeq 1: tab SES_5 [aw=peso]
mi xeq 1: tab SES_5_nw [aw=peso]

egen miss_SES = rowmax(miss_escolaridade_mae miss_n_banheiro miss_empregada_domestica miss_carro miss_computador miss_celular miss_internet)
mi register regular miss_SES
mi xeq 1 2 3: quietly summarize fator_ses if miss_SES==1 ; display "fator_ses mean = " %12.8f r(mean)

mi xeq 1 2 3: quietly summarize fator_ses if miss_SES==1 ; display "fator_ses mean = " %12.8f r(mean)
mi xeq 1 2 3: tab SES_5 if miss_SES==1

mi xeq: generate peso1 = peso * iptw_stab
mi xeq: gen peso2 = round(peso1)

mi xeq 1 2 3: summarize peso1 iptw_stab

mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 [w=peso1], nograph

capture program drop rii_p
program rii_p
    tempname b V
    capture matrix `b' = e(b_mi)
    if _rc {
        matrix `b' = e(b)
        matrix `V' = e(V)
    }
    else matrix `V' = e(V_mi)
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

mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 [w=peso1], nograph rii
rii_p

mi register regular miss_SES

capture drop SES_5_maior
mi xeq: generate SES_5_maior = SES_5

mi xeq 1/40: replace SES_5_maior = SES_5_maior + 1 if miss_SES==1 & SES_5_maior < 5

mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==1 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==2 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==3 [w=peso1], nograph

mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==1 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==2 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==3 [w=peso1], nograph rii
rii_p

capture drop SES_5_menor
mi xeq: generate SES_5_menor = SES_5

mi xeq 1/40: replace SES_5_menor = SES_5_menor - 1 if miss_SES==1 & SES_5_menor > 1

mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==1 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==2 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==3 [w=peso1], nograph

mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==1 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==2 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==3 [w=peso1], nograph rii
rii_p

mi xeq 0: tab idade_cat if !missing(SES_5, uso_serviço, peso1)

mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==0 [w=peso1], nograph
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==1 [w=peso1], nograph
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==2 [w=peso1], nograph
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==3 [w=peso1], nograph

mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==0 [w=peso1], nograph rii
rii_p
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==1 [w=peso1], nograph rii
rii_p
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==2 [w=peso1], nograph rii
rii_p
mi xeq 0: siilogit SES_5 uso_serviço if idade_cat==3 [w=peso1], nograph rii
rii_p

mi svyset escola [pweight=peso], strata(estrato_exp) vce(linearized) singleunit(certainty)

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

mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==1 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==2 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==3 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & raça==4 [w=peso1], nograph

mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==1 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==2 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==3 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & raça==4 [w=peso1], nograph

mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==1 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==2 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==3 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & raça==4 [w=peso1], nograph

mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==1 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==2 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==3 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & raça==4 [w=peso1], nograph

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

mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & sexo==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & sexo==1 [w=peso1], nograph

mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & sexo==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & sexo==1 [w=peso1], nograph

mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & sexo==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & sexo==1 [w=peso1], nograph

mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & sexo==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & sexo==1 [w=peso1], nograph

mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & sexo==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==0 & sexo==1 [w=peso1], nograph rii
rii_p

mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & sexo==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==1 & sexo==1 [w=peso1], nograph rii
rii_p

mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & sexo==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==2 & sexo==1 [w=peso1], nograph rii
rii_p

mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & sexo==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5 uso_serviço if idade_cat==3 & sexo==1 [w=peso1], nograph rii
rii_p

mi xeq: egen tot_peso_tot = total(peso1)
mi xeq: egen peso_SES_tot = total(peso1), by(SES_5)
mi xeq: cumul SES_5 [aw=peso1], gen(F_SES_tot) equal
mi xeq: gen rid_SES_tot = F_SES_tot - (peso_SES_tot/tot_peso_tot)/2

mi xeq 1: bysort SES_5: sum rid_SES_tot

mi estimate, cmdok: siilogit SES_5 uso_serviço [w=peso1], nograph

mi estimate, cmdok esampvaryok: regress uso_serviço rid_SES_tot [pw=peso1]

mi estimate, cmdok esampvaryok: regress uso_serviço c.rid_SES_tot##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]
mi test 1.raça#c.rid_SES_tot 2.raça#c.rid_SES_tot 3.raça#c.rid_SES_tot 4.raça#c.rid_SES_tot

mi estimate (SII_branca:   _b[rid_SES_tot]) ///
            (SII_preta:    _b[rid_SES_tot] + _b[1.raça#c.rid_SES_tot]) ///
            (SII_amarela:  _b[rid_SES_tot] + _b[2.raça#c.rid_SES_tot]) ///
            (SII_parda:    _b[rid_SES_tot] + _b[3.raça#c.rid_SES_tot]) ///
            (SII_indigena: _b[rid_SES_tot] + _b[4.raça#c.rid_SES_tot]), ///
    cmdok esampvaryok: regress uso_serviço c.rid_SES_tot##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]

mi estimate, cmdok: siilogit SES_5 uso_serviço [w=peso1], nograph rii
mi estimate, eform cmdok esampvaryok: poisson uso_serviço rid_SES_tot [pw=peso1]

mi estimate, eform post cmdok esampvaryok: ///
    poisson uso_serviço c.rid_SES_tot##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]

mi test 1.raça#c.rid_SES_tot 2.raça#c.rid_SES_tot 3.raça#c.rid_SES_tot 4.raça#c.rid_SES_tot

lincom _b[rid_SES_tot], eform
lincom _b[rid_SES_tot] + _b[1.raça#c.rid_SES_tot], eform
lincom _b[rid_SES_tot] + _b[2.raça#c.rid_SES_tot], eform
lincom _b[rid_SES_tot] + _b[3.raça#c.rid_SES_tot], eform
lincom _b[rid_SES_tot] + _b[4.raça#c.rid_SES_tot], eform

lincom _b[1.raça#c.rid_SES_tot], eform
lincom _b[2.raça#c.rid_SES_tot], eform
lincom _b[3.raça#c.rid_SES_tot], eform
lincom _b[4.raça#c.rid_SES_tot], eform

mi estimate, cmdok esampvaryok: regress uso_serviço c.rid_SES_tot##i.raça i.idade_cat i.sexo i.regiao [pw=peso]
mi test 1.raça#c.rid_SES_tot 2.raça#c.rid_SES_tot 3.raça#c.rid_SES_tot 4.raça#c.rid_SES_tot

mi svyset escola [pweight=peso], strata(estrato_exp) vce(linearized) singleunit(certainty)

mi estimate, cmdok esampvaryok: svy: regress uso_serviço c.rid_SES_tot##i.raça i.idade_cat i.sexo i.regiao
mi test 1.raça#c.rid_SES_tot 2.raça#c.rid_SES_tot 3.raça#c.rid_SES_tot 4.raça#c.rid_SES_tot

mi estimate (SII_branca:   _b[rid_SES_tot]) ///
            (SII_preta:    _b[rid_SES_tot] + _b[1.raça#c.rid_SES_tot]) ///
            (SII_amarela:  _b[rid_SES_tot] + _b[2.raça#c.rid_SES_tot]) ///
            (SII_parda:    _b[rid_SES_tot] + _b[3.raça#c.rid_SES_tot]) ///
            (SII_indigena: _b[rid_SES_tot] + _b[4.raça#c.rid_SES_tot]), ///
    cmdok esampvaryok: svy: regress uso_serviço c.rid_SES_tot##i.raça i.idade_cat i.sexo i.regiao

mi estimate, eform post cmdok esampvaryok: ///
    svy: poisson uso_serviço c.rid_SES_tot##i.raça i.idade_cat i.sexo i.regiao
mi test 1.raça#c.rid_SES_tot 2.raça#c.rid_SES_tot 3.raça#c.rid_SES_tot 4.raça#c.rid_SES_tot

lincom _b[rid_SES_tot], eform
lincom _b[rid_SES_tot] + _b[1.raça#c.rid_SES_tot], eform
lincom _b[rid_SES_tot] + _b[2.raça#c.rid_SES_tot], eform
lincom _b[rid_SES_tot] + _b[3.raça#c.rid_SES_tot], eform
lincom _b[rid_SES_tot] + _b[4.raça#c.rid_SES_tot], eform

lincom _b[1.raça#c.rid_SES_tot], eform
lincom _b[2.raça#c.rid_SES_tot], eform
lincom _b[3.raça#c.rid_SES_tot], eform
lincom _b[4.raça#c.rid_SES_tot], eform

foreach v in SES_2 fator_ses_2 SES_5_2 {
    capture drop `v'
}
capture matrix drop b0_2

mi xeq 0: gsem (empregada_domestica <- SES_2, logit) (n_banheiro <- SES_2) (tipo_escola <- SES_2, logit) (carro <- SES_2, logit) (computador <- SES_2, logit) (internet <- SES_2, logit) (celular <- SES_2, logit), latent(SES_2) ; matrix b0_2 = e(b)

mi xeq: gsem (empregada_domestica <- SES_2, logit) (n_banheiro <- SES_2) (tipo_escola <- SES_2, logit) (carro <- SES_2, logit) (computador <- SES_2, logit) (internet <- SES_2, logit) (celular <- SES_2, logit), latent(SES_2) from(b0_2) nolog ; predict fator_ses_2, latent(SES_2) ; xtile SES_5_2 = fator_ses_2 [aw=peso], nq(5)

mi xeq 1 2 3: quietly summarize fator_ses_2 if miss_SES==1 ; display "fator_ses_2 mean = " %12.8f r(mean)

mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==0 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==1 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==2 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==3 [w=peso1], nograph

mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==1 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==2 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit SES_5_2 uso_serviço if idade_cat==3 [w=peso1], nograph rii
rii_p

mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==0 [w=peso1], nograph
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==1 [w=peso1], nograph
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==2 [w=peso1], nograph
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==3 [w=peso1], nograph

mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==0 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==1 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==2 [w=peso1], nograph rii
rii_p
mi estimate, cmdok: siilogit escolaridade_mae uso_serviço if idade_cat==3 [w=peso1], nograph rii
rii_p

mi estimate, cmdok esampvaryok: mean rid_SES_tot [pw=peso1], over(SES_5)
matrix Mr = e(b_mi)
local pts ""
forvalues q = 1/5 {
    local pts "`pts' `=Mr[1,`q']'"
}
display "Ridit médio de cada quintil: `pts'"

mi estimate, cmdok esampvaryok: ///
    regress uso_serviço c.rid_SES_tot##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]

mimrgns raça, at(rid_SES_tot=(`pts')) predict(xb) cmdmargins

marginsplot, xdimension(rid_SES_tot) ///
    title("PeNSE 2015") ///
    ytitle("Adjusted probability of dental service use") ///
    xtitle("Socioeconomic position (quintiles)") ///
    xlabel(`=Mr[1,1]' "Q1" `=Mr[1,2]' "Q2" `=Mr[1,3]' "Q3" `=Mr[1,4]' "Q4" `=Mr[1,5]' "Q5") ///
    legend(rows(1)) name(g2015_main, replace)

matrix list r(table)

mi estimate, cmdok esampvaryok: ///
    regress uso_serviço i.SES_5##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]

local termos ""
forvalues q = 2/5 {
    forvalues g = 1/4 {
        local termos "`termos' `q'.SES_5#`g'.raça"
    }
}
mi test `termos'

mimrgns SES_5#raça, predict(xb) cmdmargins

marginsplot, xdimension(SES_5) ///
    title("PeNSE 2015 - quintil categórico") ///
    ytitle("Adjusted probability of dental service use") ///
    xtitle("Socioeconomic position (quintiles)") ///
    xlabel(1 "Q1" 2 "Q2" 3 "Q3" 4 "Q4" 5 "Q5") ///
    legend(rows(1)) name(g2015_cat, replace)

matrix list r(table)

capture drop rid_SES_tot2
mi xeq: gen double rid_SES_tot2 = rid_SES_tot^2

mi estimate, cmdok esampvaryok: ///
    regress uso_serviço c.rid_SES_tot##i.raça c.rid_SES_tot2##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]

mi test rid_SES_tot2

mi test 1.raça#c.rid_SES_tot 2.raça#c.rid_SES_tot 3.raça#c.rid_SES_tot 4.raça#c.rid_SES_tot ///
        1.raça#c.rid_SES_tot2 2.raça#c.rid_SES_tot2 3.raça#c.rid_SES_tot2 4.raça#c.rid_SES_tot2

mi estimate (SII_branca:   _b[rid_SES_tot] + _b[rid_SES_tot2]) ///
            (SII_preta:    _b[rid_SES_tot] + _b[rid_SES_tot2] + _b[1.raça#c.rid_SES_tot] + _b[1.raça#c.rid_SES_tot2]) ///
            (SII_amarela:  _b[rid_SES_tot] + _b[rid_SES_tot2] + _b[2.raça#c.rid_SES_tot] + _b[2.raça#c.rid_SES_tot2]) ///
            (SII_parda:    _b[rid_SES_tot] + _b[rid_SES_tot2] + _b[3.raça#c.rid_SES_tot] + _b[3.raça#c.rid_SES_tot2]) ///
            (SII_indigena: _b[rid_SES_tot] + _b[rid_SES_tot2] + _b[4.raça#c.rid_SES_tot] + _b[4.raça#c.rid_SES_tot2]) ///
            (Dif_preta:    _b[1.raça#c.rid_SES_tot] + _b[1.raça#c.rid_SES_tot2]) ///
            (Dif_amarela:  _b[2.raça#c.rid_SES_tot] + _b[2.raça#c.rid_SES_tot2]) ///
            (Dif_parda:    _b[3.raça#c.rid_SES_tot] + _b[3.raça#c.rid_SES_tot2]) ///
            (Dif_indigena: _b[4.raça#c.rid_SES_tot] + _b[4.raça#c.rid_SES_tot2]), ///
    cmdok esampvaryok: regress uso_serviço c.rid_SES_tot##i.raça c.rid_SES_tot2##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]

mi estimate, eform post cmdok esampvaryok: ///
    poisson uso_serviço c.rid_SES_tot##i.raça c.rid_SES_tot2##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]
mi test 1.raça#c.rid_SES_tot 2.raça#c.rid_SES_tot 3.raça#c.rid_SES_tot 4.raça#c.rid_SES_tot ///
        1.raça#c.rid_SES_tot2 2.raça#c.rid_SES_tot2 3.raça#c.rid_SES_tot2 4.raça#c.rid_SES_tot2

lincom _b[rid_SES_tot] + _b[rid_SES_tot2], eform
lincom _b[rid_SES_tot] + _b[rid_SES_tot2] + _b[1.raça#c.rid_SES_tot] + _b[1.raça#c.rid_SES_tot2], eform
lincom _b[rid_SES_tot] + _b[rid_SES_tot2] + _b[2.raça#c.rid_SES_tot] + _b[2.raça#c.rid_SES_tot2], eform
lincom _b[rid_SES_tot] + _b[rid_SES_tot2] + _b[3.raça#c.rid_SES_tot] + _b[3.raça#c.rid_SES_tot2], eform
lincom _b[rid_SES_tot] + _b[rid_SES_tot2] + _b[4.raça#c.rid_SES_tot] + _b[4.raça#c.rid_SES_tot2], eform

lincom _b[1.raça#c.rid_SES_tot] + _b[1.raça#c.rid_SES_tot2], eform
lincom _b[2.raça#c.rid_SES_tot] + _b[2.raça#c.rid_SES_tot2], eform
lincom _b[3.raça#c.rid_SES_tot] + _b[3.raça#c.rid_SES_tot2], eform
lincom _b[4.raça#c.rid_SES_tot] + _b[4.raça#c.rid_SES_tot2], eform

capture drop idade_cat_agrupado
capture label drop idade_cat_agrupado

mi xeq: gen byte idade_cat_agrupado = .
mi xeq: replace idade_cat_agrupado = 0 if idade_cat == 0
mi xeq: replace idade_cat_agrupado = 1 if inlist(idade_cat, 1, 2)
mi xeq: replace idade_cat_agrupado = 2 if idade_cat == 3

label define idade_cat_agrupado 0 "<13" 1 "13 a 17" 2 ">=18"
label values idade_cat_agrupado idade_cat_agrupado

mi xeq 1: tab idade_cat_agrupado
mi xeq 1: tab idade_cat idade_cat_agrupado

foreach v in SES_5_idade tot_peso_idade peso_SES_idade F_SES_idade rid_SES_idade {
    capture drop `v'
}

mi xeq: xtile SES_5_idade = fator_ses if idade_cat_agrupado==1 [aw=peso], nq(5)
mi xeq: egen tot_peso_idade = total(peso1) if idade_cat_agrupado==1
mi xeq: egen peso_SES_idade = total(peso1) if idade_cat_agrupado==1, by(SES_5_idade)
mi xeq: cumul SES_5_idade [aw=peso1] if idade_cat_agrupado==1, gen(F_SES_idade) equal
mi xeq: gen rid_SES_idade = F_SES_idade - (peso_SES_idade/tot_peso_idade)/2

mi xeq 1: bysort SES_5_idade: sum rid_SES_idade if idade_cat_agrupado==1
mi estimate, cmdok esampvaryok: mean rid_SES_idade [pw=peso1] if idade_cat_agrupado==1, over(SES_5_idade)

mi estimate, cmdok: siilogit SES_5_idade uso_serviço if idade_cat_agrupado==1 [w=peso1], nograph
mi estimate, cmdok: siilogit SES_5_idade uso_serviço if idade_cat_agrupado==1 [w=peso1], nograph rii

mi estimate, cmdok esampvaryok: regress uso_serviço rid_SES_idade if idade_cat_agrupado==1 [pw=peso1]
mi estimate, eform cmdok esampvaryok: poisson uso_serviço rid_SES_idade if idade_cat_agrupado==1 [pw=peso1]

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

lincom _b[rid_SES_idade], eform
lincom _b[rid_SES_idade] + _b[1.raça#c.rid_SES_idade], eform
lincom _b[rid_SES_idade] + _b[2.raça#c.rid_SES_idade], eform
lincom _b[rid_SES_idade] + _b[3.raça#c.rid_SES_idade], eform
lincom _b[rid_SES_idade] + _b[4.raça#c.rid_SES_idade], eform

lincom _b[1.raça#c.rid_SES_idade], eform
lincom _b[2.raça#c.rid_SES_idade], eform
lincom _b[3.raça#c.rid_SES_idade], eform
lincom _b[4.raça#c.rid_SES_idade], eform

capture drop amostra_obs
mi xeq 0: gen byte amostra_obs = !missing(SES_5, uso_serviço, peso1)
mi xeq 0: tab amostra_obs

foreach v in tot_peso_obs peso_SES_obs F_SES_obs rid_SES_obs {
    capture drop `v'
}
mi xeq 0: egen tot_peso_obs = total(peso1) if amostra_obs==1
mi xeq 0: egen peso_SES_obs = total(peso1) if amostra_obs==1, by(SES_5)
mi xeq 0: cumul SES_5 [aw=peso1] if amostra_obs==1, gen(F_SES_obs) equal
mi xeq 0: gen rid_SES_obs = F_SES_obs - (peso_SES_obs/tot_peso_obs)/2

mi xeq 0: siilogit SES_5 uso_serviço [w=peso1], nograph
mi xeq 0: siilogit SES_5 uso_serviço [w=peso1], nograph rii
mi xeq 0: regress uso_serviço rid_SES_obs [pw=peso1]
mi xeq 0: poisson uso_serviço rid_SES_obs [pw=peso1], irr

mi xeq 0: regress uso_serviço c.rid_SES_obs##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]
test 1.raça#c.rid_SES_obs 2.raça#c.rid_SES_obs 3.raça#c.rid_SES_obs 4.raça#c.rid_SES_obs

lincom _b[rid_SES_obs]
lincom _b[rid_SES_obs] + _b[1.raça#c.rid_SES_obs]
lincom _b[rid_SES_obs] + _b[2.raça#c.rid_SES_obs]
lincom _b[rid_SES_obs] + _b[3.raça#c.rid_SES_obs]
lincom _b[rid_SES_obs] + _b[4.raça#c.rid_SES_obs]

mi xeq 0: poisson uso_serviço c.rid_SES_obs##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]
test 1.raça#c.rid_SES_obs 2.raça#c.rid_SES_obs 3.raça#c.rid_SES_obs 4.raça#c.rid_SES_obs

lincom _b[rid_SES_obs], eform
lincom _b[rid_SES_obs] + _b[1.raça#c.rid_SES_obs], eform
lincom _b[rid_SES_obs] + _b[2.raça#c.rid_SES_obs], eform
lincom _b[rid_SES_obs] + _b[3.raça#c.rid_SES_obs], eform
lincom _b[rid_SES_obs] + _b[4.raça#c.rid_SES_obs], eform

lincom _b[1.raça#c.rid_SES_obs], eform
lincom _b[2.raça#c.rid_SES_obs], eform
lincom _b[3.raça#c.rid_SES_obs], eform
lincom _b[4.raça#c.rid_SES_obs], eform

capture drop SES_5_maior2
capture drop SES_5_maior2
mi xeq: generate SES_5_maior2 = SES_5

mi xeq 1/40: replace SES_5_maior2 = SES_5_maior2 + 1 if miss_SES==1 & SES_5_maior2 < 5

mi xeq 1: tab SES_5 SES_5_maior2

foreach v in tot_peso_maior2 peso_SES_maior2 F_SES_maior2 rid_SES_maior2 {
    capture drop `v'
}
mi xeq: egen tot_peso_maior2 = total(peso1)
mi xeq: egen peso_SES_maior2 = total(peso1), by(SES_5_maior2)
mi xeq: cumul SES_5_maior2 [aw=peso1], gen(F_SES_maior2) equal
mi xeq: gen rid_SES_maior2 = F_SES_maior2 - (peso_SES_maior2/tot_peso_maior2)/2

mi xeq 1: bysort SES_5_maior2: sum rid_SES_maior2

mi estimate, cmdok: siilogit SES_5_maior uso_serviço if idade_cat==0 [w=peso1], nograph
mi estimate: regress uso_serviço rid_SES_maior2 if idade_cat==0 [pw=peso1]

mi estimate, cmdok esampvaryok: ///
    regress uso_serviço c.rid_SES_maior2##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]
mi test 1.raça#c.rid_SES_maior2 2.raça#c.rid_SES_maior2 3.raça#c.rid_SES_maior2 4.raça#c.rid_SES_maior2

mi estimate (SII_branca:   _b[rid_SES_maior2]) ///
            (SII_preta:    _b[rid_SES_maior2] + _b[1.raça#c.rid_SES_maior2]) ///
            (SII_amarela:  _b[rid_SES_maior2] + _b[2.raça#c.rid_SES_maior2]) ///
            (SII_parda:    _b[rid_SES_maior2] + _b[3.raça#c.rid_SES_maior2]) ///
            (SII_indigena: _b[rid_SES_maior2] + _b[4.raça#c.rid_SES_maior2]), ///
    cmdok esampvaryok: regress uso_serviço c.rid_SES_maior2##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]

mi estimate, eform post cmdok esampvaryok: ///
    poisson uso_serviço c.rid_SES_maior2##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]
mi test 1.raça#c.rid_SES_maior2 2.raça#c.rid_SES_maior2 3.raça#c.rid_SES_maior2 4.raça#c.rid_SES_maior2

lincom _b[rid_SES_maior2], eform
lincom _b[rid_SES_maior2] + _b[1.raça#c.rid_SES_maior2], eform
lincom _b[rid_SES_maior2] + _b[2.raça#c.rid_SES_maior2], eform
lincom _b[rid_SES_maior2] + _b[3.raça#c.rid_SES_maior2], eform
lincom _b[rid_SES_maior2] + _b[4.raça#c.rid_SES_maior2], eform

lincom _b[1.raça#c.rid_SES_maior2], eform
lincom _b[2.raça#c.rid_SES_maior2], eform
lincom _b[3.raça#c.rid_SES_maior2], eform
lincom _b[4.raça#c.rid_SES_maior2], eform

capture drop SES_5_menor2
capture drop SES_5_menor2
mi xeq: generate SES_5_menor2 = SES_5

mi xeq 1/40: replace SES_5_menor2 = SES_5_menor2 - 1 if miss_SES==1 & SES_5_menor2 > 1

mi xeq 1: tab SES_5 SES_5_menor2

foreach v in tot_peso_menor2 peso_SES_menor2 F_SES_menor2 rid_SES_menor2 {
    capture drop `v'
}
mi xeq: egen tot_peso_menor2 = total(peso1)
mi xeq: egen peso_SES_menor2 = total(peso1), by(SES_5_menor2)
mi xeq: cumul SES_5_menor2 [aw=peso1], gen(F_SES_menor2) equal
mi xeq: gen rid_SES_menor2 = F_SES_menor2 - (peso_SES_menor2/tot_peso_menor2)/2

mi xeq 1: bysort SES_5_menor2: sum rid_SES_menor2

mi estimate, cmdok: siilogit SES_5_menor uso_serviço if idade_cat==0 [w=peso1], nograph
mi estimate: regress uso_serviço rid_SES_menor2 if idade_cat==0 [pw=peso1]

mi estimate, cmdok esampvaryok: ///
    regress uso_serviço c.rid_SES_menor2##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]
mi test 1.raça#c.rid_SES_menor2 2.raça#c.rid_SES_menor2 3.raça#c.rid_SES_menor2 4.raça#c.rid_SES_menor2

mi estimate (SII_branca:   _b[rid_SES_menor2]) ///
            (SII_preta:    _b[rid_SES_menor2] + _b[1.raça#c.rid_SES_menor2]) ///
            (SII_amarela:  _b[rid_SES_menor2] + _b[2.raça#c.rid_SES_menor2]) ///
            (SII_parda:    _b[rid_SES_menor2] + _b[3.raça#c.rid_SES_menor2]) ///
            (SII_indigena: _b[rid_SES_menor2] + _b[4.raça#c.rid_SES_menor2]), ///
    cmdok esampvaryok: regress uso_serviço c.rid_SES_menor2##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]

mi estimate, eform post cmdok esampvaryok: ///
    poisson uso_serviço c.rid_SES_menor2##i.raça i.idade_cat i.sexo i.regiao [pw=peso1]
mi test 1.raça#c.rid_SES_menor2 2.raça#c.rid_SES_menor2 3.raça#c.rid_SES_menor2 4.raça#c.rid_SES_menor2

lincom _b[rid_SES_menor2], eform
lincom _b[rid_SES_menor2] + _b[1.raça#c.rid_SES_menor2], eform
lincom _b[rid_SES_menor2] + _b[2.raça#c.rid_SES_menor2], eform
lincom _b[rid_SES_menor2] + _b[3.raça#c.rid_SES_menor2], eform
lincom _b[rid_SES_menor2] + _b[4.raça#c.rid_SES_menor2], eform

lincom _b[1.raça#c.rid_SES_menor2], eform
lincom _b[2.raça#c.rid_SES_menor2], eform
lincom _b[3.raça#c.rid_SES_menor2], eform
lincom _b[4.raça#c.rid_SES_menor2], eform

mi svyset escola [pweight=peso1], strata(estrato_exp) vce(linearized) singleunit(certainty)
mi svyset

mi test 1.raça#c.rid_SES_tot 2.raça#c.rid_SES_tot 3.raça#c.rid_SES_tot 4.raça#c.rid_SES_tot

mi estimate (SII_branca:   _b[rid_SES_tot]) ///
            (SII_preta:    _b[rid_SES_tot] + _b[1.raça#c.rid_SES_tot]) ///
            (SII_amarela:  _b[rid_SES_tot] + _b[2.raça#c.rid_SES_tot]) ///
            (SII_parda:    _b[rid_SES_tot] + _b[3.raça#c.rid_SES_tot]) ///
            (SII_indigena: _b[rid_SES_tot] + _b[4.raça#c.rid_SES_tot]), ///
    cmdok esampvaryok: svy: regress uso_serviço c.rid_SES_tot##i.raça i.idade_cat i.sexo i.regiao

mi estimate, post cmdok esampvaryok: ///
    svy: regress uso_serviço c.rid_SES_tot##i.raça i.idade_cat i.sexo i.regiao
display "=== R23 SII 2015 SVY: e(b) e e(V) do modelo de interação ==="
matrix list e(b), format(%15.10g)
matrix list e(V), format(%15.10g)

mi estimate, eform post cmdok esampvaryok: ///
    svy: poisson uso_serviço c.rid_SES_tot##i.raça i.idade_cat i.sexo i.regiao
display "=== R23 RII 2015 SVY: e(b) e e(V) do modelo de interação ==="
matrix list e(b), format(%15.10g)
matrix list e(V), format(%15.10g)

mi test 1.raça#c.rid_SES_tot 2.raça#c.rid_SES_tot 3.raça#c.rid_SES_tot 4.raça#c.rid_SES_tot

lincom _b[rid_SES_tot], eform
lincom _b[rid_SES_tot] + _b[1.raça#c.rid_SES_tot], eform
lincom _b[rid_SES_tot] + _b[2.raça#c.rid_SES_tot], eform
lincom _b[rid_SES_tot] + _b[3.raça#c.rid_SES_tot], eform
lincom _b[rid_SES_tot] + _b[4.raça#c.rid_SES_tot], eform

lincom _b[1.raça#c.rid_SES_tot], eform
lincom _b[2.raça#c.rid_SES_tot], eform
lincom _b[3.raça#c.rid_SES_tot], eform
lincom _b[4.raça#c.rid_SES_tot], eform

mi estimate, cmdok esampvaryok: svy: mean rid_SES_tot, over(SES_5)
matrix Mr = e(b_mi)
local pts ""
forvalues q = 1/5 {
    local pts "`pts' `=Mr[1,`q']'"
}
display "Ridit médio de cada quintil: `pts'"

mi estimate, cmdok esampvaryok: ///
    svy: regress uso_serviço c.rid_SES_tot##i.raça i.idade_cat i.sexo i.regiao
capture noisily mimrgns raça, at(rid_SES_tot=(`pts')) predict(xb) cmdmargins
capture noisily matrix list r(table)

mi estimate, cmdok esampvaryok: ///
    svy, subpop(if idade_cat_agrupado==1): regress uso_serviço c.rid_SES_idade##i.raça i.idade_cat i.sexo i.regiao
mi test 1.raça#c.rid_SES_idade 2.raça#c.rid_SES_idade 3.raça#c.rid_SES_idade 4.raça#c.rid_SES_idade

mi estimate (SII_branca:   _b[rid_SES_idade]) ///
            (SII_preta:    _b[rid_SES_idade] + _b[1.raça#c.rid_SES_idade]) ///
            (SII_amarela:  _b[rid_SES_idade] + _b[2.raça#c.rid_SES_idade]) ///
            (SII_parda:    _b[rid_SES_idade] + _b[3.raça#c.rid_SES_idade]) ///
            (SII_indigena: _b[rid_SES_idade] + _b[4.raça#c.rid_SES_idade]), ///
    cmdok esampvaryok: svy, subpop(if idade_cat_agrupado==1): regress uso_serviço c.rid_SES_idade##i.raça i.idade_cat i.sexo i.regiao

mi estimate, eform post cmdok esampvaryok: ///
    svy, subpop(if idade_cat_agrupado==1): poisson uso_serviço c.rid_SES_idade##i.raça i.idade_cat i.sexo i.regiao
mi test 1.raça#c.rid_SES_idade 2.raça#c.rid_SES_idade 3.raça#c.rid_SES_idade 4.raça#c.rid_SES_idade

lincom _b[rid_SES_idade], eform
lincom _b[rid_SES_idade] + _b[1.raça#c.rid_SES_idade], eform
lincom _b[rid_SES_idade] + _b[2.raça#c.rid_SES_idade], eform
lincom _b[rid_SES_idade] + _b[3.raça#c.rid_SES_idade], eform
lincom _b[rid_SES_idade] + _b[4.raça#c.rid_SES_idade], eform

lincom _b[1.raça#c.rid_SES_idade], eform
lincom _b[2.raça#c.rid_SES_idade], eform
lincom _b[3.raça#c.rid_SES_idade], eform
lincom _b[4.raça#c.rid_SES_idade], eform

mi estimate, cmdok esampvaryok: ///
    svy: regress uso_serviço c.rid_SES_maior2##i.raça i.idade_cat i.sexo i.regiao
mi test 1.raça#c.rid_SES_maior2 2.raça#c.rid_SES_maior2 3.raça#c.rid_SES_maior2 4.raça#c.rid_SES_maior2

mi estimate (SII_branca:   _b[rid_SES_maior2]) ///
            (SII_preta:    _b[rid_SES_maior2] + _b[1.raça#c.rid_SES_maior2]) ///
            (SII_amarela:  _b[rid_SES_maior2] + _b[2.raça#c.rid_SES_maior2]) ///
            (SII_parda:    _b[rid_SES_maior2] + _b[3.raça#c.rid_SES_maior2]) ///
            (SII_indigena: _b[rid_SES_maior2] + _b[4.raça#c.rid_SES_maior2]), ///
    cmdok esampvaryok: svy: regress uso_serviço c.rid_SES_maior2##i.raça i.idade_cat i.sexo i.regiao

mi estimate, eform post cmdok esampvaryok: ///
    svy: poisson uso_serviço c.rid_SES_maior2##i.raça i.idade_cat i.sexo i.regiao
mi test 1.raça#c.rid_SES_maior2 2.raça#c.rid_SES_maior2 3.raça#c.rid_SES_maior2 4.raça#c.rid_SES_maior2

lincom _b[rid_SES_maior2], eform
lincom _b[rid_SES_maior2] + _b[1.raça#c.rid_SES_maior2], eform
lincom _b[rid_SES_maior2] + _b[2.raça#c.rid_SES_maior2], eform
lincom _b[rid_SES_maior2] + _b[3.raça#c.rid_SES_maior2], eform
lincom _b[rid_SES_maior2] + _b[4.raça#c.rid_SES_maior2], eform

lincom _b[1.raça#c.rid_SES_maior2], eform
lincom _b[2.raça#c.rid_SES_maior2], eform
lincom _b[3.raça#c.rid_SES_maior2], eform
lincom _b[4.raça#c.rid_SES_maior2], eform

mi estimate, cmdok esampvaryok: ///
    svy: regress uso_serviço c.rid_SES_menor2##i.raça i.idade_cat i.sexo i.regiao
mi test 1.raça#c.rid_SES_menor2 2.raça#c.rid_SES_menor2 3.raça#c.rid_SES_menor2 4.raça#c.rid_SES_menor2

mi estimate (SII_branca:   _b[rid_SES_menor2]) ///
            (SII_preta:    _b[rid_SES_menor2] + _b[1.raça#c.rid_SES_menor2]) ///
            (SII_amarela:  _b[rid_SES_menor2] + _b[2.raça#c.rid_SES_menor2]) ///
            (SII_parda:    _b[rid_SES_menor2] + _b[3.raça#c.rid_SES_menor2]) ///
            (SII_indigena: _b[rid_SES_menor2] + _b[4.raça#c.rid_SES_menor2]), ///
    cmdok esampvaryok: svy: regress uso_serviço c.rid_SES_menor2##i.raça i.idade_cat i.sexo i.regiao

mi estimate, eform post cmdok esampvaryok: ///
    svy: poisson uso_serviço c.rid_SES_menor2##i.raça i.idade_cat i.sexo i.regiao
mi test 1.raça#c.rid_SES_menor2 2.raça#c.rid_SES_menor2 3.raça#c.rid_SES_menor2 4.raça#c.rid_SES_menor2

lincom _b[rid_SES_menor2], eform
lincom _b[rid_SES_menor2] + _b[1.raça#c.rid_SES_menor2], eform
lincom _b[rid_SES_menor2] + _b[2.raça#c.rid_SES_menor2], eform
lincom _b[rid_SES_menor2] + _b[3.raça#c.rid_SES_menor2], eform
lincom _b[rid_SES_menor2] + _b[4.raça#c.rid_SES_menor2], eform

lincom _b[1.raça#c.rid_SES_menor2], eform
lincom _b[2.raça#c.rid_SES_menor2], eform
lincom _b[3.raça#c.rid_SES_menor2], eform
lincom _b[4.raça#c.rid_SES_menor2], eform

mi xeq 0: svy, subpop(amostra_obs): regress uso_serviço c.rid_SES_obs##i.raça i.idade_cat i.sexo i.regiao
test 1.raça#c.rid_SES_obs 2.raça#c.rid_SES_obs 3.raça#c.rid_SES_obs 4.raça#c.rid_SES_obs

lincom _b[rid_SES_obs]
lincom _b[rid_SES_obs] + _b[1.raça#c.rid_SES_obs]
lincom _b[rid_SES_obs] + _b[2.raça#c.rid_SES_obs]
lincom _b[rid_SES_obs] + _b[3.raça#c.rid_SES_obs]
lincom _b[rid_SES_obs] + _b[4.raça#c.rid_SES_obs]

mi xeq 0: svy, subpop(amostra_obs): poisson uso_serviço c.rid_SES_obs##i.raça i.idade_cat i.sexo i.regiao
test 1.raça#c.rid_SES_obs 2.raça#c.rid_SES_obs 3.raça#c.rid_SES_obs 4.raça#c.rid_SES_obs

lincom _b[rid_SES_obs], eform
lincom _b[rid_SES_obs] + _b[1.raça#c.rid_SES_obs], eform
lincom _b[rid_SES_obs] + _b[2.raça#c.rid_SES_obs], eform
lincom _b[rid_SES_obs] + _b[3.raça#c.rid_SES_obs], eform
lincom _b[rid_SES_obs] + _b[4.raça#c.rid_SES_obs], eform

lincom _b[1.raça#c.rid_SES_obs], eform
lincom _b[2.raça#c.rid_SES_obs], eform
lincom _b[3.raça#c.rid_SES_obs], eform
lincom _b[4.raça#c.rid_SES_obs], eform

estimates clear
capture constraint drop _all

preserve
mi extract 0, clear
keep if inlist(raça,0,1,3)
count
tab raça

gsem (empregada_domestica <- SES_inv, logit) (n_banheiro <- SES_inv)       ///
     (tipo_escola <- SES_inv, logit) (escolaridade_mae <- SES_inv, ologit) ///
     (carro <- SES_inv, logit) (computador <- SES_inv, logit)              ///
     (internet <- SES_inv, logit) (celular <- SES_inv, logit),             ///
     latent(SES_inv) group(raça) ginvariant(none) means(SES_inv@0)         ///
     iterate(200) difficult nolog
estimates store configural
matrix bconf = e(b)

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
matrix bmet = e(b)

local k = 15
local ind2 "empregada_domestica n_banheiro tipo_escola carro computador internet celular"
foreach v of local ind2 {
    foreach g in 1 3 {
        constraint define `k' [`v']`g'.raça = [`v']0bn.raça
        local ++k
    }
}
foreach c in 1 2 3 4 5 6 {
    foreach g in 1 3 {
        constraint define `k' [/escolaridade_mae]`g'.raça#c.cut`c' = [/escolaridade_mae]0bn.raça#c.cut`c'
        local ++k
    }
}
local n_total = `k' - 1
constraint define 100 [/]mean(SES_inv)#0bn.raça = 0

gsem (empregada_domestica <- SES_inv, logit) (n_banheiro <- SES_inv)       ///
     (tipo_escola <- SES_inv, logit) (escolaridade_mae <- SES_inv, ologit) ///
     (carro <- SES_inv, logit) (computador <- SES_inv, logit)              ///
     (internet <- SES_inv, logit) (celular <- SES_inv, logit),             ///
     latent(SES_inv) group(raça) ginvariant(none)                          ///
     constraints(1/`n_total' 100) from(bmet, skip) iterate(300) difficult nolog
estimates store escalar

di _n "=== Configural x Metric ==="
lrtest configural metrico
di _n "=== Metric x Scalar ==="
lrtest metrico escalar
estimates stats configural metrico escalar

gsem (computador <- SES_inv, logit) (empregada_domestica <- SES_inv, logit) ///
     (n_banheiro <- SES_inv) (tipo_escola <- SES_inv, logit)                ///
     (escolaridade_mae <- SES_inv, ologit) (carro <- SES_inv, logit)        ///
     (internet <- SES_inv, logit) (celular <- SES_inv, logit),              ///
     latent(SES_inv) group(raça) ginvariant(none) means(SES_inv@0)          ///
     iterate(300) difficult nolog
estimates store configural_b
matrix bconfb = e(b)

local k = 201
foreach v in n_banheiro tipo_escola escolaridade_mae carro internet celular {
    foreach g in 1 3 {
        constraint define `k' [`v']`g'.raça#c.SES_inv = [`v']0bn.raça#c.SES_inv
        local ++k
    }
}

gsem (computador <- SES_inv, logit) (empregada_domestica <- SES_inv, logit) ///
     (n_banheiro <- SES_inv) (tipo_escola <- SES_inv, logit)                ///
     (escolaridade_mae <- SES_inv, ologit) (carro <- SES_inv, logit)        ///
     (internet <- SES_inv, logit) (celular <- SES_inv, logit),              ///
     latent(SES_inv) group(raça) ginvariant(none) means(SES_inv@0)          ///
     constraints(201/212) from(bconfb, skip) iterate(300) difficult nolog
estimates store metrico_parcial

di _n "=== Configural x Metric parcial ==="
lrtest configural_b metrico_parcial
di _n "=== Metric parcial x Metric ==="
lrtest metrico_parcial metrico
estimates stats configural configural_b metrico metrico_parcial escalar

restore

log close
