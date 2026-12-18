********************************************************************
* SB BRASIL 2003 x 2010 x 2023 — ANÁLISES DE SENSIBILIDADE
* Desigualdades interseccionais na cárie não tratada (15-19 anos)
*
* Base: sbbrasil_harmonizado_2003_2010_2023.dta
* Roda DEPOIS da sintaxe principal (usa a mesma pasta e a mesma base).
* Compatível com Stata 14.
*
* Blocos:
*  A. Corte de renda harmonizado entre os anos (<= R$500 em 2010)
*  B. Variáveis do desenho amostral como covariáveis
*  C. Componentes da necessidade complexa + definição alternativa
*  D. MAIHDA (análise complementar)
*  E. Imputação múltipla da renda em 2023   <- o bloco mais demorado
*
* POR QUE O BLOCO A É O MAIS IMPORTANTE
* Em 2010 a renda só existe em faixas. A faixa 2 termina em R$500 e o
* salário mínimo era R$510, então quem ganhava exatamente 1 SM em 2010
* caiu na faixa "R$501-1.500", isto é, em ">1 SM". Em 2003 e 2023, quem
* ganhava exatamente 1 SM ficou em "<=1 SM". Em 2003, isso é muita gente:
* 1.747 adolescentes (10,6%) com renda igual a R$240. Por isso o grupo
* de baixa renda tem 35% em 2003, 16% em 2010 e 31% em 2023.
* O corte harmonizado usa o mesmo limite nos três anos:
* renda <= 500/510 SM (= 0,98 SM). Com ele, a proporção ponderada de
* baixa renda é 24,5% (2003), 16,2% (2010) e 27,3% (2023) (bloco A.2).
********************************************************************

clear all
set more off
version 14

cd "C:/caminho/da/pasta/do/projeto"   // ajuste para a pasta onde está a base
use "sbbrasil_harmonizado_2003_2010_2023.dta", clear

capture log close
log using "log_analises_sensibilidade.smcl", replace

* Limpa resultados guardados de rodadas anteriores (se a base foi salva
* depois da sintaxe principal, essas variáveis vêm junto)
capture drop _est_*


********************************************************************
* 0. PREPARAÇÃO (igual à sintaxe principal)
********************************************************************

capture drop peso_desc
bysort ano: egen double soma_peso = total(peso)
bysort ano: gen double n_ano = _N
gen double peso_desc = cond(ano == 2003, 1, peso * n_ano / soma_peso)
drop soma_peso n_ano
svyset upa [pweight = peso_desc], strata(estrato) singleunit(centered)

capture drop rdpc_dec
gen double rdpc_dec = rdpc_percentil * 10

* Programa auxiliar: variância do intercepto aleatório de um nível,
* funcionando com menbreg/melogit (Stata 14 e 15+) e mixed.
capture program drop pegavar
program define pegavar, rclass
    args nivel
    tempname v
    capture scalar `v' = _b[var(_cons[`nivel']):_cons]
    if _rc capture scalar `v' = _b[/var(_cons[`nivel'])]
    if _rc capture scalar `v' = exp(2 * _b[lns1_1_1:_cons])
    if _rc capture scalar `v' = exp(2 * _b[/lns1_1_1])
    if _rc {
        display as error "Não encontrei a variância de `nivel' em e(b)"
        exit 111
    }
    return scalar v = `v'
end


********************************************************************
* A. CORTE DE RENDA HARMONIZADO ENTRE OS ANOS
********************************************************************

* A.1 Nova variável de baixa renda (mesmo limite nos três anos)
gen byte baixa_renda_h = .
replace baixa_renda_h = (renda_sm <= 500/510 + 1e-9) ///
    if inlist(ano, 2003, 2023) & !missing(renda_sm)
replace baixa_renda_h = (renda_faixa_2010 <= 2) ///
    if ano == 2010 & !missing(renda_faixa_2010)
label variable baixa_renda_h "Baixa renda harmonizada (<= 0,98 SM nos 3 anos)"

* Conferência: quem muda de grupo (esperado: só quem tem renda em
* (0,98; 1] SM em 2003 e 2023; ninguém em 2010)
tab baixa_renda baixa_renda_h if amostra_modelo == 1, missing
tab ano if baixa_renda == 1 & baixa_renda_h == 0 & amostra_modelo == 1

* Grupos interseccionais e Jeopardy com o novo corte
* (mesma codificação: 1 = homem branco >1 SM ... 8 = mulher negra <=1 SM)
gen byte grupo_h = 1 + 2*vuln_raca + baixa_renda_h + 4*sexo ///
    if !missing(vuln_raca, baixa_renda_h)
label values grupo_h grupo_interseccional
gen byte jeopardy_h = sexo + vuln_raca + baixa_renda_h ///
    if !missing(vuln_raca, baixa_renda_h)

* Conferência da codificação (deve ser 100% igual onde o corte não muda)
count if grupo_h != grupo_interseccional & baixa_renda == baixa_renda_h ///
    & amostra_modelo == 1

* A.2 Proporção de baixa renda por ano (ponderada, para a Tabela 1/apêndice)
svy: tab baixa_renda   ano, col percent ci
svy: tab baixa_renda_h ano, col percent ci

* A.3 Dentes cariados: grupo x ano com o corte harmonizado
menbreg dentes_cariados ib1.grupo_h##i.ano c.idade c.rdpc_dec ///
    if amostra_modelo == 1 || mun_ano:, irr
testparm i.grupo_h#i.ano
forvalues g = 2/8 {
    display as result _n "== [Corte harmonizado] Grupo `g' vs ref.: 2003, 2010, 2023 =="
    lincom `g'.grupo_h, irr
    lincom `g'.grupo_h + `g'.grupo_h#2010.ano, irr
    lincom `g'.grupo_h + `g'.grupo_h#2023.ano, irr
}

* A.4 Necessidade complexa: grupo x ano com o corte harmonizado
melogit necessidade_complexa ib1.grupo_h##i.ano c.idade c.rdpc_dec ///
    if amostra_modelo == 1 || mun_ano:, or
testparm i.grupo_h#i.ano
forvalues g = 2/8 {
    display as result _n "== [Corte harmonizado] Grupo `g' vs ref. (OR): 2003, 2010, 2023 =="
    lincom `g'.grupo_h, or
    lincom `g'.grupo_h + `g'.grupo_h#2010.ano, or
    lincom `g'.grupo_h + `g'.grupo_h#2023.ano, or
}

* A.5 Jeopardy x ano com o corte harmonizado (Figura 1)
menbreg dentes_cariados i.jeopardy_h##i.ano c.idade c.rdpc_dec ///
    if amostra_modelo == 1 || mun_ano:, irr
testparm i.jeopardy_h#i.ano
forvalues j = 1/3 {
    display as result _n "== [Corte harmonizado] `j' vulnerabilidade(s) vs 0: 2003, 2010, 2023 =="
    lincom `j'.jeopardy_h, irr
    lincom `j'.jeopardy_h + `j'.jeopardy_h#2010.ano, irr
    lincom `j'.jeopardy_h + `j'.jeopardy_h#2023.ano, irr
}


********************************************************************
* B. VARIÁVEIS DO DESENHO AMOSTRAL COMO COVARIÁVEIS
* Os modelos multiníveis não usam pesos. A saída usual é ajustar pelas
* variáveis que definem a estratificação: macrorregião e capital/interior
* (estratos de 2003 = região x porte; domínios de 2010 = capitais e
* interior por região).
********************************************************************

menbreg dentes_cariados ib1.grupo_interseccional##i.ano c.idade c.rdpc_dec ///
    i.regiao i.capital if amostra_modelo == 1 || mun_ano:, irr
testparm i.grupo_interseccional#i.ano
forvalues g = 2/8 {
    display as result _n "== [+ região e capital] Grupo `g' vs ref.: 2003, 2010, 2023 =="
    lincom `g'.grupo_interseccional, irr
    lincom `g'.grupo_interseccional + `g'.grupo_interseccional#2010.ano, irr
    lincom `g'.grupo_interseccional + `g'.grupo_interseccional#2023.ano, irr
}

melogit necessidade_complexa ib1.grupo_interseccional##i.ano c.idade c.rdpc_dec ///
    i.regiao i.capital if amostra_modelo == 1 || mun_ano:, or
testparm i.grupo_interseccional#i.ano


********************************************************************
* C. NECESSIDADE COMPLEXA — COMPONENTES E DEFINIÇÃO ALTERNATIVA
********************************************************************

* C.1 Prevalência de cada componente por ano (para o apêndice)
gen byte tem_2superf = (nt_2superf  > 0) if !missing(nt_2superf)
gen byte tem_pulpar  = (nt_pulpar   > 0) if !missing(nt_pulpar)
gen byte tem_extrac  = (nt_extracao > 0) if !missing(nt_extracao)
label variable tem_2superf "Necessidade de restauração >=2 superfícies"
label variable tem_pulpar  "Necessidade de tratamento pulpar + restauração"
label variable tem_extrac  "Necessidade de extração"

* Na população toda
foreach v in tem_2superf tem_pulpar tem_extrac {
    svy: proportion `v', over(ano)
}
* Entre quem tem necessidade complexa (o que "puxa" o desfecho em cada ano)
foreach v in tem_2superf tem_pulpar tem_extrac {
    svy, subpop(if necessidade_complexa == 1): proportion `v', over(ano)
}
* Por grupo interseccional e ano (só os dois extremos interessam no texto)
svy, subpop(amostra_intersec): proportion tem_pulpar, ///
    over(ano grupo_interseccional)
svy, subpop(amostra_intersec): proportion tem_extrac, ///
    over(ano grupo_interseccional)

* C.2 Definição alternativa mais restrita: só pulpar ou extração
* (lesões que já atingiram a polpa ou dente sem tratamento possível;
* conversa com o desfecho de consequências pulpares de de Souza 2026)
gen byte nec_grave = (nt_pulpar > 0 | nt_extracao > 0) ///
    if !missing(nt_pulpar, nt_extracao)
label variable nec_grave "Necessidade grave: tratamento pulpar ou extração"
svy: tab nec_grave ano, col percent ci

melogit nec_grave ib1.grupo_interseccional c.idade i.ano c.rdpc_dec ///
    if amostra_modelo == 1 || mun_ano:, or
melogit nec_grave ib1.grupo_interseccional##i.ano c.idade c.rdpc_dec ///
    if amostra_modelo == 1 || mun_ano:, or
testparm i.grupo_interseccional#i.ano
forvalues g = 2/8 {
    display as result _n "== [Necessidade grave] Grupo `g' vs ref. (OR): 2003, 2010, 2023 =="
    lincom `g'.grupo_interseccional, or
    lincom `g'.grupo_interseccional + `g'.grupo_interseccional#2010.ano, or
    lincom `g'.grupo_interseccional + `g'.grupo_interseccional#2023.ano, or
}


********************************************************************
* D. MAIHDA (ANÁLISE COMPLEMENTAR)
* Estratos = sexo x raça/cor x renda x ano = 24 estratos.
* Modelo nulo: só o intercepto aleatório do estrato.
* Modelo ajustado: + efeitos principais (sexo, raça/cor, renda, ano)
*   + idade e renda municipal.
* VPC = quanto da variação total está entre estratos.
* PCV = quanto da variância entre estratos os efeitos principais
*   explicam. PCV perto de 100% = desigualdades "aditivas" (acúmulo),
*   coerente com o RERI nulo. O que sobra são os efeitos de interação,
*   vistos nos resíduos de cada estrato.
* Observação: o município não entra aqui (estrato e município são
* cruzados; o modelo cruzado no Stata 14 é muito lento). Isso é
* comum em MAIHDA e pode ser dito no apêndice.
********************************************************************

egen maihda = group(grupo_interseccional ano) if amostra_modelo == 1
label variable maihda "Estrato MAIHDA (grupo interseccional x ano)"
tab maihda

* D.1 Necessidade complexa (logística: VPC na escala latente)
melogit necessidade_complexa if amostra_modelo == 1 || maihda:
estat icc
pegavar maihda
scalar v0_lg = r(v)

melogit necessidade_complexa i.sexo i.vuln_raca i.baixa_renda i.ano ///
    c.idade c.rdpc_dec if amostra_modelo == 1 || maihda:, or
estat icc
pegavar maihda
scalar v1_lg = r(v)
display as result "Necessidade complexa — PCV = " %5.1f 100*(v0_lg - v1_lg)/v0_lg "%"

predict u_lg, reffects reses(se_u_lg)

* D.2 Dentes cariados (binomial negativa: reportar PCV)
menbreg dentes_cariados if amostra_modelo == 1 || maihda:
pegavar maihda
scalar v0_nb = r(v)

menbreg dentes_cariados i.sexo i.vuln_raca i.baixa_renda i.ano ///
    c.idade c.rdpc_dec if amostra_modelo == 1 || maihda:, irr
pegavar maihda
scalar v1_nb = r(v)
display as result "Dentes cariados (NB) — PCV = " %5.1f 100*(v0_nb - v1_nb)/v0_nb "%"

predict u_nb, reffects reses(se_u_nb)

* D.3 Dentes cariados em escala linear (VPC direto, como apoio)
mixed dentes_cariados if amostra_modelo == 1 || maihda:, reml
estat icc
pegavar maihda
scalar v0_lin = r(v)
mixed dentes_cariados i.sexo i.vuln_raca i.baixa_renda i.ano ///
    c.idade c.rdpc_dec if amostra_modelo == 1 || maihda:, reml
estat icc
pegavar maihda
scalar v1_lin = r(v)
display as result "Dentes cariados (linear) — PCV = " %5.1f 100*(v0_lin - v1_lin)/v0_lin "%"

* D.4 Estratos com efeito de interação (resíduo do estrato fora de +-1,96 EP)
preserve
keep if amostra_modelo == 1
collapse (first) grupo_interseccional ano u_nb se_u_nb u_lg se_u_lg ///
    (count) n = dentes_cariados, by(maihda)
gen z_nb = u_nb / se_u_nb
gen z_lg = u_lg / se_u_lg
format u_nb se_u_nb u_lg se_u_lg z_nb z_lg %6.3f
list grupo_interseccional ano n u_nb se_u_nb z_nb u_lg se_u_lg z_lg, ///
    sepby(ano) noobs abbreviate(20)
display as result "Estratos com interação (|z| > 1,96):"
list grupo_interseccional ano u_nb z_nb u_lg z_lg ///
    if abs(z_nb) > 1.96 | abs(z_lg) > 1.96, noobs abbreviate(20)
restore


********************************************************************
* E. IMPUTAÇÃO MÚLTIPLA DA RENDA EM 2023
*
* - Só a renda de 2023 é imputada (37,7% ausente). Em 2003 e 2010 a
*   ausência é pequena e esses casos seguem excluídos, como antes.
* - Amostra: exame válido, branca/negra, idade, renda municipal e
*   desfechos completos -> 2003 e 2010 iguais à amostra_modelo;
*   2023 passa de 4.892 para 7.825 adolescentes (2.933 imputados).
* - Modelo de imputação: baixa_renda com sexo x raça/cor, idade,
*   região, capital, renda municipal, OS DOIS DESFECHOS e as variáveis
*   auxiliares de 2023 (bens, escolaridade, Bolsa Família, pessoas no
*   domicílio). Os desfechos PRECISAM estar no modelo de imputação.
* - As auxiliares também têm ~10% de ausência entre quem não tem
*   renda, por isso entram como imputadas na mesma cadeia.
* - 20 imputações. ATENÇÃO: cada modelo do mi estimate roda 20
*   multiníveis; pode levar horas no Stata 14. Rode este bloco por
*   último, de preferência à noite.
********************************************************************

gen byte amostra_mi = exame_valido == 1 & ///
    !missing(idade, rdpc_dec, vuln_raca, dentes_cariados, necessidade_complexa)
replace amostra_mi = 0 if inlist(ano, 2003, 2010) & missing(baixa_renda)
tab ano amostra_mi
tab ano amostra_modelo if amostra_mi == 1
count if ano == 2023 & amostra_mi == 1 & missing(baixa_renda)   // a imputar

* Variáveis só para a imputação
gen byte nec_cx = necessidade_complexa

mi set flong
mi register imputed baixa_renda aux23_bolsafamilia aux23_computador ///
    aux23_maqlavarroupa aux23_internet aux23_escolaridade aux23_carros ///
    aux23_pessoas_dom
mi register regular sexo vuln_raca idade regiao capital rdpc_dec ///
    dentes_cariados nec_cx

mi impute chained ///
    (logit, augment) baixa_renda aux23_bolsafamilia aux23_computador ///
        aux23_maqlavarroupa aux23_internet ///
    (ologit, augment) aux23_escolaridade aux23_carros ///
    (pmm, knn(5)) aux23_pessoas_dom ///
    = i.sexo##i.vuln_raca c.idade i.regiao i.capital c.rdpc_dec ///
      c.dentes_cariados i.nec_cx ///
    if ano == 2023 & amostra_mi == 1, add(20) rseed(20261218) dots

* Conferência: proporção de baixa renda observada x imputada em 2023
mi xeq 0: tab baixa_renda if ano == 2023 & amostra_mi == 1
mi xeq 1 2 3: tab baixa_renda if ano == 2023 & amostra_mi == 1

* Grupos e Jeopardy recalculados em cada imputação
mi passive: gen byte grupo_mi = 1 + 2*vuln_raca + baixa_renda + 4*sexo
mi passive: gen byte jeopardy_mi = sexo + vuln_raca + baixa_renda

* E.1 Dentes cariados: grupo x ano
mi estimate, cmdok post irr: menbreg dentes_cariados ib1.grupo_mi##i.ano ///
    c.idade c.rdpc_dec if amostra_mi == 1 || mun_ano:
estimates store mi_nb
forvalues g = 2/8 {
    display as result _n "== [Imputação] Grupo `g' vs ref.: 2003, 2010, 2023 =="
    lincom `g'.grupo_mi, irr
    lincom `g'.grupo_mi + `g'.grupo_mi#2010.ano, irr
    lincom `g'.grupo_mi + `g'.grupo_mi#2023.ano, irr
}
* Teste conjunto da interação (Wald com a variância combinada de Rubin)
estimates restore mi_nb
testparm i.grupo_mi#i.ano

* E.2 Necessidade complexa: grupo x ano
mi estimate, cmdok post or: melogit necessidade_complexa ib1.grupo_mi##i.ano ///
    c.idade c.rdpc_dec if amostra_mi == 1 || mun_ano:
testparm i.grupo_mi#i.ano
forvalues g = 2/8 {
    display as result _n "== [Imputação] Grupo `g' vs ref. (OR): 2003, 2010, 2023 =="
    lincom `g'.grupo_mi, or
    lincom `g'.grupo_mi + `g'.grupo_mi#2010.ano, or
    lincom `g'.grupo_mi + `g'.grupo_mi#2023.ano, or
}

* E.3 Jeopardy x ano (Figura 1)
mi estimate, cmdok post irr: menbreg dentes_cariados i.jeopardy_mi##i.ano ///
    c.idade c.rdpc_dec if amostra_mi == 1 || mun_ano:
testparm i.jeopardy_mi#i.ano
forvalues j = 1/3 {
    display as result _n "== [Imputação] `j' vulnerabilidade(s) vs 0: 2003, 2010, 2023 =="
    lincom `j'.jeopardy_mi, irr
    lincom `j'.jeopardy_mi + `j'.jeopardy_mi#2010.ano, irr
    lincom `j'.jeopardy_mi + `j'.jeopardy_mi#2023.ano, irr
}

* E.4 Descritiva de 2023 com renda imputada (prevalência de baixa renda
* ponderada, para comparar com os 30,7% da Tabela 1)
mi svyset upa [pweight = peso_desc], strata(estrato) singleunit(centered)
mi estimate: svy, subpop(if ano == 2023 & amostra_mi == 1): ///
    proportion baixa_renda

log close

* Não salve a base depois deste do-file por cima da original: o
* mi set flong multiplica o número de linhas por 21.
