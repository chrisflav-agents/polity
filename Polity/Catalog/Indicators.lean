import Polity.Model.Indicator

/-!
# The indicator catalog

Every indicator the project tracks, with its sources. The World Bank covers nearly every country
and reaches back to 1960 for many series, so it is the default; Eurostat is used where it has what
the World Bank has not (minimum wages, poverty and deprivation rates, the government accounts) and
covers only Europe, so an indicator with only a Eurostat source is simply absent for a country
elsewhere until a source for it is added.

To add an indicator: append it here and run `polity fetch`.
-/

namespace Polity.Catalog

open Polity

private def wb (code : String) : SourceSpec := { provider := .worldBank, dataset := code }

private def es (dataset : String) (filters : List (String × String)) : SourceSpec :=
  { provider := .eurostat, dataset,
    filters := filters.toArray.map fun (key, value) => { key, value } }

/-- An OECD dataflow with the series key after the country, `.`-separated. -/
private def oecd (dataset key : String) : SourceSpec :=
  { provider := .oecd, dataset,
    filters := (key.splitOn ".").toArray.map fun value => { key := "", value } }

/-- Monthly amounts from the OECD's annualised minimum incomes, from 2002: the values before are
in Deutsche Mark. -/
private def minimumIncome (key : String) : SourceSpec :=
  { oecd "OECD.ELS.JAI,DSD_TAXBEN_IA@DF_IA" s!"GMINISJF.{key}.A" with
    fromYear := some 2002, scale := 1 / 12 }

/-- A percentile of equivalised disposable income: the top of a quantile in `ilc_di01`. -/
private def incomePercentile (id group quantile : String) : Indicator :=
  { id, name := s!"Net income, {group}",
    description := s!"The equivalised disposable income per year below which the poorer part of \
      the population lives, here the {group}, in euros (current prices).",
    category := .income, unit := "EUR per year", decimals := 0, polarity := .higherIsBetter,
    nominal := true, family := some "income-distribution", group := some group,
    sources := #[es "ilc_di01" [("quant_inc", quantile), ("statinfo", "TC"), ("unit", "EUR")]] }

/-- A percentile of gross monthly earnings of full-time employees in the Structure of Earnings
Survey, every four years; each wave is its own dataset, and the dimension of the quantile was
renamed in 2022. -/
private def earningsPercentile (id group quantile : String) : Indicator :=
  let wave (dataset dim : String) := es dataset [(dim, quantile), ("worktime", "FT"),
    ("unit", "EUR")]
  { id, name := s!"Gross monthly earnings, {group}",
    description := s!"Gross monthly earnings of full-time employees, {group}, in euros (current \
      prices). From the Structure of Earnings Survey every four years; until 2018 it covered \
      enterprises with ten employees or more, from 2022 all.",
    category := .income, unit := "EUR per month", decimals := 0, polarity := .higherIsBetter,
    nominal := true, merge := true, family := some "earnings-distribution",
    group := some group,
    sources := #[wave "earn_ses22_mdeci" "quant_inc", wave "earn_ses18_mdeci" "quantile",
      wave "earn_ses14_mdeci" "quantile", wave "earn_ses10_mdeci" "quantile",
      wave "earn_ses_mdeci" "quantile"] }

/-- The housing cost overburden rate of an income quintile. -/
private def overburden (id group quintile : String) : Indicator :=
  { id, name := s!"Housing cost overburden, {group}",
    description := s!"Share of persons in the {group} of incomes living in a household that \
      spends more than 40% of its disposable income on housing.",
    category := .housing, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter, family := some "housing-overburden", group := some group,
    sources := #[es "ilc_lvho07b" [("quant_inc", quintile), ("unit", "PC")]] }

/-- The mean share of housing costs in disposable household income of a group. -/
private def housingShare (id group threshold : String) : Indicator :=
  { id, name := s!"Housing costs as a share of income, {group}",
    description := s!"Housing costs, heating and utilities included and housing allowances \
      deducted, as a share of disposable household income, for {group}.",
    category := .housing, unit := "% of disposable income", measure := .share, bounded := true,
    polarity := .lowerIsBetter, family := some "housing-cost-share", group := some group,
    sources := #[es "ilc_mded01" [("hhcomp", "TOTAL"), ("rskpovth", threshold),
      ("unit", "PC")]] }

/-- A price index of a part of the consumer's basket (HICP). -/
private def hicp (id name description coicop : String) : Indicator :=
  { id, name, description, category := .prices, unit := "index, 2015 = 100", measure := .index,
    polarity := .neutral,
    sources := #[es "prc_hicp_aind" [("coicop", coicop), ("unit", "INX_A_AVG")]] }

def indicators : Array Indicator := #[
  -- Economy
  { id := "gdp-per-capita", name := "GDP per capita",
    description := "Gross domestic product per person in constant 2015 US dollars.",
    category := .economy, unit := "USD (2015 prices)", decimals := 0,
    polarity := .higherIsBetter, sources := #[wb "NY.GDP.PCAP.KD"] },
  { id := "gdp-per-capita-ppp", name := "GDP per capita (PPP)",
    description := "Gross domestic product per person at purchasing power parity, in constant \
      2021 international dollars: comparable across countries.",
    category := .economy, unit := "international $ (2021)", decimals := 0,
    polarity := .higherIsBetter, sources := #[wb "NY.GDP.PCAP.PP.KD"] },
  { id := "gdp-growth", name := "GDP growth",
    description := "Annual change of real gross domestic product.",
    category := .economy, unit := "%", measure := .growth, polarity := .higherIsBetter,
    sources := #[wb "NY.GDP.MKTP.KD.ZG"] },
  { id := "consumption-per-capita", name := "Household consumption per capita",
    description := "Final consumption expenditure of households and non-profits serving them, \
      per person, in constant 2015 US dollars: the closest single measure of material living \
      standards.",
    category := .economy, unit := "USD (2015 prices)", decimals := 0,
    polarity := .higherIsBetter, sources := #[wb "NE.CON.PRVT.PC.KD"] },
  -- Prices
  { id := "cpi", name := "Consumer price index",
    description := "Consumer prices, 2010 = 100. The deflator of every real-terms transform.",
    category := .prices, unit := "index, 2010 = 100", measure := .index, polarity := .neutral,
    sources := #[wb "FP.CPI.TOTL"] },
  { id := "inflation", name := "Inflation",
    description := "Annual change of consumer prices.",
    category := .prices, unit := "%", measure := .growth, polarity := .neutral,
    sources := #[wb "FP.CPI.TOTL.ZG"] },
  { id := "hicp", name := "Harmonised consumer price index",
    description := "Eurostat's harmonised index of consumer prices, 2015 = 100, comparable \
      across the EU.",
    category := .prices, unit := "index, 2015 = 100", measure := .index, polarity := .neutral,
    sources := #[es "prc_hicp_aind" [("coicop", "CP00"), ("unit", "INX_A_AVG")]] },
  { id := "house-prices", name := "House price index",
    description := "Prices of all residential dwellings bought by households, 2015 = 100.",
    category := .housing, unit := "index, 2015 = 100", measure := .index, polarity := .neutral,
    sources := #[es "prc_hpi_a" [("purchase", "TOTAL"), ("unit", "I15_A_AVG")]] },
  hicp "rent-prices" "Rents" "Consumer prices of rented housing, without heating and other \
    services." "CP041",
  hicp "food-prices" "Food prices" "Consumer prices of food and non-alcoholic beverages." "CP01",
  hicp "energy-prices" "Household energy prices" "Consumer prices of electricity, gas and other \
    fuels for the home." "CP045",
  -- Labour
  { id := "unemployment-rate", name := "Unemployment rate",
    description := "Unemployed persons as a share of the labour force (ILO definition, \
      modelled estimate).",
    category := .labour, unit := "%", measure := .share,
    bounded := true, polarity := .lowerIsBetter,
    sources := #[wb "SL.UEM.TOTL.ZS"] },
  { id := "youth-unemployment-rate", name := "Youth unemployment rate",
    description := "Unemployed persons aged 15–24 as a share of the labour force of that age.",
    category := .labour, unit := "%", measure := .share,
    bounded := true, polarity := .lowerIsBetter,
    sources := #[wb "SL.UEM.1524.ZS"] },
  { id := "employment-rate", name := "Employment rate (20–64)",
    description := "Employed persons aged 20–64 as a share of the population of that age.",
    category := .labour, unit := "%", measure := .share,
    bounded := true, polarity := .higherIsBetter,
    sources := #[es "lfsa_ergan" [("age", "Y20-64"), ("sex", "T"), ("citizen", "TOTAL"),
      ("unit", "PC")], wb "SL.EMP.TOTL.SP.ZS"] },
  { id := "female-labour-participation", name := "Female labour force participation",
    description := "Women aged 15 and over in the labour force, as a share of all women of \
      that age.",
    category := .labour, unit := "%", measure := .share,
    bounded := true, polarity := .higherIsBetter,
    sources := #[wb "SL.TLF.CACT.FE.ZS"] },
  { id := "minimum-wage", name := "Statutory minimum wage",
    description := "Monthly statutory minimum wage in euros (current prices), as published \
      twice a year.",
    category := .labour, unit := "EUR per month", decimals := 0, polarity := .higherIsBetter,
    nominal := true, sources := #[es "earn_mw_cur" [("currency", "EUR")]] },
  { id := "net-earnings", name := "Net earnings of an average worker",
    description := "Annual net earnings of a single person without children earning the \
      average wage, in euros (current prices).",
    category := .income, unit := "EUR per year", decimals := 0, polarity := .higherIsBetter,
    nominal := true, sources := #[es "earn_nt_net" [("currency", "EUR"), ("estruct", "NET"),
      ("ecase", "P1_NCH_AW100")]] },
  -- Income and inequality
  { id := "median-income", name := "Median equivalised net income",
    description := "Median disposable income per adult equivalent, in euros (current prices).",
    category := .income, unit := "EUR per year", decimals := 0, polarity := .higherIsBetter,
    nominal := true, family := some "income-distribution", group := some "median",
    sources := #[es "ilc_di03" [("age", "TOTAL"), ("sex", "T"),
      ("statinfo", "MED_EI"), ("unit", "EUR")]] },
  { id := "poverty-risk-rate", name := "At-risk-of-poverty rate",
    description := "Share of persons with an equivalised disposable income below 60% of the \
      national median.",
    category := .income, unit := "%", measure := .share,
    bounded := true, polarity := .lowerIsBetter,
    sources := #[es "ilc_li02" [("age", "TOTAL"), ("sex", "T"), ("unit", "PC"),
      ("statinfo", "MED_EI"), ("rskpovth", "B_60")]] },
  { id := "poverty-or-exclusion-rate", name := "At risk of poverty or social exclusion",
    description := "Share of persons at risk of poverty, severely materially and socially \
      deprived, or living in a household with very low work intensity (EU 2030 target \
      definition).",
    category := .income, unit := "%", measure := .share,
    bounded := true, polarity := .lowerIsBetter,
    sources := #[es "ilc_peps01n" [("age", "TOTAL"), ("sex", "T"), ("unit", "PC")]] },
  { id := "severe-deprivation-rate", name := "Severe material and social deprivation",
    description := "Share of persons who cannot afford at least seven of thirteen items \
      considered necessary for an adequate life.",
    category := .income, unit := "%", measure := .share,
    bounded := true, polarity := .lowerIsBetter,
    sources := #[es "ilc_mdsd11" [("age", "TOTAL"), ("sex", "T"), ("unit", "PC")]] },
  { id := "gini", name := "Gini index of income",
    description := "Inequality of income (0 = everyone has the same, 100 = one has all), \
      World Bank estimate.",
    category := .income, unit := "index", measure := .share,
    bounded := true, polarity := .lowerIsBetter,
    sources := #[wb "SI.POV.GINI"] },
  incomePercentile "income-p10" "10th percentile" "D1",
  incomePercentile "income-p25" "25th percentile" "Q1",
  incomePercentile "income-p75" "75th percentile" "Q3",
  incomePercentile "income-p90" "90th percentile" "D9",
  incomePercentile "income-p95" "95th percentile" "P95",
  incomePercentile "income-p99" "99th percentile" "P99",
  earningsPercentile "earnings-p10" "10th percentile" "P10",
  earningsPercentile "earnings-p50" "median" "MED",
  earningsPercentile "earnings-p90" "90th percentile" "P90",
  { id := "poverty-threshold", name := "Poverty threshold, single adult",
    description := "60% of the median equivalised disposable income: a single adult with less \
      is counted as at risk of poverty. Per month, in euros (current prices).",
    category := .income, unit := "EUR per month", decimals := 0, polarity := .neutral,
    nominal := true,
    sources := #[{ es "ilc_li01" [("hhcomp", "A1"), ("statinfo", "MED_EI"),
      ("rskpovth", "B_60"), ("unit", "EUR")] with scale := 1 / 12 }] },
  { id := "poverty-threshold-family", name := "Poverty threshold, couple with two children",
    description := "The poverty threshold for two adults with two children under 14, per month, \
      in euros (current prices).",
    category := .income, unit := "EUR per month", decimals := 0, polarity := .neutral,
    nominal := true,
    sources := #[{ es "ilc_li01" [("hhcomp", "A2_CH2_LT14"), ("statinfo", "MED_EI"),
      ("rskpovth", "B_60"), ("unit", "EUR")] with scale := 1 / 12 }] },
  -- Social protection
  { id := "standard-rate", name := "Basic benefit, single adult",
    description := "The guaranteed minimum income of a single adult without work and without \
      housing costs: Sozialhilfe until 2004, Arbeitslosengeld II from 2005, Bürgergeld from \
      2023. Rent and heating are paid on top. Per month, in euros (current prices), from the \
      OECD's tax-benefit model.",
    category := .socialProtection, unit := "EUR per month", decimals := 0,
    polarity := .higherIsBetter, nominal := true,
    sources := #[minimumIncome "XDC.S_C0.Y4_6._Z.NO"] },
  { id := "minimum-income-single", name := "Minimum income with housing, single adult",
    description := "The basic benefit of a single adult without work together with the housing \
      costs it covers, as modelled by the OECD. Per month, in euros (current prices).",
    category := .socialProtection, unit := "EUR per month", decimals := 0,
    polarity := .higherIsBetter, nominal := true,
    sources := #[minimumIncome "XDC.S_C0.Y4_6._Z.YES"] },
  { id := "minimum-income-family", name := "Minimum income with housing, couple with two children",
    description := "The minimum income of a couple without work with two children aged four and \
      six, including child benefits and housing costs, as modelled by the OECD. Per month, in \
      euros (current prices).",
    category := .socialProtection, unit := "EUR per month", decimals := 0,
    polarity := .higherIsBetter, nominal := true,
    sources := #[minimumIncome "XDC.C_C2.Y4_6._Z.YES"] },
  { id := "minimum-income-adequacy", name := "Minimum income relative to the median",
    description := "The minimum income of a single adult without work, housing included, as a \
      share of the median disposable household income: how far the floor is below the middle.",
    category := .socialProtection, unit := "% of median income", measure := .share,
    bounded := true, polarity := .higherIsBetter,
    sources := #[{ minimumIncome "PT_INC_DISP_HH_MEDIAN.S_C0.Y4_6._Z.YES" with scale := 1 }] },
  { id := "housing-cost-overburden", name := "Housing cost overburden rate",
    description := "Share of persons living in a household that spends more than 40% of its \
      disposable income on housing.",
    category := .housing, unit := "%", measure := .share,
    bounded := true, polarity := .lowerIsBetter,
    family := some "housing-overburden", group := some "everyone",
    sources := #[es "ilc_lvho07a" [("rskpovth", "TOTAL"), ("age", "TOTAL"), ("sex", "T"),
      ("unit", "PC")]] },
  overburden "housing-overburden-q1" "poorest fifth" "QU1",
  overburden "housing-overburden-q2" "second fifth" "QU2",
  overburden "housing-overburden-q3" "middle fifth" "QU3",
  overburden "housing-overburden-q4" "fourth fifth" "QU4",
  overburden "housing-overburden-q5" "richest fifth" "QU5",
  housingShare "housing-cost-share" "everyone" "TOTAL",
  housingShare "housing-cost-share-poor" "people at risk of poverty" "B_60",
  housingShare "housing-cost-share-others" "people above the poverty threshold" "A_60",
  -- Public finance
  { id := "government-debt", name := "Government debt",
    description := "Consolidated gross debt of general government (Maastricht definition), \
      as a share of GDP.",
    category := .publicFinance, unit := "% of GDP", measure := .share,
    polarity := .lowerIsBetter,
    sources := #[es "gov_10dd_edpt1" [("na_item", "GD"), ("sector", "S13"),
      ("unit", "PC_GDP")]] },
  { id := "government-balance", name := "Government budget balance",
    description := "Net lending (+) or borrowing (−) of general government, as a share of GDP.",
    category := .publicFinance, unit := "% of GDP", measure := .share,
    polarity := .higherIsBetter, trend := some .level,
    sources := #[es "gov_10a_main" [("na_item", "B9"), ("sector", "S13"),
      ("unit", "PC_GDP")]] },
  { id := "government-expenditure", name := "Government expenditure",
    description := "Total expenditure of general government, as a share of GDP.",
    category := .publicFinance, unit := "% of GDP", measure := .share, polarity := .neutral,
    sources := #[es "gov_10a_main" [("na_item", "TE"), ("sector", "S13"),
      ("unit", "PC_GDP")]] },
  { id := "tax-revenue", name := "Tax revenue",
    description := "Compulsory transfers to central government for public purposes, as a \
      share of GDP (excludes social contributions).",
    category := .publicFinance, unit := "% of GDP", measure := .share, polarity := .neutral,
    sources := #[wb "GC.TAX.TOTL.GD.ZS"] },
  -- Demography
  { id := "population", name := "Population",
    description := "Residents, mid-year estimate. The divisor of every per-capita transform.",
    category := .demography, unit := "persons", decimals := 0, polarity := .neutral,
    sources := #[wb "SP.POP.TOTL"] },
  { id := "fertility-rate", name := "Fertility rate",
    description := "Births per woman, if she lived through her childbearing years at the \
      current age-specific rates.",
    category := .demography, unit := "births per woman", decimals := 2, polarity := .neutral,
    sources := #[wb "SP.DYN.TFRT.IN"] },
  { id := "old-age-dependency", name := "Old-age dependency ratio",
    description := "People aged 65 and over per 100 people aged 15–64.",
    category := .demography, unit := "per 100 of working age", measure := .share,
    polarity := .neutral,
    sources := #[wb "SP.POP.DPND.OL"] },
  { id := "net-migration", name := "Net migration",
    description := "Immigrants minus emigrants in the year.",
    category := .demography, unit := "persons", measure := .balance, decimals := 0,
    polarity := .neutral, sources := #[wb "SM.POP.NETM"] },
  -- Health
  { id := "life-expectancy", name := "Life expectancy at birth",
    description := "Years a newborn would live at the current age-specific mortality rates.",
    category := .health, unit := "years", polarity := .higherIsBetter,
    sources := #[wb "SP.DYN.LE00.IN"] },
  { id := "infant-mortality", name := "Infant mortality",
    description := "Deaths before the age of one per 1,000 live births.",
    category := .health, unit := "per 1,000 live births", polarity := .lowerIsBetter,
    sources := #[wb "SP.DYN.IMRT.IN"] },
  { id := "health-expenditure", name := "Health expenditure",
    description := "Current health expenditure, public and private, as a share of GDP.",
    category := .health, unit := "% of GDP", measure := .share, polarity := .neutral,
    sources := #[wb "SH.XPD.CHEX.GD.ZS"] },
  -- Education
  { id := "education-expenditure", name := "Public education expenditure",
    description := "Government expenditure on education, as a share of GDP.",
    category := .education, unit := "% of GDP", measure := .share, polarity := .neutral,
    sources := #[wb "SE.XPD.TOTL.GD.ZS"] },
  { id := "internet-users", name := "Internet users",
    description := "Share of the population that used the internet in the last three months.",
    category := .education, unit := "%", measure := .share,
    bounded := true, polarity := .higherIsBetter,
    sources := #[wb "IT.NET.USER.ZS"] },
  -- Environment
  { id := "co2-per-capita", name := "CO₂ emissions per capita",
    description := "Carbon dioxide emissions excluding land use, per person.",
    category := .environment, unit := "t CO₂ per person", decimals := 2,
    polarity := .lowerIsBetter, sources := #[wb "EN.GHG.CO2.PC.CE.AR5"] },
  { id := "renewable-energy-share", name := "Renewable energy share",
    description := "Renewable energy as a share of total final energy consumption.",
    category := .environment, unit := "%", measure := .share,
    bounded := true, polarity := .higherIsBetter,
    sources := #[wb "EG.FEC.RNEW.ZS"] }
]

def indicator? (id : String) : Option Indicator := indicators.find? (·.id == id)

def families : Array Family := #[
  { id := "income-distribution", name := "Income distribution",
    description := "Equivalised disposable income per year at points of the distribution, from \
      the poorest tenth to the richest hundredth. EU-SILC asks about the income of the year \
      before the survey year; until 2004 the survey was the ECHP.",
    members := #["income-p10", "income-p25", "median-income", "income-p75", "income-p90",
      "income-p95", "income-p99"],
    headline := "median-income" },
  { id := "earnings-distribution", name := "Earnings distribution",
    description := "Gross monthly earnings of full-time employees at the 10th percentile, the \
      median and the 90th percentile, every four years.",
    members := #["earnings-p10", "earnings-p50", "earnings-p90"], headline := "earnings-p50" },
  { id := "housing-overburden", name := "Housing cost overburden by income",
    description := "Share of persons spending more than 40% of their household's disposable \
      income on housing, by fifth of the income distribution.",
    members := #["housing-overburden-q1", "housing-overburden-q2", "housing-overburden-q3",
      "housing-overburden-q4", "housing-overburden-q5"],
    total := some "housing-cost-overburden", headline := "housing-cost-overburden" },
  { id := "housing-cost-share", name := "Housing costs as a share of income",
    description := "Housing costs as a share of disposable household income, below and above \
      the poverty threshold.",
    members := #["housing-cost-share-poor", "housing-cost-share-others"],
    total := some "housing-cost-share", headline := "housing-cost-share" }
]

def family? (id : String) : Option Family := families.find? (·.id == id)

/-- The indicator whose series deflates `Transform.real`. -/
def deflatorId : String := "cpi"

/-- The indicator whose series divides `Transform.perCapita`. -/
def populationId : String := "population"

end Polity.Catalog
