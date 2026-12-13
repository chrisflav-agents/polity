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

/-- A column of an Our World in Data chart, with the chart's other settings. -/
private def owid (chart column : String) (params : List (String × String) := []) : SourceSpec :=
  { provider := .owid, dataset := chart,
    filters := (("column", column) :: params).toArray.map fun (key, value) => { key, value } }

/-- A score of RSF's World Press Freedom Index (`Score`, `Safety`). -/
private def rsf (score : String) : SourceSpec := { provider := .rsf, dataset := score }

/-- Business demography of industry, construction and market services: the current dataset from
2021, and the historical one (other codes, the same definitions) until 2020. -/
private def business (current : String) (age : String) (historical : String) : Array SourceSpec :=
  #[es "bd_size" [("indic_sbs", current), ("age", age), ("sizeclas", "TOTAL"),
      ("nace_r2", "B-S_X_O_S94")],
    es "bd_9bd_sz_cl_r2" [("indic_sb", historical), ("sizeclas", "TOTAL"),
      ("nace_r2", "B-S_X_K642")]]

/-- A confidence indicator of the European Commission's business and consumer surveys. -/
private def confidence (id name description indic unit : String) : Indicator :=
  { id, name, description, category := .economy, unit, measure := .balance, trend := some .level,
    polarity := .higherIsBetter,
    sources := #[es "ei_bssi_m_r2" [("indic", indic), ("s_adj", "SA")]] }

/-- PISA: the mean score of 15-year-olds in one subject. -/
private def pisa (id subject column : String) : Indicator :=
  { id, name := s!"PISA {subject}",
    description := s!"Mean score of 15-year-olds in {subject} in the OECD's PISA study, every \
      three years (2022 after a year's delay). The scale was set to a mean of 500 across OECD \
      countries.",
    category := .education, unit := "PISA points", measure := .share, decimals := 0,
    polarity := .higherIsBetter,
    sources := #[owid "academic-performance" column [("sex", "both"),
      ("subject", subject)]] }

/-- PISA: the share of 15-year-olds below the baseline level of proficiency in one subject. -/
private def lowAchievers (id subject field : String) : Indicator :=
  { id, name := s!"Low achievers in {subject}",
    description := s!"Share of 15-year-olds below level 2 in {subject} in PISA: they cannot use \
      what they learnt in simple everyday situations.",
    category := .education, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[es "educ_outc_pisa" [("field", field), ("sex", "T"), ("unit", "PC")]] }

/-- A party's share in the polls for the Bundestag, as the mean of the polls of each month. -/
private def poll (id party partyId : String) : Indicator :=
  { id, name := s!"Polls: {party}",
    description := s!"Share of {party} in the published polls on the next Bundestag election, as \
      the mean of all polls of each month (DAWUM).",
    category := .politics, unit := "% of voting intentions", measure := .share, bounded := true,
    polarity := .neutral, family := some "polls-bundestag", group := some party,
    sources := #[{ provider := .dawum, dataset := "polls",
                   filters := #[{ key := "parliament", value := "0" },
                     { key := "party", value := partyId }] }] }

/-- Offences of a category recorded by the police, per 100,000 inhabitants. -/
private def recorded (id name iccs : String) : Indicator :=
  { id, name := s!"Recorded {name}",
    description := s!"Offences of {name} recorded by the police per 100,000 inhabitants. Recorded \
      crime depends on what is reported and how the police record it, not only on what happens.",
    category := .safety, unit := "per 100,000 inhabitants", decimals := 1,
    polarity := .lowerIsBetter,
    sources := #[es "crim_off_cat" [("iccs", iccs), ("unit", "P_HTHAB")]] }

/-- The column of the UNODC's total homicide rate in Our World in Data's chart. -/
private def homicideColumn : String :=
  "value__category_total__sex_total__age_total__unit_of_measurement_rate_per_100_000_" ++
    "population"

/-- A price index of a part of the consumer's basket (HICP). -/
private def hicp (id name description coicop : String) : Indicator :=
  { id, name, description, category := .prices, unit := "index, 2015 = 100", measure := .index,
    polarity := .neutral,
    sources := #[es "prc_hicp_aind" [("coicop", coicop), ("unit", "INX_A_AVG")]] }

/-- Median equivalised disposable income of an age group, from the OECD's income distribution
database. -/
private def idd (age : String) : SourceSpec :=
  oecd "OECD.WISE.INE,DSD_WISE_IDD@DF_IDD"
    s!"A.INC_DISP.MEDIAN.XDC_HH_EQ.{age}.METH2012.D_CUR._Z"

/-- An indicator of OECD's Pensions at a Glance (`DSD_PAG@DF_PAG`): `key` is the measure, unit,
sex, age and optionality after the frequency. -/
private def pag (key : String) : SourceSpec := oecd "OECD.ELS.SPD,DSD_PAG@DF_PAG" s!"A.{key}"

/-- A source of income of people aged 66 and over, as a share of their gross income. -/
private def oldAgeIncome (id what measureCode : String) : Indicator :=
  { id, name := s!"Income of people 66+ from {what}",
    description := s!"The share of the gross income of people aged 66 and over that comes from \
      {what}.",
    category := .socialProtection, unit := "% of gross income of people 66+",
    measure := .share, bounded := true, polarity := .neutral,
    sources := #[pag s!"{measureCode}.PT_B6G_A_POP_Y_GT65._Z.Y_GE66._Z"] }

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
  -- Business
  { id := "business-births", name := "New enterprises",
    description := "Enterprise births in industry, construction and market services: businesses \
      newly started, not created by a merger or a change of legal form.",
    category := .economy, unit := "enterprises", decimals := 0, polarity := .higherIsBetter,
    merge := true, sources := business "ENT_BRTH_NR" "TOTAL" "V11920" },
  { id := "business-birth-rate", name := "Enterprise birth rate",
    description := "Enterprise births as a share of the active enterprises of the year.",
    category := .economy, unit := "% of active enterprises", measure := .share, bounded := true,
    polarity := .higherIsBetter, merge := true,
    sources := business "ENT_BRTHR_PC" "TOTAL" "V97020" },
  { id := "business-survival-3y", name := "Three-year survival of new enterprises",
    description := "Share of the enterprises born three years earlier that are still active.",
    category := .economy, unit := "% of enterprises born three years before", measure := .share,
    bounded := true, polarity := .higherIsBetter, merge := true,
    sources := business "ENT_SRVLR_BRTH_PC" "Y3" "V97043" },
  { id := "business-survival-5y", name := "Five-year survival of new enterprises",
    description := "Share of the enterprises born five years earlier that are still active. Not \
      yet published for Germany since the change of source in 2021.",
    category := .economy, unit := "% of enterprises born five years before", measure := .share,
    bounded := true, polarity := .higherIsBetter,
    sources := #[es "bd_9bd_sz_cl_r2" [("indic_sb", "V97045"), ("sizeclas", "TOTAL"),
      ("nace_r2", "B-S_X_K642")]] },
  -- Business and consumer surveys
  confidence "economic-sentiment" "Economic sentiment"
    "The European Commission's composite of confidence in industry, services, retail, \
    construction and among consumers, monthly; 100 is the long-term average. In Germany the \
    business surveys are carried out by the ifo Institute." "BS-ESI-I"
    "index, long-term average = 100",
  confidence "industry-confidence" "Industrial confidence"
    "Balance of manufacturers' answers on order books, stocks and expected production, monthly."
    "BS-ICI-BAL" "balance of answers, points",
  confidence "services-confidence" "Services confidence"
    "Balance of service providers' answers on the business situation and past and expected \
    demand, monthly." "BS-SCI-BAL" "balance of answers, points",
  confidence "consumer-confidence" "Consumer confidence"
    "Balance of households' answers on their financial situation, the general economic situation \
    and major purchases, past and expected, monthly." "BS-CSMCI-BAL"
    "balance of answers, points",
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
    sources := #[wb "EG.FEC.RNEW.ZS"] },
  -- Education
  pisa "pisa-maths" "mathematics" "pisa_math_all_average",
  pisa "pisa-reading" "reading" "pisa_reading_all_average",
  pisa "pisa-science" "science" "pisa_science_all_average",
  lowAchievers "pisa-low-maths" "mathematics" "EF461",
  lowAchievers "pisa-low-reading" "reading" "READ",
  lowAchievers "pisa-low-science" "science" "SCI",
  { id := "early-leavers", name := "Early leavers from education",
    description := "Share of 18 to 24-year-olds with at most lower secondary education who are \
      not in education or training.",
    category := .education, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[es "edat_lfse_14" [("sex", "T"), ("age", "Y18-24"), ("wstatus", "POP"),
      ("unit", "PC")]] },
  { id := "neet-rate", name := "Young people not in work or education",
    description := "Share of 15 to 29-year-olds neither in employment nor in education or \
      training (NEET).",
    category := .education, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[es "edat_lfse_20" [("sex", "T"), ("age", "Y15-29"), ("wstatus", "NEMP"),
      ("unit", "PC")]] },
  { id := "tertiary-attainment", name := "Tertiary education, 25 to 34-year-olds",
    description := "Share of 25 to 34-year-olds with a tertiary qualification: a university \
      degree, a master craftsman's or technician's certificate, or equivalent (ISCED 5–8).",
    category := .education, unit := "%", measure := .share, bounded := true,
    polarity := .higherIsBetter,
    sources := #[es "edat_lfse_03" [("sex", "T"), ("age", "Y25-34"), ("isced11", "ED5-8"),
      ("unit", "PC")]] },
  -- Democracy and politics
  { id := "liberal-democracy", name := "Liberal democracy index",
    description := "V-Dem's index of free and fair elections, freedom of association and \
      expression, civil liberties, the rule of law and checks on the executive, from 0 to 1, \
      based on country experts' assessments.",
    category := .politics, unit := "index, 0–1", measure := .share, decimals := 2,
    polarity := .higherIsBetter,
    sources := #[owid "liberal-democracy-index" "libdem_vdem__estimate_best"] },
  { id := "electoral-democracy", name := "Electoral democracy index",
    description := "V-Dem's index of how far rulers are chosen in free and fair elections with \
      universal suffrage, freedom of association and expression, from 0 to 1.",
    category := .politics, unit := "index, 0–1", measure := .share, decimals := 2,
    polarity := .higherIsBetter,
    sources := #[owid "electoral-democracy-index" "electdem_vdem__estimate_best"] },
  { id := "corruption-perceptions", name := "Corruption Perceptions Index",
    description := "Transparency International's score of how corrupt the public sector is \
      perceived to be, from 0 (highly corrupt) to 100 (very clean); comparable from 2012.",
    category := .politics, unit := "score, 0–100", measure := .share, decimals := 0,
    bounded := true, polarity := .higherIsBetter,
    sources := #[owid "ti-corruption-perception-index" "cpi_score"] },
  { id := "press-freedom", name := "Press freedom score",
    description := "The score of Reporters Without Borders' World Press Freedom Index, from 0 to \
      100 (higher is freer), from five indicators: the political, economic, legal and social \
      context and the safety of journalists. Comparable from 2022, when the method changed.",
    category := .politics, unit := "score, 0–100", measure := .share, bounded := true,
    polarity := .higherIsBetter, sources := #[rsf "Score"] },
  { id := "journalist-safety", name := "Safety of journalists",
    description := "The safety indicator of RSF's World Press Freedom Index, from 0 to 100: \
      physical attacks, arrests, threats and harassment of journalists, and the protection the \
      state gives them.",
    category := .politics, unit := "score, 0–100", measure := .share, bounded := true,
    polarity := .higherIsBetter, sources := #[rsf "Safety"] },
  { id := "voter-turnout", name := "Turnout in national elections",
    description := "Votes cast as a share of registered voters in elections to the national \
      parliament (V-Dem).",
    category := .politics, unit := "% of registered voters", measure := .share, bounded := true,
    polarity := .higherIsBetter,
    sources := #[owid "voter-turnout-of-registered-voters" "turnout_vdem"] },
  poll "poll-cdu-csu" "CDU/CSU" "1",
  poll "poll-afd" "AfD" "7",
  poll "poll-spd" "SPD" "2",
  poll "poll-greens" "Greens" "4",
  poll "poll-left" "Left" "5",
  poll "poll-bsw" "BSW" "23",
  poll "poll-fdp" "FDP" "3",
  poll "poll-others" "others" "0",
  -- Crime and safety
  { id := "homicide-rate", name := "Homicide rate",
    description := "Victims of intentional homicide per 100,000 people (UNODC).",
    category := .safety, unit := "per 100,000 people", decimals := 2, polarity := .lowerIsBetter,
    sources := #[owid "homicide-rate-unodc" homicideColumn] },
  recorded "recorded-assault" "serious assault" "ICCS020111",
  recorded "recorded-sexual-violence" "sexual violence" "ICCS0301",
  recorded "recorded-robbery" "robbery" "ICCS0401",
  recorded "recorded-burglary" "burglary of homes" "ICCS05012",
  recorded "recorded-theft" "theft" "ICCS0502",
  recorded "recorded-fraud" "fraud" "ICCS0701",
  recorded "recorded-cybercrime" "attacks on computer systems" "ICCS0903",
  -- For the reforms to come
  { id := "low-wage-share", name := "Low-wage earners",
    description := "Share of employees earning less than two thirds of the national median \
      gross hourly wage, from the Structure of Earnings Survey every four years.",
    category := .labour, unit := "% of employees", measure := .share, bounded := true,
    polarity := .lowerIsBetter, sources := #[es "earn_ses_pub1s" [("sex", "T")]] },
  { id := "net-earnings-family", name := "Net earnings of a family on the average wage",
    description := "Annual net earnings, child benefit included, of a one-earner couple with two \
      children earning the average wage, in euros (current prices).",
    category := .income, unit := "EUR per year", decimals := 0, polarity := .higherIsBetter,
    nominal := true, sources := #[es "earn_nt_net" [("currency", "EUR"), ("estruct", "NET"),
      ("ecase", "CPL_CH2_AW100")]] },
  { id := "poverty-rate-families", name := "Poverty risk of households with children",
    description := "At-risk-of-poverty rate of persons in households with dependent children.",
    category := .income, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[es "ilc_li03" [("hhcomp", "DCH"), ("statinfo", "MED_EI"), ("rskpovth", "B_60"),
      ("unit", "PC")]] },
  { id := "poverty-rate-childless", name := "Poverty risk of households without children",
    description := "At-risk-of-poverty rate of persons in households without dependent children.",
    category := .income, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[es "ilc_li03" [("hhcomp", "NDCH"), ("statinfo", "MED_EI"), ("rskpovth", "B_60"),
      ("unit", "PC")]] },
  { id := "poverty-rate-65plus", name := "Poverty risk at 65 and over",
    description := "At-risk-of-poverty rate of persons aged 65 and over.",
    category := .income, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[es "ilc_li02" [("age", "Y_GE65"), ("sex", "T"), ("unit", "PC"),
      ("statinfo", "MED_EI"), ("rskpovth", "B_60")]] },
  { id := "employment-rate-60-64", name := "Employment rate (60–64)",
    description := "Employed persons aged 60–64 as a share of the population of that age.",
    category := .labour, unit := "%", measure := .share, bounded := true,
    polarity := .higherIsBetter,
    sources := #[es "lfsa_ergan" [("age", "Y60-64"), ("sex", "T"), ("citizen", "TOTAL"),
      ("unit", "PC")]] },
  { id := "employment-rate-65-69", name := "Employment rate (65–69)",
    description := "Employed persons aged 65–69 as a share of the population of that age.",
    category := .labour, unit := "%", measure := .share, bounded := true,
    polarity := .higherIsBetter,
    sources := #[es "lfsa_ergan" [("age", "Y65-69"), ("sex", "T"), ("citizen", "TOTAL"),
      ("unit", "PC")]] },
  { id := "pension-expenditure", name := "Public spending on old-age pensions",
    description := "General government expenditure on old age (COFOG 10.2), as a share of GDP.",
    category := .publicFinance, unit := "% of GDP", measure := .share, polarity := .neutral,
    sources := #[es "gov_10a_exp" [("cofog99", "GF1002"), ("na_item", "TE"), ("sector", "S13"),
      ("unit", "PC_GDP")]] },
  { id := "out-of-pocket-health", name := "Out-of-pocket health spending",
    description := "Health spending paid directly by households, as a share of current health \
      expenditure.",
    category := .health, unit := "% of health expenditure", measure := .share, bounded := true,
    polarity := .lowerIsBetter, sources := #[wb "SH.XPD.OOPC.CH.ZS"] },
  { id := "renewable-heating", name := "Renewable share in heating and cooling",
    description := "Renewable energy as a share of the energy used for heating and cooling.",
    category := .environment, unit := "%", measure := .share, bounded := true,
    polarity := .higherIsBetter,
    sources := #[es "nrg_ind_ren" [("nrg_bal", "REN_HEAT_CL"), ("unit", "PC")]] },
  { id := "overburden-tenants", name := "Housing cost overburden of tenants",
    description := "Share of tenants paying a market rent whose household spends more than 40% \
      of its disposable income on housing.",
    category := .housing, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[es "ilc_lvho07c" [("tenure", "RENT_MKT"), ("unit", "PC")]] },
  hicp "electricity-prices" "Electricity prices" "Consumer prices of electricity for the home."
    "CP0451",
  { id := "investment-share", name := "Investment",
    description := "Gross fixed capital formation of the whole economy, as a share of GDP.",
    category := .economy, unit := "% of GDP", measure := .share, polarity := .higherIsBetter,
    sources := #[es "nama_10_gdp" [("na_item", "P51G"), ("unit", "PC_GDP")]] },
  -- Pensions across countries
  { id := "public-pension-spending", name := "Public spending on pensions",
    description := "Public spending on old-age and survivor pensions in cash, as a share of GDP, \
      as the OECD compiles it for all its members (civil-servant schemes included).",
    category := .publicFinance, unit := "% of GDP", measure := .share, polarity := .neutral,
    sources := #[pag "PEP.PT_B1GQ._Z._Z._Z"] },
  { id := "private-pension-spending", name := "Private spending on old-age benefits",
    description := "Old-age and survivor benefits paid by mandatory and voluntary private \
      schemes (occupational and personal pensions), as a share of GDP.",
    category := .socialProtection, unit := "% of GDP", measure := .share, polarity := .neutral,
    sources := #[oecd "OECD.ELS.SPD,DSD_SOCX_AGG@DF_PUB_PRV" "A.SOCX.PT_B1GQ.ES20_30._T.TP01._Z"] },
  { id := "pension-assets", name := "Pension assets",
    description := "Assets earmarked for retirement (pension funds, insurance contracts, book \
      reserves and other vehicles), as a share of GDP.",
    category := .socialProtection, unit := "% of GDP", measure := .share, decimals := 0,
    polarity := .neutral,
    sources := #[oecd "OECD.DAF.CM,DSD_FP@DF_PA" "A.1000.PT_B1GQ._T._T._T"] },
  { id := "old-age-relative-income", name := "Relative income of people 66+",
    description := "Equivalised disposable income of people aged 66 and over, as a share of that \
      of the whole population.",
    category := .socialProtection, unit := "% of the population's income", measure := .share,
    polarity := .higherIsBetter, sources := #[pag "EDIOP.PT_B6N_A._Z.Y_GE66._Z"] },
  { id := "median-income-oecd", name := "Median disposable income (OECD)",
    description := "Median equivalised disposable income of the whole population, in the \
      national currency (current prices): half the people have more, half less.",
    category := .income, unit := "national currency", measure := .level, decimals := 0,
    polarity := .higherIsBetter, nominal := true, sources := #[idd "_T"] },
  { id := "median-income-66", name := "Median disposable income of people 66+",
    description := "Median equivalised disposable income of people over 65, in the national \
      currency (current prices).",
    category := .income, unit := "national currency", measure := .level, decimals := 0,
    polarity := .higherIsBetter, nominal := true, sources := #[idd "Y_GT65"] },
  { id := "old-age-poverty", name := "Income poverty of people 66+",
    description := "People aged 66 and over with less than half the median equivalised \
      disposable income, as a share of that age group.",
    category := .socialProtection, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter, sources := #[pag "OAIP.PT_POP_SEX_AGE._T.Y_GE66._Z"] },
  { id := "pension-replacement-rate", name := "Net pension replacement rate (mandatory)",
    description := "The net pension from mandatory schemes of a man entering work at 22 in 2024 \
      at average earnings, as a share of his net earnings before retirement.",
    category := .socialProtection, unit := "% of net earnings", measure := .share,
    polarity := .higherIsBetter, sources := #[pag "NPRR100.PT_EARN_N_PRE_RET_INC.M._Z.M"] },
  { id := "pension-replacement-rate-voluntary",
    name := "Net pension replacement rate (with voluntary schemes)",
    description := "As the mandatory rate, adding the voluntary occupational or personal schemes \
      that are widespread in the country.",
    category := .socialProtection, unit := "% of net earnings", measure := .share,
    polarity := .higherIsBetter, sources := #[pag "NPRR100.PT_EARN_N_PRE_RET_INC.M._Z.MV"] },
  { id := "compensation-of-employees", name := "Compensation of employees",
    description := "Wages, salaries and employers' social contributions of the whole economy: the \
      wage bill out of which pay-as-you-go pensions are paid, in millions of the national \
      currency (current prices).",
    category := .income, unit := "million, national currency", measure := .level, decimals := 0,
    polarity := .higherIsBetter, nominal := true,
    sources := #[es "nama_10_gdp" [("na_item", "D1"), ("unit", "CP_MNAC")]] },
  { id := "gdp-current", name := "GDP, current prices",
    description := "Gross domestic product in the national currency, current prices: what is \
      produced in the country, by residents and by commuters from abroad.",
    category := .income, unit := "national currency", measure := .level, decimals := 0,
    polarity := .higherIsBetter, nominal := true, sources := #[wb "NY.GDP.MKTP.CN"] },
  { id := "gni-current", name := "Gross national income, current prices",
    description := "Gross national income in the national currency, current prices: GDP less \
      the income sent abroad, such as the profits of foreign-owned firms and the wages of \
      commuters, plus the income received from abroad.",
    category := .income, unit := "national currency", measure := .level, decimals := 0,
    polarity := .higherIsBetter, nominal := true, sources := #[wb "NY.GNP.MKTP.CN"] },
  oldAgeIncome "old-age-income-public" "public transfers" "PTOP",
  oldAgeIncome "old-age-income-occupational" "occupational pensions" "OCOP",
  oldAgeIncome "old-age-income-capital" "capital" "CIOP",
  oldAgeIncome "old-age-income-work" "work" "EIOP"
]

def indicator? (id : String) : Option Indicator := indicators.find? (·.id == id)

def families : Array Family := #[
  { id := "income-distribution", name := "Income distribution",
    description := "Equivalised disposable income per year at points of the distribution, from \
      the poorest tenth to the richest hundredth. EU-SILC asks about the income of the year \
      before the survey year; until 2004 the survey was the ECHP.",
    members := #["income-p10", "income-p25", "median-income", "income-p75", "income-p90",
      "income-p95", "income-p99"],
    headline := some "median-income" },
  { id := "earnings-distribution", name := "Earnings distribution",
    description := "Gross monthly earnings of full-time employees at the 10th percentile, the \
      median and the 90th percentile, every four years.",
    members := #["earnings-p10", "earnings-p50", "earnings-p90"], headline := some "earnings-p50" },
  { id := "housing-overburden", name := "Housing cost overburden by income",
    description := "Share of persons spending more than 40% of their household's disposable \
      income on housing, by fifth of the income distribution.",
    members := #["housing-overburden-q1", "housing-overburden-q2", "housing-overburden-q3",
      "housing-overburden-q4", "housing-overburden-q5"],
    total := some "housing-cost-overburden", headline := some "housing-cost-overburden" },
  { id := "housing-cost-share", name := "Housing costs as a share of income",
    description := "Housing costs as a share of disposable household income, below and above \
      the poverty threshold.",
    members := #["housing-cost-share-poor", "housing-cost-share-others"],
    total := some "housing-cost-share", headline := some "housing-cost-share" },
  { id := "polls-bundestag", name := "Polls for the Bundestag",
    description := "Each party's share in the published polls on the next federal election, as \
      the mean of the polls of each month, from 2017 (DAWUM).",
    members := #["poll-cdu-csu", "poll-afd", "poll-spd", "poll-greens", "poll-left", "poll-bsw",
      "poll-fdp", "poll-others"] }
]

def family? (id : String) : Option Family := families.find? (·.id == id)

/-- The indicator whose series deflates `Transform.real`. -/
def deflatorId : String := "cpi"

/-- The indicator whose series divides `Transform.perCapita`. -/
def populationId : String := "population"

end Polity.Catalog
