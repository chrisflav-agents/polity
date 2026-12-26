import Polity.Data.Indicator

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

/-- Health spending from the system of health accounts, by one dimension, per inhabitant in
purchasing power standards. -/
private def sha (dataset dimension code : String) : SourceSpec :=
  es dataset [(dimension, code), ("unit", "PPS_HAB")]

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
    description := s!"Yearly income after tax and benefits, adjusted for household size, at the \
      {group}: the income that this percentage of people fall below, such as a tenth at the \
      10th percentile. In euros (current prices).",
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
    description := s!"Gross monthly earnings of full-time employees at the {group}, in euros \
      (current prices). From the Structure of Earnings Survey, held every four years; until 2018 \
      it covered firms with ten or more employees, from 2022 all firms.",
    category := .income, unit := "EUR per month", decimals := 0, polarity := .higherIsBetter,
    nominal := true, merge := true, family := some "earnings-distribution",
    group := some group,
    sources := #[wave "earn_ses22_mdeci" "quant_inc", wave "earn_ses18_mdeci" "quantile",
      wave "earn_ses14_mdeci" "quantile", wave "earn_ses10_mdeci" "quantile",
      wave "earn_ses_mdeci" "quantile"] }

/-- The housing cost overburden rate of an income quintile. -/
private def overburden (id group quintile : String) : Indicator :=
  { id, name := s!"Housing costs above 40% of income, {group}",
    description := s!"Share of people in the {group} of incomes whose household spends more than \
      40% of its income after tax and benefits on housing.",
    category := .housing, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter, family := some "housing-overburden", group := some group,
    sources := #[es "ilc_lvho07b" [("quant_inc", quintile), ("unit", "PC")]] }

/-- The mean share of housing costs in disposable household income of a group. -/
private def housingShare (id group threshold : String) : Indicator :=
  { id, name := s!"Housing costs as a share of income, {group}",
    description := s!"Housing costs, with heating and utilities and less housing allowances, as \
      a share of household income after tax and benefits, for {group}.",
    category := .housing, unit := "% of household income", measure := .share, bounded := true,
    polarity := .lowerIsBetter, family := some "housing-cost-share", group := some group,
    sources := #[es "ilc_mded01" [("hhcomp", "TOTAL"), ("rskpovth", threshold),
      ("unit", "PC")]] }

/-- A column of an Our World in Data chart, with the chart's other settings. -/
private def owid (chart column : String) (params : List (String × String) := []) : SourceSpec :=
  { provider := .owid, dataset := chart,
    filters := (("column", column) :: params).toArray.map fun (key, value) => { key, value } }

/-- A V-Dem index as Our World in Data publishes it. V-Dem scores West Germany (1949–1990) apart
from Germany; its scores fill the years in which Germany has none. -/
private def vdem (chart column : String) : Array SourceSpec :=
  #[owid chart column, owid chart column [("country", "DE"), ("entity", "OWID_GFR")]]

/-- A score of RSF's World Press Freedom Index (`Score`, `Safety`). -/
private def rsf (score : String) : SourceSpec := { provider := .rsf, dataset := score }

/-- A `year,value` extract in `data/sources/<country>/`, taken from a publication without an API. -/
private def file (name publisher label url : String) : SourceSpec :=
  { provider := .file, dataset := s!"data/sources/\{country}/{name}.csv",
    filters := #[{ key := "publisher", value := publisher }, { key := "label", value := label },
      { key := "url", value := url }] }

/-- Destatis' long series, for the 1950s that the World Bank does not cover: West Germany. -/
private def destatis (name label url : String) : SourceSpec :=
  file name "Destatis" label url

/-- An extract of the data of the study of AI and the labour market (chrisflav/ai-and-society,
`data/`), which documents each with its raw file, retrieval date and checksum, scaled by
`scale` (100 for a share given as a fraction). -/
private def study (name publisher label url : String) (scale : Float := 1) : SourceSpec :=
  { file name publisher label url with scale }

private def bls (name label : String) (scale : Float := 1) : SourceSpec :=
  study name "BLS" label "https://db.nomics.world/BLS/ln" scale

private def census (name label : String) (scale : Float := 1) : SourceSpec :=
  study name "US Census Bureau" label "https://www2.census.gov/programs-surveys/demo/tables/\
    educational-attainment/time-series/cps-historical-time-series/hst_attain03.xlsx" scale

private def bea (name label url : String) (scale : Float := 1) : SourceSpec :=
  study name "BEA" label url scale

private def pwt (name label : String) (scale : Float := 1) : SourceSpec :=
  study name "Penn World Table 11.0" label "https://doi.org/10.34894/FABVLR" scale

/-- Business demography of industry, construction and market services: the current dataset from
2021, and the historical one (other codes, the same definitions) until 2020. -/
private def business (current : String) (age : String) (historical : String) : Array SourceSpec :=
  #[es "bd_size" [("indic_sbs", current), ("age", age), ("sizeclas", "TOTAL"),
      ("nace_r2", "B-S_X_O_S94")],
    es "bd_9bd_sz_cl_r2" [("indic_sb", historical), ("sizeclas", "TOTAL"),
      ("nace_r2", "B-S_X_K642")]]

/-- Unmet need for a medical examination for one reason, from EU-SILC. -/
private def unmetFor (id reason clause code : String) : Indicator :=
  { id, name := s!"Unmet need for medical care, {reason}",
    description := s!"Share of people of 16 and over who needed a medical examination in the past \
      year but did not get one because {clause}.",
    category := .health, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[es "hlth_silc_08" [("quant_inc", "TOTAL"), ("reason", code),
      ("age", "Y_GE16"), ("sex", "T"), ("unit", "PC")]] }

/-- A confidence indicator of the European Commission's business and consumer surveys. -/
private def confidence (id name description indic unit : String) : Indicator :=
  { id, name, description, category := .economy, unit, measure := .balance, trend := some .level,
    polarity := .higherIsBetter,
    sources := #[es "ei_bssi_m_r2" [("indic", indic), ("s_adj", "SA")]] }

/-- PISA: the mean score of 15-year-olds in one subject. -/
private def pisa (id subject column : String) : Indicator :=
  { id, name := s!"PISA {subject}",
    description := s!"Average score of 15-year-olds in {subject} in the OECD's PISA tests, held \
      every three years (2022 a year late). The OECD set the scale so that its members averaged \
      500.",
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
    sources := #[es "educ_outc_pisa" [("levels", "LOW"), ("field", field), ("sex", "T"),
      ("unit", "PC")]] }

/-- A party's share in the polls for the Bundestag, as the mean of the polls of each month. -/
private def poll (id party partyId : String) : Indicator :=
  { id, name := s!"Polls: {party}",
    description := s!"Share of {party} in published polls for the next Bundestag election, \
      averaged over each month's polls (DAWUM).",
    category := .politics, unit := "% of voting intentions", measure := .share, bounded := true,
    polarity := .neutral, family := some "polls-bundestag", group := some party,
    sources := #[{ provider := .dawum, dataset := "polls",
                   filters := #[{ key := "parliament", value := "0" },
                     { key := "party", value := partyId }] }] }

/-- Offences of a category recorded by the police, per 100,000 inhabitants. -/
private def recorded (id name iccs : String) : Indicator :=
  { id, name := s!"Recorded {name}",
    description := s!"Cases of {name} the police recorded, per 100,000 inhabitants. The count \
      depends on what people report and how the police record it, not only on what happens.",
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
    description := s!"Share of the income before tax of people aged 66 and over that comes \
      from {what}.",
    category := .socialProtection, unit := "% of the income before tax of people 66+",
    measure := .share, bounded := true, polarity := .neutral,
    sources := #[pag s!"{measureCode}.PT_B6G_A_POP_Y_GT65._Z.Y_GE66._Z"] }

def indicators : Array Indicator := #[
  -- Economy
  { id := "gdp-per-capita", name := "GDP per person",
    description := "Gross domestic product per person, in US dollars at 2015 prices.",
    category := .economy, unit := "USD (2015 prices)", decimals := 0,
    polarity := .higherIsBetter, sources := #[wb "NY.GDP.PCAP.KD"] },
  { id := "gdp-per-capita-ppp", name := "GDP per person, adjusted for prices",
    description := "Gross domestic product per person, adjusted for prices so that countries can \
      be compared, in international dollars at 2021 prices.",
    category := .economy, unit := "international $ (2021)", decimals := 0,
    polarity := .higherIsBetter, sources := #[wb "NY.GDP.PCAP.PP.KD"] },
  { id := "gdp-growth", name := "GDP growth",
    description := "Yearly change of gross domestic product, after inflation. Before 1961 from \
      Destatis' long series for West Germany, at 1991 prices.",
    category := .economy, unit := "%", measure := .growth, polarity := .higherIsBetter,
    merge := true,
    sources := #[wb "NY.GDP.MKTP.KD.ZG",
      destatis "gdp-growth-destatis" "Bruttoinlandsprodukt, preisbereinigt, ab 1950"
        "https://www.destatis.de/DE/Themen/Wirtschaft/\
          Volkswirtschaftliche-Gesamtrechnungen-Inlandsprodukt/BIP-Langfristig.html"] },
  { id := "consumption-per-capita", name := "Household consumption per person",
    description := "What households, and the non-profit bodies that serve them, spend on goods \
      and services, per person, in US dollars at 2015 prices: the nearest single measure of the \
      material standard of living.",
    category := .economy, unit := "USD (2015 prices)", decimals := 0,
    polarity := .higherIsBetter, sources := #[wb "NE.CON.PRVT.PC.KD"] },
  -- Prices
  { id := "cpi", name := "Consumer price index",
    description := "Consumer prices, 2010 = 100. Polity divides by it to show other series after \
      inflation.",
    category := .prices, unit := "index, 2010 = 100", measure := .index, polarity := .neutral,
    sources := #[wb "FP.CPI.TOTL"] },
  { id := "inflation", name := "Inflation",
    description := "Yearly change of consumer prices. Before 1960 from Destatis' long series for \
      West Germany: the prices paid by households of four with an employee, the only index \
      before 1962.",
    category := .prices, unit := "%", measure := .growth, polarity := .neutral, merge := true,
    sources := #[wb "FP.CPI.TOTL.ZG",
      destatis "inflation-destatis" "Verbraucherpreisindex, lange Reihen ab 1948"
        "https://www.destatis.de/DE/Themen/Wirtschaft/Preise/Verbraucherpreisindex/Publikationen/\
          Downloads-Verbraucherpreise/verbraucherpreisindex-lange-reihen-xlsx-5611103.html"] },
  { id := "hicp", name := "Harmonised consumer price index",
    description := "Consumer prices measured the same way in every EU country (Eurostat), \
      2015 = 100.",
    category := .prices, unit := "index, 2015 = 100", measure := .index, polarity := .neutral,
    sources := #[es "prc_hicp_aind" [("coicop", "CP00"), ("unit", "INX_A_AVG")]] },
  { id := "house-prices", name := "House price index",
    description := "Prices of all homes bought by households, 2015 = 100.",
    category := .housing, unit := "index, 2015 = 100", measure := .index, polarity := .neutral,
    sources := #[es "prc_hpi_a" [("purchase", "TOTAL"), ("unit", "I15_A_AVG")]] },
  hicp "rent-prices" "Rents" "Consumer prices of rented housing, without heating and other \
    services." "CP041",
  hicp "food-prices" "Food prices" "Consumer prices of food and non-alcoholic drinks." "CP01",
  hicp "energy-prices" "Household energy prices" "Consumer prices of electricity, gas and other \
    fuels for the home." "CP045",
  -- Business
  { id := "business-births", name := "New businesses",
    description := "Businesses started in the year in industry, construction and market \
      services, not counting those formed by a merger or a change of legal form.",
    category := .economy, unit := "businesses", decimals := 0, polarity := .higherIsBetter,
    merge := true, sources := business "ENT_BRTH_NR" "TOTAL" "V11920" },
  { id := "business-birth-rate", name := "Share of new businesses",
    description := "New businesses as a share of all businesses active in the year.",
    category := .economy, unit := "% of active businesses", measure := .share, bounded := true,
    polarity := .higherIsBetter, merge := true,
    sources := business "ENT_BRTHR_PC" "TOTAL" "V97020" },
  { id := "business-survival-3y", name := "New businesses still active after three years",
    description := "Share of the businesses started three years earlier that are still active.",
    category := .economy, unit := "% of businesses started three years before", measure := .share,
    bounded := true, polarity := .higherIsBetter, merge := true,
    sources := business "ENT_SRVLR_BRTH_PC" "Y3" "V97043" },
  { id := "business-survival-5y", name := "New businesses still active after five years",
    description := "Share of the businesses started five years earlier that are still active. Not \
      yet published for Germany since its source changed in 2021.",
    category := .economy, unit := "% of businesses started five years before", measure := .share,
    bounded := true, polarity := .higherIsBetter,
    sources := #[es "bd_9bd_sz_cl_r2" [("indic_sb", "V97045"), ("sizeclas", "TOTAL"),
      ("nace_r2", "B-S_X_K642")]] },
  -- Business and consumer surveys
  confidence "economic-sentiment" "Economic sentiment"
    "The European Commission's monthly index combining the confidence of industry, services, \
    retail, construction and consumers; 100 is the long-term average. In Germany the ifo \
    Institute runs the business surveys." "BS-ESI-I"
    "index, long-term average = 100",
  confidence "industry-confidence" "Industrial confidence"
    "Monthly balance of manufacturers' answers on orders, stocks and expected output: positive \
    answers minus negative ones." "BS-ICI-BAL" "balance of answers, points",
  confidence "services-confidence" "Services confidence"
    "Monthly balance of service firms' answers on business and on past and expected demand."
    "BS-SCI-BAL" "balance of answers, points",
  confidence "consumer-confidence" "Consumer confidence"
    "Monthly balance of households' answers on their finances, the economy in general and major \
    purchases, past and expected." "BS-CSMCI-BAL"
    "balance of answers, points",
  -- Labour
  { id := "unemployment-rate", name := "Unemployment rate",
    description := "Unemployed people as a share of all people working or seeking work, as the \
      ILO defines and estimates it.",
    category := .labour, unit := "%", measure := .share,
    bounded := true, polarity := .lowerIsBetter,
    sources := #[wb "SL.UEM.TOTL.ZS"] },
  { id := "youth-unemployment-rate", name := "Youth unemployment rate",
    description := "Unemployed people aged 15–24 as a share of all people that age working or \
      seeking work.",
    category := .labour, unit := "%", measure := .share,
    bounded := true, polarity := .lowerIsBetter,
    sources := #[wb "SL.UEM.1524.ZS"] },
  { id := "unemployment-rate-long", name := "Registered unemployment rate",
    description := "Registered unemployed as a share of dependent civilian labour force \
      (Bundesagentur für Arbeit): West Germany until 1990, without the Saarland until 1958; \
      Germany from 1991. Higher than the ILO rate, which counts by a survey.",
    category := .labour, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[file "unemployment-ba" "Bundesagentur für Arbeit"
      "Arbeitslosigkeit im Zeitverlauf, Tabellen 1.1 and 2.1.1"
      "https://statistik.arbeitsagentur.de/Statistikdaten/Detail/Aktuell/iiia4/\
        alo-zeitreihe-dwo/alo-zeitreihe-dwo-b-0-xlsx.xlsx?__blob=publicationFile"] },
  { id := "youth-unemployment-long", name := "Youth unemployment rate (OECD)",
    description := "Unemployed persons aged 15–24 as a share of the labour force of that age, \
      from the labour force survey (OECD), from 1970: West Germany before 1991.",
    category := .labour, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[oecd "OECD.ELS.SAE,DSD_LFS@DF_LFS_INDIC,1.1" "UNE_RATE.PT_LF_SUB._T.Y15T24.UNE"] },
  { id := "employment-rate", name := "Employment rate (20–64)",
    description := "People aged 20–64 in work, as a share of all people that age.",
    category := .labour, unit := "%", measure := .share,
    bounded := true, polarity := .higherIsBetter,
    sources := #[es "lfsa_ergan" [("age", "Y20-64"), ("sex", "T"), ("citizen", "TOTAL"),
      ("unit", "PC")], wb "SL.EMP.TOTL.SP.ZS"] },
  { id := "female-labour-participation", name := "Women in the labour force",
    description := "Women aged 15 and over who work or seek work, as a share of all women that \
      age.",
    category := .labour, unit := "%", measure := .share,
    bounded := true, polarity := .higherIsBetter,
    sources := #[wb "SL.TLF.CACT.FE.ZS"] },
  { id := "minimum-wage", name := "Minimum wage",
    description := "The minimum wage set by law, per month, in euros (current prices); published \
      twice a year.",
    category := .labour, unit := "EUR per month", decimals := 0, polarity := .higherIsBetter,
    nominal := true, sources := #[es "earn_mw_cur" [("currency", "EUR")]] },
  { id := "net-earnings", name := "Take-home pay on the average wage",
    description := "Yearly take-home pay of a single person without children on the average \
      wage, in euros (current prices).",
    category := .income, unit := "EUR per year", decimals := 0, polarity := .higherIsBetter,
    nominal := true, sources := #[es "earn_nt_net" [("currency", "EUR"), ("estruct", "NET"),
      ("ecase", "P1_NCH_AW100")]] },
  -- Income and inequality
  { id := "median-income", name := "Median income",
    description := "Median yearly income after tax and benefits, adjusted for household size, in \
      euros (current prices).",
    category := .income, unit := "EUR per year", decimals := 0, polarity := .higherIsBetter,
    nominal := true, family := some "income-distribution", group := some "median",
    sources := #[es "ilc_di03" [("age", "TOTAL"), ("sex", "T"),
      ("statinfo", "MED_EI"), ("unit", "EUR")]] },
  { id := "poverty-risk-rate", name := "At risk of poverty",
    description := "Share of people whose income after tax and benefits, adjusted for household \
      size, is below 60% of the national median.",
    category := .income, unit := "%", measure := .share,
    bounded := true, polarity := .lowerIsBetter,
    sources := #[es "ilc_li02" [("age", "TOTAL"), ("sex", "T"), ("unit", "PC"),
      ("statinfo", "MED_EI"), ("rskpovth", "B_60")]] },
  { id := "poverty-or-exclusion-rate", name := "At risk of poverty or social exclusion",
    description := "Share of people who are at risk of poverty, who cannot afford seven or more \
      of thirteen basic things, or who live in a household where the adults work very little \
      (as the EU defines it for its 2030 target).",
    category := .income, unit := "%", measure := .share,
    bounded := true, polarity := .lowerIsBetter,
    sources := #[es "ilc_peps01n" [("age", "TOTAL"), ("sex", "T"), ("unit", "PC")]] },
  { id := "severe-deprivation-rate", name := "Severe material and social deprivation",
    description := "Share of people who cannot afford at least seven of thirteen things the EU \
      counts as needed for an adequate life.",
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
    description := "60% of the median income after tax and benefits, adjusted for household \
      size: the statistics count a single adult with less as at risk of poverty. Per month, in \
      euros (current prices).",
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
    description := "The minimum income the state guarantees a single adult without work, \
      housing aside: Sozialhilfe until 2004, Arbeitslosengeld II from 2005, Bürgergeld from \
      2023. The state pays rent and heating on top. Per month, in euros (current prices), from \
      the OECD's model of taxes and benefits.",
    category := .socialProtection, unit := "EUR per month", decimals := 0,
    polarity := .higherIsBetter, nominal := true,
    sources := #[minimumIncome "XDC.S_C0.Y4_6._Z.NO"] },
  { id := "minimum-income-single", name := "Minimum income with housing, single adult",
    description := "The basic benefit of a single adult without work, with the housing costs it \
      pays, as the OECD models it. Per month, in euros (current prices).",
    category := .socialProtection, unit := "EUR per month", decimals := 0,
    polarity := .higherIsBetter, nominal := true,
    sources := #[minimumIncome "XDC.S_C0.Y4_6._Z.YES"] },
  { id := "minimum-income-family", name := "Minimum income with housing, couple with two children",
    description := "The minimum income of a couple without work with two children aged four and \
      six, with child benefits and housing costs, as the OECD models it. Per month, in euros \
      (current prices).",
    category := .socialProtection, unit := "EUR per month", decimals := 0,
    polarity := .higherIsBetter, nominal := true,
    sources := #[minimumIncome "XDC.C_C2.Y4_6._Z.YES"] },
  { id := "minimum-income-adequacy", name := "Minimum income relative to the median",
    description := "The minimum income of a single adult without work, housing included, as a \
      share of the median household income after tax and benefits: how far the minimum lies \
      below the middle.",
    category := .socialProtection, unit := "% of median income", measure := .share,
    bounded := true, polarity := .higherIsBetter,
    sources := #[{ minimumIncome "PT_INC_DISP_HH_MEDIAN.S_C0.Y4_6._Z.YES" with scale := 1 }] },
  { id := "housing-cost-overburden", name := "Housing costs above 40% of income",
    description := "Share of people whose household spends more than 40% of its income after \
      tax and benefits on housing.",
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
  { id := "military-expenditure", name := "Military expenditure",
    description := "Military expenditure as a share of GDP (SIPRI): what the state spends on its \
      armed forces, a measure of how threatened it felt.",
    category := .publicFinance, unit := "% of GDP", measure := .share, bounded := true,
    polarity := .neutral, sources := #[wb "MS.MIL.XPND.GD.ZS"] },
  { id := "government-debt", name := "Government debt",
    description := "Gross debt of all levels of government, leaving out what they owe each \
      other (Maastricht definition), as a share of GDP.",
    category := .publicFinance, unit := "% of GDP", measure := .share,
    polarity := .lowerIsBetter,
    sources := #[es "gov_10dd_edpt1" [("na_item", "GD"), ("sector", "S13"),
      ("unit", "PC_GDP")]] },
  { id := "government-balance", name := "Government budget balance",
    description := "Surplus (+) or deficit (−) of all levels of government, as a share of GDP.",
    category := .publicFinance, unit := "% of GDP", measure := .share,
    polarity := .higherIsBetter, trend := some .level,
    sources := #[es "gov_10a_main" [("na_item", "B9"), ("sector", "S13"),
      ("unit", "PC_GDP")]] },
  { id := "government-expenditure", name := "Government spending",
    description := "Total spending of all levels of government, as a share of GDP.",
    category := .publicFinance, unit := "% of GDP", measure := .share, polarity := .neutral,
    sources := #[es "gov_10a_main" [("na_item", "TE"), ("sector", "S13"),
      ("unit", "PC_GDP")]] },
  { id := "tax-revenue", name := "Central government tax revenue",
    description := "Taxes paid to central government, as a share of GDP: without the taxes of \
      states and municipalities and without social contributions, so far below the tax ratio of \
      the whole state.",
    category := .publicFinance, unit := "% of GDP, central government only", measure := .share, polarity := .neutral,
    sources := #[wb "GC.TAX.TOTL.GD.ZS"] },
  -- Demography
  { id := "population", name := "Population",
    description := "People living in the country, estimated at mid-year. Polity divides by it to \
      show other series per person.",
    category := .demography, unit := "persons", decimals := 0, polarity := .neutral,
    sources := #[wb "SP.POP.TOTL"] },
  { id := "fertility-rate", name := "Fertility rate",
    description := "Children a woman would have if, at each age of her childbearing years, she \
      had them at this year's rate for that age.",
    category := .demography, unit := "births per woman", decimals := 2, polarity := .neutral,
    sources := #[wb "SP.DYN.TFRT.IN"] },
  { id := "old-age-dependency", name := "People 65+ per 100 of working age",
    description := "People of 65 and over per 100 aged 15 to 64.",
    category := .demography, unit := "per 100 aged 15 to 64", measure := .share,
    polarity := .neutral,
    sources := #[wb "SP.POP.DPND.OL"] },
  { id := "net-migration", name := "Net migration",
    description := "Immigrants minus emigrants in the year, as the national statistical offices \
      count them (Eurostat: immigration less emigration). For countries Eurostat does not cover, \
      the World Bank's figure, which for recent years is an estimate of the UN World Population \
      Prospects.",
    category := .demography, unit := "persons", measure := .balance, decimals := 0,
    polarity := .neutral,
    sources := #[{ es "migr_imm8" [("agedef", "COMPLET"), ("age", "TOTAL"), ("sex", "T"),
        ("unit", "NR")] with minus := some "migr_emi2" },
      wb "SM.POP.NETM"] },
  -- Health
  { id := "life-expectancy", name := "Life expectancy at birth",
    description := "Years a newborn would live if this year's death rate at each age held \
      throughout its life.",
    category := .health, unit := "years", polarity := .higherIsBetter,
    sources := #[wb "SP.DYN.LE00.IN"] },
  { id := "infant-mortality", name := "Infant mortality",
    description := "Deaths before the age of one per 1,000 live births.",
    category := .health, unit := "per 1,000 live births", polarity := .lowerIsBetter,
    sources := #[wb "SP.DYN.IMRT.IN"] },
  { id := "health-expenditure", name := "Health spending",
    description := "Current spending on health, public and private, as a share of GDP.",
    category := .health, unit := "% of GDP", measure := .share, polarity := .neutral,
    sources := #[wb "SH.XPD.CHEX.GD.ZS"] },
  { id := "health-spending-pps", name := "Health spending per person",
    description := "Current spending on health, public and private, per inhabitant, in \
      purchasing power standards: euros adjusted for the price level of each country.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "TOT_HC"] },
  { id := "health-inpatient-pps", name := "Inpatient care",
    description := "Curative and rehabilitative care of patients admitted to hospital overnight or \
      longer.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC11_21"] },
  { id := "health-day-care-pps", name := "Day care",
    description := "Curative and rehabilitative care of patients admitted and discharged the same \
      day.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC12_22"] },
  { id := "health-outpatient-pps", name := "Outpatient care",
    description := "Curative and rehabilitative care of patients who are not admitted: doctors' \
      practices, dentists, hospital outpatient departments.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC13_23"] },
  { id := "health-home-care-pps", name := "Home care",
    description := "Curative and rehabilitative care at the patient's home.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC14_24"] },
  { id := "health-long-term-care-pps", name := "Long-term care (health)",
    description := "The health part of long-term care: nursing for people who depend on help over \
      a long time.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC3"] },
  { id := "health-ancillary-pps", name := "Ancillary services",
    description := "Laboratory tests, imaging and patient transport, where not part of a \
      treatment.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC4"] },
  { id := "health-pharmaceuticals-pps", name := "Medicines",
    description := "Medicines and other medical goods that do not last, bought outside a hospital \
      stay.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC51"] },
  { id := "health-appliances-pps", name := "Therapeutic appliances",
    description := "Glasses, hearing aids, wheelchairs and other medical goods that last.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC52"] },
  { id := "health-prevention-pps", name := "Prevention",
    description := "Preventive care (SHA function HC.6): programmes whose primary purpose is to \
      avoid disease or to find it early, such as information campaigns, vaccination, screening, \
      health checks and the surveillance of disease, in purchasing power standards per \
      inhabitant (current prices). Prevention given in an ordinary consultation, and preventive \
      medicines, are counted under curative care and medical goods.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC6"] },
  { id := "health-prevention-share", name := "Prevention, share of health spending",
    description := "Preventive care (SHA function HC.6) as a share of current health \
      expenditure.",
    category := .health, unit := "% of health spending", decimals := 2, measure := .share,
    bounded := true, polarity := .neutral,
    sources := #[es "hlth_sha11_hc" [("icha11_hc", "HC6"), ("unit", "PC_CHE")]] },
  { id := "health-prevention-nac", name := "Prevention, national currency",
    description := "Preventive care (SHA function HC.6) per inhabitant, in the national currency \
      (current prices).",
    category := .health, unit := "national currency per person", decimals := 0,
    polarity := .neutral, nominal := true,
    sources := #[es "hlth_sha11_hc" [("icha11_hc", "HC6"), ("unit", "NAC_HAB")]] },
  { id := "health-prevention-information-pps", name := "Information, education and counselling",
    description := "Prevention programmes of information, education and counselling (HC.6.1): \
      campaigns against smoking, drink and drugs, advice on nutrition and on maternal and child \
      health; in PPS per inhabitant.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC61"] },
  { id := "health-prevention-immunisation-pps", name := "Immunisation programmes",
    description := "Vaccination in organised programmes (HC.6.2), the vaccine and its giving; \
      vaccinations outside a programme are mostly counted as curative care. In PPS per \
      inhabitant.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC62"] },
  { id := "health-prevention-detection-pps", name := "Early disease detection",
    description := "Programmes of early disease detection (HC.6.3), such as screening for \
      cancer; in PPS per inhabitant.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC63"] },
  { id := "health-prevention-monitoring-pps", name := "Healthy condition monitoring",
    description := "Programmes that monitor the health of people who are well (HC.6.4): \
      check-ups, antenatal and child check-ups, school health services and occupational health \
      care; in PPS per inhabitant.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC64"] },
  { id := "health-prevention-surveillance-pps",
    name := "Epidemiological surveillance and disease control",
    description := "Epidemiological surveillance and risk and disease control programmes \
      (HC.6.5): the monitoring of infectious and other disease, the control of outbreaks and, in \
      the pandemic, much of the testing and contact tracing; in PPS per inhabitant.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC65"] },
  { id := "health-prevention-government-pps", name := "Prevention paid by government",
    description := "Preventive care (HC.6) paid through government schemes (HF.1.1): state, \
      regional and local authorities, the public health service among them; in PPS per \
      inhabitant.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[es "hlth_sha11_hchf" [("icha11_hc", "HC6"), ("icha11_hf", "HF11"),
      ("unit", "PPS_HAB")]] },
  { id := "health-prevention-insurance-pps", name := "Prevention paid by compulsory insurance",
    description := "Preventive care (HC.6) paid through compulsory health insurance (HF.1.2 and \
      HF.1.3), in Germany above all the statutory health insurance; in PPS per \
      inhabitant.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[es "hlth_sha11_hchf" [("icha11_hc", "HC6"), ("icha11_hf", "HF12_13"),
      ("unit", "PPS_HAB")]] },
  { id := "health-prevention-enterprises-pps", name := "Prevention paid by employers",
    description := "Preventive care (HC.6) paid by enterprises for their employees (HF.2.3), \
      mostly occupational health care; in PPS per inhabitant.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[es "hlth_sha11_hchf" [("icha11_hc", "HC6"), ("icha11_hf", "HF23"),
      ("unit", "PPS_HAB")]] },
  { id := "health-prevention-households-pps", name := "Prevention paid by households",
    description := "Preventive care (HC.6) paid by households directly (HF.3); in PPS per \
      inhabitant.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[es "hlth_sha11_hchf" [("icha11_hc", "HC6"), ("icha11_hf", "HF3"),
      ("unit", "PPS_HAB")]] },
  { id := "health-covid-testing-pps", name := "COVID-19 testing and contact tracing",
    description := "Eurostat's memorandum item of the health accounts for the cost of testing \
      and contact tracing for COVID-19 (HCCOV.2), whatever function it is booked under; in PPS \
      per inhabitant.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HCCOV2"] },
  { id := "health-covid-vaccination-pps", name := "COVID-19 vaccination",
    description := "Eurostat's memorandum item of the health accounts for the cost of \
      vaccination against COVID-19 (HCCOV.3), whatever function it is booked under; in PPS per \
      inhabitant.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HCCOV3"] },
  { id := "health-administration-pps", name := "Administration",
    description := "Running the health system and its financing: ministries, health insurers.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC7"] },
  { id := "health-hospitals-pps", name := "Hospitals",
    description := "Spending on everything hospitals provide.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hp" "icha11_hp" "HP1"] },
  { id := "health-residential-pps", name := "Nursing homes",
    description := "Spending on residential long-term care facilities.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hp" "icha11_hp" "HP2"] },
  { id := "health-ambulatory-pps", name := "Doctors' practices and ambulatory care",
    description := "Spending on practices of doctors, dentists and other practitioners, and on \
      home care providers.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hp" "icha11_hp" "HP3"] },
  { id := "health-retail-pps", name := "Pharmacies and other retailers",
    description := "Spending on what pharmacies and other retailers of medical goods sell.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hp" "icha11_hp" "HP5"] },
  { id := "health-insurers-pps", name := "Insurers and administration",
    description := "Spending on the agencies that run health financing: ministries, social and \
      private health insurers.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hp" "icha11_hp" "HP7"] },
  { id := "health-general-outpatient-pps", name := "General outpatient care",
    description := "Outpatient care by general practitioners and family doctors.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC131"] },
  { id := "health-dental-pps", name := "Dental care",
    description := "Outpatient care by dentists, with the dentures and braces fitted as part of \
      it.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC132"] },
  { id := "health-specialised-outpatient-pps", name := "Specialised outpatient care",
    description := "Outpatient care by specialist doctors, in their own practices or in the \
      outpatient departments of hospitals.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC133"] },
  { id := "health-other-outpatient-pps", name := "Other outpatient care",
    description := "Outpatient curative care that is not general, dental or specialised medical \
      care: physiotherapy, psychotherapy, midwives and other practitioners.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC139"] },
  { id := "health-outpatient-rehabilitation-pps", name := "Outpatient rehabilitation",
    description := "Rehabilitative care of patients who are not admitted.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC23"] },
  { id := "health-laboratory-pps", name := "Laboratory services",
    description := "Laboratory tests billed on their own, outside a stay in hospital.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC41"] },
  { id := "health-imaging-pps", name := "Imaging services",
    description := "X-rays, scans and other imaging billed on their own, outside a stay in \
      hospital.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC42"] },
  { id := "health-transport-pps", name := "Patient transport",
    description := "Ambulances and other transport of patients, emergency rescue included.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC43"] },
  { id := "health-prescribed-medicines-pps", name := "Prescribed medicines",
    description := "Medicines bought on a prescription, outside a stay in hospital.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC511"] },
  { id := "health-otc-medicines-pps", name := "Medicines without prescription",
    description := "Medicines bought over the counter, outside a stay in hospital.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC512"] },
  { id := "health-medical-nondurables-pps", name := "Other medical consumables",
    description := "Bandages, syringes, test strips and other medical goods that do not last, \
      bought outside a stay in hospital.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hc" "icha11_hc" "HC513"] },
  { id := "health-medical-practices-pps", name := "Medical practices",
    description := "Spending on the practices of general practitioners and specialist doctors.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hp" "icha11_hp" "HP31"] },
  { id := "health-dental-practices-pps", name := "Dental practices",
    description := "Spending on dentists' practices.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hp" "icha11_hp" "HP32"] },
  { id := "health-other-practitioners-pps", name := "Other health practitioners",
    description := "Spending on the practices of physiotherapists, psychotherapists, midwives and \
      other practitioners who are not doctors.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hp" "icha11_hp" "HP33"] },
  { id := "health-other-practitioners-nac", name := "Other health practitioners, in all",
    description := "Spending on the practices of physiotherapists, psychotherapists, midwives and \
      other practitioners who are not doctors, in millions of the national currency (current \
      prices).",
    category := .health, unit := "million national currency", decimals := 0,
    polarity := .neutral, nominal := true,
    sources := #[es "hlth_sha11_hp" [("icha11_hp", "HP33"), ("unit", "MIO_NAC")]] },
  { id := "psychotherapy-public", name := "Psychotherapy paid by public insurance",
    description := "What statutory or social health insurance pays for outpatient psychotherapy, \
      in millions of the national currency (current prices), from national sources that each \
      count something different. Germany: the statutory health insurance's account of \
      psychotherapy outside the doctors' budgets, which pays psychological and child \
      psychotherapists and also doctors who give psychotherapy. Switzerland: psychological \
      psychotherapy that compulsory health insurance pays on a doctor's order since 2022, in \
      practices and in hospitals' outpatient departments. Austria: what the social insurers spent \
      on psychotherapy, in kind and as subsidies to what patients pay themselves.",
    category := .health, unit := "million national currency", decimals := 0,
    polarity := .neutral, nominal := true,
    sources := #[
      file "psychotherapy-gkv" "Bundesministerium für Gesundheit"
        "Gesetzliche Krankenversicherung, Endgültige Rechnungsergebnisse (KJ1), Konto 04003 \
          Extrabudgetäre psychotherapeutische Leistungen, alle Kassen"
        "https://www.bundesgesundheitsministerium.de/themen/krankenversicherung/zahlen-und-fakten-zur-krankenversicherung/finanzergebnisse",
      file "psychotherapy-okp" "Obsan"
        "Monitoring der psychologischen Psychotherapie, Obsan Bericht 07/2025, Tabelle T 7.3 \
          (2024 hochgerechnet)"
        "https://www.obsan.admin.ch/sites/default/files/2025-08/obsan_07_2025_bericht.pdf",
      file "psychotherapy-social-insurance" "ÖBVP"
        "Factsheet Versorgung mit Psychotherapie, 2026"
        "https://www.psychotherapie.at/sites/default/files/downloads/OEBVP-Factsheet-Versorgung-2026-02-26.pdf"] },
  { id := "remedies-public", name := "Remedies paid by statutory health insurance",
    description := "What Germany's statutory health insurance pays for physiotherapy, occupational \
      and speech therapy, podiatry and nutritional therapy prescribed by doctors (Heilmittel), in \
      millions of euros (current prices).",
    category := .health, unit := "million national currency", decimals := 0,
    polarity := .neutral, nominal := true,
    sources := #[file "remedies-gkv" "Bundesministerium für Gesundheit"
      "Gesetzliche Krankenversicherung, Endgültige Rechnungsergebnisse (KJ1), Summe Heilmittel, \
        alle Kassen"
      "https://www.bundesgesundheitsministerium.de/themen/krankenversicherung/zahlen-und-fakten-zur-krankenversicherung/finanzergebnisse"] },
  { id := "health-ambulatory-centres-pps", name := "Ambulatory health centres",
    description := "Spending on centres in which several kinds of practitioners treat outpatients \
      together, such as polyclinics and dialysis centres.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hp" "icha11_hp" "HP34"] },
  { id := "health-home-care-providers-pps", name := "Home health care providers",
    description := "Spending on services that nurse and treat people at home.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hp" "icha11_hp" "HP35"] },
  { id := "health-ancillary-providers-pps", name := "Providers of ancillary services",
    description := "Spending on laboratories, imaging centres, ambulance and rescue services \
      working on their own.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hp" "icha11_hp" "HP4"] },
  { id := "health-pharmacies-pps", name := "Pharmacies",
    description := "Spending on what pharmacies sell.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hp" "icha11_hp" "HP51"] },
  { id := "health-appliance-retailers-pps", name := "Retailers of medical appliances",
    description := "Spending on opticians, hearing aid shops and other sellers of medical goods \
      that last.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hp" "icha11_hp" "HP52"] },
  { id := "health-other-retailers-pps", name := "Other retailers of medical goods",
    description := "Spending on medical goods bought from sellers other than pharmacies and \
      appliance retailers.",
    category := .health, unit := "PPS per person", decimals := 0, polarity := .neutral,
    sources := #[sha "hlth_sha11_hp" "icha11_hp" "HP59"] },
  { id := "health-spending-nac", name := "Health spending per person, national currency",
    description := "Current spending on health, public and private, per inhabitant, in the \
      national currency (current prices): the counterpart of the average wage.",
    category := .health, unit := "national currency per person", decimals := 0,
    polarity := .neutral, nominal := true,
    sources := #[es "hlth_sha11_hc" [("icha11_hc", "TOT_HC"), ("unit", "NAC_HAB")]] },
  { id := "average-wage", name := "Average annual wage",
    description := "Average gross annual wage per full-time equivalent employee in the whole \
      economy, in the national currency (current prices), as the OECD compiles it from the \
      national accounts: wages and salaries, without the employers' social contributions.",
    category := .labour, unit := "national currency per year", decimals := 0,
    polarity := .higherIsBetter, nominal := true,
    sources := #[oecd "OECD.ELS.SAE,DSD_EARNINGS@AV_AN_WAGE,1.0" "WG..A.V.MEAN._Z"] },
  { id := "health-compulsory", name := "Paid by the state and compulsory insurance",
    description := "The share of health spending paid by government schemes and compulsory health \
      insurance.",
    category := .health, unit := "% of health spending", measure := .share, bounded := true,
    polarity := .neutral,
    sources := #[es "hlth_sha11_hf" [("icha11_hf", "HF1"), ("unit", "PC_CHE")]] },
  { id := "health-voluntary", name := "Paid by voluntary insurance",
    description := "The share of health spending paid by voluntary health insurance and other \
      voluntary schemes.",
    category := .health, unit := "% of health spending", measure := .share, bounded := true,
    polarity := .neutral,
    sources := #[es "hlth_sha11_hf" [("icha11_hf", "HF2"), ("unit", "PC_CHE")]] },
  { id := "health-out-of-pocket", name := "Paid by households directly",
    description := "The share of health spending households pay themselves, at the point of care.",
    category := .health, unit := "% of health spending", measure := .share, bounded := true,
    polarity := .neutral,
    sources := #[es "hlth_sha11_hf" [("icha11_hf", "HF3"), ("unit", "PC_CHE")]] },
  { id := "treatable-mortality", name := "Treatable mortality",
    description := "Deaths before the age of 75 that timely and effective health care could \
      have avoided, per 100,000 people, standardised for age.",
    category := .health, unit := "per 100,000", decimals := 1, polarity := .lowerIsBetter,
    sources := #[es "hlth_cd_apr" [("mortalit", "TRT"), ("sex", "T"), ("icd10", "TOTAL"),
      ("unit", "RT")]] },
  { id := "preventable-mortality", name := "Preventable mortality",
    description := "Deaths before the age of 75 that public health and prevention could have \
      avoided, per 100,000 people, standardised for age.",
    category := .health, unit := "per 100,000", decimals := 1, polarity := .lowerIsBetter,
    sources := #[es "hlth_cd_apr" [("mortalit", "PRVT"), ("sex", "T"), ("icd10", "TOTAL"),
      ("unit", "RT")]] },
  { id := "life-expectancy-65", name := "Life expectancy at 65",
    description := "Years a person of 65 would still live if this year's death rate at each age \
      held for the rest of their life.",
    category := .health, unit := "years", polarity := .higherIsBetter,
    sources := #[es "demo_mlexpec" [("sex", "T"), ("age", "Y65"), ("unit", "YR")]] },
  { id := "healthy-life-years", name := "Healthy life years at birth",
    description := "Years a newborn would live without being limited in everyday activities, \
      from the European survey of income and living conditions.",
    category := .health, unit := "years", polarity := .higherIsBetter,
    sources := #[es "hlth_hlye" [("sex", "T"), ("unit", "YR"), ("hlth_hle", "HLY_Y0")]] },
  { id := "healthy-life-years-65", name := "Healthy life years at 65",
    description := "Years a person of 65 would still live without being limited in everyday \
      activities.",
    category := .health, unit := "years", polarity := .higherIsBetter,
    sources := #[es "hlth_hlye" [("sex", "T"), ("unit", "YR"), ("hlth_hle", "HLY_Y65")]] },
  { id := "unmet-medical-needs", name := "Unmet need for medical care",
    description := "Share of people of 16 and over who needed a medical examination in the past \
      year but did not get one because it was too expensive, too far or the waiting list too \
      long.",
    category := .health, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[es "hlth_silc_08" [("quant_inc", "TOTAL"), ("reason", "TXP_TFAR_WLIST"),
      ("age", "Y_GE16"), ("sex", "T"), ("unit", "PC")]] },
  { id := "unmet-medical-needs-poorest", name := "Unmet need for medical care, poorest fifth",
    description := "The same, for the fifth of people with the lowest incomes.",
    category := .health, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[es "hlth_silc_08" [("quant_inc", "QU1"), ("reason", "TXP_TFAR_WLIST"),
      ("age", "Y_GE16"), ("sex", "T"), ("unit", "PC")]] },
  { id := "activity-limitation", name := "Limited in everyday activities",
    description := "Share of people of 16 and over who say that for at least six months a health \
      problem has limited them somewhat or severely in activities people usually do (the Global \
      Activity Limitation Indicator of EU-SILC). The answers depend on the wording of the question \
      in each language and on how it is asked: in Germany since 2020 mostly on a form or online, \
      within the Mikrozensus.",
    category := .health, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[es "hlth_silc_06" [("lev_limit", "SM_SEV"), ("wstatus", "POP"),
      ("age", "Y_GE16"), ("sex", "T"), ("unit", "PC")]] },
  { id := "good-health", name := "Health felt good or very good",
    description := "Share of people of 16 and over who call their health good or very good, \
      from EU-SILC.",
    category := .health, unit := "%", measure := .share, bounded := true,
    polarity := .higherIsBetter,
    sources := #[es "hlth_silc_01" [("levels", "VG_G"), ("wstatus", "POP"),
      ("age", "Y_GE16"), ("sex", "T"), ("unit", "PC")]] },
  { id := "sick-leave", name := "Sick leave",
    description := "Weeks of sick leave per full-time employee and year, from labour force \
      surveys: what dependent employees who usually work full-time say about their absence for \
      illness in the survey's reference week, full and part weeks together, as the OECD compiles \
      it. It is not taken from the records of insurers or employers. Neither more nor less is \
      better in itself: sick pay and its rules differ between countries, and people who work \
      while ill are not healthier for it. Germany's survey moved into the Mikrozensus in 2020, \
      which leaves a gap and a break in its series.",
    category := .health, unit := "weeks per year", polarity := .neutral,
    sources := #[oecd "OECD.ELS.HD,DSD_HEALTH_STAT@DF_AWDI,1.1"
      "A.WKAB.WK_Y_PS._T._T._Z._Z._Z._Z._Z._Z._Z"] },
  unmetFor "unmet-medical-cost" "cost" "it was too expensive" "TXP",
  unmetFor "unmet-medical-waiting" "waiting" "the waiting list was too long" "WLIST",
  unmetFor "unmet-medical-distance" "distance" "it was too far to travel" "TFAR",
  { id := "physicians", name := "Practising doctors",
    description := "Doctors who treat patients, per 100,000 people.",
    category := .health, unit := "per 100,000", decimals := 0, polarity := .neutral,
    sources := #[es "hlth_rs_prs2" [("unit", "P_HTHAB"), ("wstatus", "PRACT"),
      ("med_spec", "PHYS")]] },
  { id := "nurses", name := "Practising nurses",
    description := "Nurses who care for patients, per 100,000 people.",
    category := .health, unit := "per 100,000", decimals := 0, polarity := .neutral,
    sources := #[es "hlth_rs_prs2" [("unit", "P_HTHAB"), ("wstatus", "PRACT"),
      ("med_spec", "NRS")]] },
  { id := "hospital-beds", name := "Hospital beds",
    description := "Beds in hospitals, per 100,000 people.",
    category := .health, unit := "per 100,000", decimals := 0, polarity := .neutral,
    sources := #[es "hlth_rs_bds1" [("unit", "P_HTHAB"), ("facility", "HBEDT"),
      ("hlthcare", "TOTAL")]] },
  { id := "hospital-stay", name := "Average stay in hospital",
    description := "Days an inpatient stays in hospital for curative care, on average.",
    category := .health, unit := "days", decimals := 1, polarity := .neutral,
    sources := #[es "hlth_co_inpagg" [("hlthcare", "TOTAL"), ("indic_he", "ALOS"),
      ("unit", "NR")]] },
  -- Education
  { id := "education-expenditure", name := "Public spending on education",
    description := "Government spending on education, as a share of GDP.",
    category := .education, unit := "% of GDP", measure := .share, polarity := .neutral,
    sources := #[wb "SE.XPD.TOTL.GD.ZS"] },
  { id := "internet-users", name := "Internet users",
    description := "Share of the population that used the internet in the last three months.",
    category := .education, unit := "%", measure := .share,
    bounded := true, polarity := .higherIsBetter,
    sources := #[wb "IT.NET.USER.ZS"] },
  -- Environment
  { id := "co2-per-capita", name := "CO₂ emissions per person",
    description := "Carbon dioxide emitted per person, not counting land use.",
    category := .environment, unit := "t CO₂ per person", decimals := 2,
    polarity := .lowerIsBetter, sources := #[wb "EN.GHG.CO2.PC.CE.AR5"] },
  { id := "renewable-energy-share", name := "Share of renewable energy",
    description := "Renewable energy as a share of all the energy that end users consume.",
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
    description := "Share of 18 to 24-year-olds who have at most lower secondary schooling and \
      are not in education or training.",
    category := .education, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[es "edat_lfse_14" [("sex", "T"), ("age", "Y18-24"), ("wstatus", "POP"),
      ("unit", "PC")]] },
  { id := "neet-rate", name := "Young people not in work or education",
    description := "Share of 15 to 29-year-olds neither in work nor in education or training.",
    category := .education, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[es "edat_lfse_20" [("sex", "T"), ("age", "Y15-29"), ("wstatus", "NEMP"),
      ("unit", "PC")]] },
  { id := "tertiary-attainment", name := "Higher education, 25 to 34-year-olds",
    description := "Share of 25 to 34-year-olds with higher education: a university \
      degree, a master craftsman's or technician's certificate, or equivalent (ISCED 5–8).",
    category := .education, unit := "%", measure := .share, bounded := true,
    polarity := .higherIsBetter,
    sources := #[es "edat_lfse_03" [("sex", "T"), ("age", "Y25-34"), ("isced11", "ED5-8"),
      ("unit", "PC")]] },
  -- Democracy and politics
  { id := "liberal-democracy", name := "Liberal democracy index",
    description := "V-Dem's index of free and fair elections, freedom of association and \
      expression, civil liberties, the rule of law and checks on the executive, from 0 to 1, \
      from the judgement of experts on each country. For Germany, the years 1949–1990 are the \
      scores of West Germany.",
    category := .politics, unit := "index, 0–1", measure := .share, decimals := 2,
    polarity := .higherIsBetter,
    merge := true,
    sources := vdem "liberal-democracy-index" "libdem_vdem__estimate_best" },
  { id := "electoral-democracy", name := "Electoral democracy index",
    description := "V-Dem's index of how far citizens choose their rulers in free and fair \
      elections in which all adults may vote, with freedom of association and expression, from \
      0 to 1. For Germany, the years 1949–1990 are the scores of West Germany.",
    category := .politics, unit := "index, 0–1", measure := .share, decimals := 2,
    polarity := .higherIsBetter,
    merge := true,
    sources := vdem "electoral-democracy-index" "electdem_vdem__estimate_best" },
  { id := "corruption-perceptions", name := "Corruption Perceptions Index",
    description := "Transparency International's score of how corrupt the public sector seems, \
      from 0 (highly corrupt) to 100 (very clean); comparable from 2012.",
    category := .politics, unit := "score, 0–100", measure := .share, decimals := 0,
    bounded := true, polarity := .higherIsBetter,
    sources := #[owid "ti-corruption-perception-index" "cpi_score"] },
  { id := "press-freedom", name := "Press freedom score",
    description := "Reporters Without Borders' World Press Freedom Index, from 0 to 100 (higher \
      is freer), combining five scores: the political, economic, legal and social context and \
      the safety of journalists. Comparable from 2022, when the method changed.",
    category := .politics, unit := "score, 0–100", measure := .share, bounded := true,
    polarity := .higherIsBetter, sources := #[rsf "Score"] },
  { id := "journalist-safety", name := "Safety of journalists",
    description := "The safety score of RSF's World Press Freedom Index, from 0 to 100: \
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
  { id := "youth-confidence", name := "Young people confident about society's future (15–24, West)",
    description := "Share of 15- to 24-year-olds in West Germany who see the future of society \
      with confidence rather than gloomily, in the Shell youth studies 1981–2010 (those \
      undecided left out). From the time series \"Zeitreihenvergleich zur Einschätzung der \
      gesellschaftlichen Zukunft\" of the 16th study (2010, TNS Infratest), as reproduced by the \
      LVR-Landesjugendamt Rheinland (page 23): no copy at the publisher was found online. The \
      values 1981–2006 are also in the 2006 study (Jugend 2006, p. 101). Waves are dated by the \
      year of the study; those of 1992, 1997 and 2000 were surveyed the year before.",
    category := .politics, unit := "% of 15–24-year-olds", measure := .share, decimals := 0,
    bounded := true, polarity := .higherIsBetter,
    sources := #[file "shell-society-15-24-west" "Shell Jugendstudie"
      "Zeitreihenvergleich zur Einschätzung der gesellschaftlichen Zukunft, 16. Shell \
        Jugendstudie 2010 (TNS Infratest), p. 23 of the LVR reproduction"
      "https://www.wiehl.de/dateien/2012/shell-studie.pdf"] },
  { id := "youth-confidence-12-25", name := "Young people confident about society's future (12–25)",
    description := "Share of 12- to 25-year-olds in Germany who see the future of society with \
      confidence, from the summaries of the Shell youth studies 2006 (p. 2, which also gives the \
      value of 2002), 2015 (p. 3), 2019 (p. 20) and 2024 (p. 26). Not comparable with the 15–24 \
      series of the West.",
    category := .politics, unit := "% of 12–25-year-olds", measure := .share, decimals := 0,
    bounded := true, polarity := .higherIsBetter,
    sources := #[file "shell-society-12-25" "Shell Jugendstudie"
      "Zusammenfassungen der Shell Jugendstudien 2006 (with 2002), 2015, 2019 und 2024"
      "https://www.shell.de/about-us/initiatives/shell-youth-study-2024.html"] },
  { id := "youth-suicide-rate", name := "Suicide rate, 15–24",
    description := "Suicides of people aged 15–24 per 100,000 of that age, from the WHO \
      Mortality Database: West Germany until 1990 (without West Berlin until 1961), Germany from \
      1991. The classification of causes changed in 1968, 1979 and 1998. The WHO files give no \
      rate after 2020: German deaths of 2021 and 2022 are published with small cells suppressed \
      and without population.",
    category := .health, unit := "per 100,000 aged 15–24", decimals := 1,
    polarity := .lowerIsBetter,
    sources := #[file "suicide-15-24-who" "WHO" "WHO Mortality Database, raw data files"
      "https://www.who.int/data/data-collection-tools/who-mortality-database"] },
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
      gross hourly wage, from the Structure of Earnings Survey, held every four years.",
    category := .labour, unit := "% of employees", measure := .share, bounded := true,
    polarity := .lowerIsBetter, sources := #[es "earn_ses_pub1s" [("sex", "T")]] },
  { id := "net-earnings-family", name := "Take-home pay of a family on the average wage",
    description := "Yearly take-home pay, child benefit included, of a couple with two children \
      and one earner on the average wage, in euros (current prices).",
    category := .income, unit := "EUR per year", decimals := 0, polarity := .higherIsBetter,
    nominal := true, sources := #[es "earn_nt_net" [("currency", "EUR"), ("estruct", "NET"),
      ("ecase", "CPL_CH2_AW100")]] },
  { id := "poverty-rate-families", name := "Poverty risk of households with children",
    description := "Share of people in households with dependent children who are at risk of \
      poverty.",
    category := .income, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[es "ilc_li03" [("hhcomp", "DCH"), ("statinfo", "MED_EI"), ("rskpovth", "B_60"),
      ("unit", "PC")]] },
  { id := "poverty-rate-childless", name := "Poverty risk of households without children",
    description := "Share of people in households without dependent children who are at risk of \
      poverty.",
    category := .income, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[es "ilc_li03" [("hhcomp", "NDCH"), ("statinfo", "MED_EI"), ("rskpovth", "B_60"),
      ("unit", "PC")]] },
  { id := "poverty-rate-65plus", name := "Poverty risk at 65 and over",
    description := "Share of people aged 65 and over who are at risk of poverty.",
    category := .income, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[es "ilc_li02" [("age", "Y_GE65"), ("sex", "T"), ("unit", "PC"),
      ("statinfo", "MED_EI"), ("rskpovth", "B_60")]] },
  { id := "employment-rate-60-64", name := "Employment rate (60–64)",
    description := "People aged 60–64 in work, as a share of all people that age.",
    category := .labour, unit := "%", measure := .share, bounded := true,
    polarity := .higherIsBetter,
    sources := #[es "lfsa_ergan" [("age", "Y60-64"), ("sex", "T"), ("citizen", "TOTAL"),
      ("unit", "PC")]] },
  { id := "employment-rate-65-69", name := "Employment rate (65–69)",
    description := "People aged 65–69 in work, as a share of all people that age.",
    category := .labour, unit := "%", measure := .share, bounded := true,
    polarity := .higherIsBetter,
    sources := #[es "lfsa_ergan" [("age", "Y65-69"), ("sex", "T"), ("citizen", "TOTAL"),
      ("unit", "PC")]] },
  { id := "pension-expenditure", name := "Public spending on old-age pensions",
    description := "Spending of all levels of government on old age (COFOG 10.2), as a share of \
      GDP.",
    category := .publicFinance, unit := "% of GDP", measure := .share, polarity := .neutral,
    sources := #[es "gov_10a_exp" [("cofog99", "GF1002"), ("na_item", "TE"), ("sector", "S13"),
      ("unit", "PC_GDP")]] },
  { id := "out-of-pocket-health", name := "Out-of-pocket health spending",
    description := "Health spending that households pay themselves, as a share of current \
      health spending.",
    category := .health, unit := "% of health spending", measure := .share, bounded := true,
    polarity := .lowerIsBetter, sources := #[wb "SH.XPD.OOPC.CH.ZS"] },
  { id := "renewable-heating", name := "Renewable energy in heating and cooling",
    description := "Renewable energy as a share of the energy used for heating and cooling.",
    category := .environment, unit := "%", measure := .share, bounded := true,
    polarity := .higherIsBetter,
    sources := #[es "nrg_ind_ren" [("nrg_bal", "REN_HEAT_CL"), ("unit", "PC")]] },
  { id := "overburden-tenants", name := "Tenants spending over 40% of income on housing",
    description := "Share of tenants paying a market rent whose household spends more than 40% \
      of its income after tax and benefits on housing.",
    category := .housing, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[es "ilc_lvho07c" [("tenure", "RENT_MKT"), ("unit", "PC")]] },
  hicp "electricity-prices" "Electricity prices" "Consumer prices of electricity for the home."
    "CP0451",
  { id := "investment-share", name := "Investment",
    description := "Investment of the whole economy in buildings, machines and other assets \
      used for more than a year, as a share of GDP.",
    category := .economy, unit := "% of GDP", measure := .share, polarity := .higherIsBetter,
    sources := #[es "nama_10_gdp" [("na_item", "P51G"), ("unit", "PC_GDP")]] },
  -- Pensions across countries
  { id := "public-pension-spending", name := "Public spending on pensions",
    description := "Public spending on cash pensions for the old and for survivors, as a share of \
      GDP, as the OECD counts it for all its members (civil servants' pensions included).",
    category := .publicFinance, unit := "% of GDP", measure := .share, polarity := .neutral,
    sources := #[pag "PEP.PT_B1GQ._Z._Z._Z"] },
  { id := "private-pension-spending", name := "Private spending on old-age benefits",
    description := "Benefits for the old and for survivors from private schemes, compulsory and \
      voluntary (occupational and personal pensions), as a share of GDP.",
    category := .socialProtection, unit := "% of GDP", measure := .share, polarity := .neutral,
    sources := #[oecd "OECD.ELS.SPD,DSD_SOCX_AGG@DF_PUB_PRV" "A.SOCX.PT_B1GQ.ES20_30._T.TP01._Z"] },
  { id := "pension-assets", name := "Pension assets",
    description := "Wealth set aside for retirement, in pension funds, insurance contracts, \
      firms' book reserves and other forms, as a share of GDP.",
    category := .socialProtection, unit := "% of GDP", measure := .share, decimals := 0,
    polarity := .neutral,
    sources := #[oecd "OECD.DAF.CM,DSD_FP@DF_PA" "A.1000.PT_B1GQ._T._T._T"] },
  { id := "old-age-relative-income", name := "Relative income of people 66+",
    description := "Income after tax and benefits, adjusted for household size, of people aged \
      66 and over, as a share of that of the whole population.",
    category := .socialProtection, unit := "% of the population's income", measure := .share,
    polarity := .higherIsBetter, sources := #[pag "EDIOP.PT_B6N_A._Z.Y_GE66._Z"] },
  { id := "median-income-oecd", name := "Median income (OECD)",
    description := "Median income after tax and benefits, adjusted for household size, of the \
      whole population, in the national currency (current prices): half the people have more, \
      half less.",
    category := .income, unit := "national currency", measure := .level, decimals := 0,
    polarity := .higherIsBetter, nominal := true, sources := #[idd "_T"] },
  { id := "median-income-66", name := "Median income of people 66+",
    description := "Median income after tax and benefits, adjusted for household size, of people \
      over 65, in the national currency (current prices).",
    category := .income, unit := "national currency", measure := .level, decimals := 0,
    polarity := .higherIsBetter, nominal := true, sources := #[idd "Y_GT65"] },
  { id := "old-age-poverty", name := "Poverty of people 66+",
    description := "Share of people aged 66 and over with less than half the median income after \
      tax and benefits, adjusted for household size.",
    category := .socialProtection, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter, sources := #[pag "OAIP.PT_POP_SEX_AGE._T.Y_GE66._Z"] },
  { id := "pension-replacement-rate", name := "Pension as a share of pay (compulsory schemes)",
    description := "The net pension from compulsory schemes of a man who starts work at 22 in \
      2024 on average earnings, as a share of his net earnings before retirement.",
    category := .socialProtection, unit := "% of net earnings", measure := .share,
    polarity := .higherIsBetter, sources := #[pag "NPRR100.PT_EARN_N_PRE_RET_INC.M._Z.M"] },
  { id := "pension-replacement-rate-voluntary",
    name := "Pension as a share of pay (with voluntary schemes)",
    description := "As for compulsory schemes, but adding the voluntary occupational or personal \
      schemes common in the country.",
    category := .socialProtection, unit := "% of net earnings", measure := .share,
    polarity := .higherIsBetter, sources := #[pag "NPRR100.PT_EARN_N_PRE_RET_INC.M._Z.MV"] },
  { id := "compensation-of-employees", name := "Total wages",
    description := "All wages and salaries in the economy, with employers' social contributions, \
      in millions of the national currency (current prices). Pensions paid from current wages \
      come out of this sum.",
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
      the income that goes abroad, such as the profits of foreign-owned firms and the wages of \
      commuters, plus the income that comes in from abroad.",
    category := .income, unit := "national currency", measure := .level, decimals := 0,
    polarity := .higherIsBetter, nominal := true, sources := #[wb "NY.GNP.MKTP.CN"] },
  oldAgeIncome "old-age-income-public" "state pensions and benefits" "PTOP",
  oldAgeIncome "old-age-income-occupational" "workplace pensions" "OCOP",
  oldAgeIncome "old-age-income-capital" "savings and property" "CIOP",
  oldAgeIncome "old-age-income-work" "work" "EIOP",
  -- Work and AI: the data the model of AI and the labour market is calibrated and tested on
  { id := "labour-share", name := "Labour share",
    description := "The share of GDP paid to labour, the income of the self-employed included, \
      at current prices (Penn World Table, `labsh`).",
    category := .income, unit := "% of GDP", measure := .share, bounded := true,
    sources := #[pwt "labour-share-pwt" "Share of labour compensation in GDP at current \
      national prices" (scale := 100)] },
  { id := "labour-share-nonfarm", name := "Labour share, nonfarm business",
    description := "The share of the output of nonfarm businesses paid to labour, as an index \
      (BLS Productivity and Costs, PRS85006173).",
    category := .income, unit := "index, 2017 = 100", measure := .index,
    sources := #[study "labour-share-nonfarm-bls" "BLS" "Nonfarm business sector: labor share"
      "https://db.nomics.world/BLS/pr/PRS85006173"] },
  { id := "output-per-worker", name := "Output per worker",
    description := "Real GDP per person engaged, at constant national prices (Penn World \
      Table, `rgdpna / emp`).",
    category := .economy, unit := "USD (2021 prices)", decimals := 0, polarity := .higherIsBetter,
    sources := #[pwt "output-per-worker-pwt" "Real GDP at constant national prices per person \
      engaged"] },
  { id := "gdp-per-capita-chained", name := "GDP per person, chained prices",
    description := "Real GDP per person in chained 2017 dollars (BEA NIPA, A939RX).",
    category := .economy, unit := "USD (2017 prices)", decimals := 0, polarity := .higherIsBetter,
    sources := #[bea "gdp-per-capita-bea" "Real gross domestic product per capita"
      "https://apps.bea.gov/national/Release/TXT/NipaDataA.txt"] },
  { id := "gross-investment-share", name := "Gross domestic investment",
    description := "Gross domestic investment, private and public, as a share of GDP (BEA \
      NIPA, W170RC / A191RC).",
    category := .economy, unit := "% of GDP", measure := .share, polarity := .higherIsBetter,
    sources := #[bea "investment-share-bea" "Gross domestic investment"
      "https://apps.bea.gov/national/Release/TXT/NipaDataA.txt" (scale := 100)] },
  { id := "ict-capital", name := "ICT capital",
    description := "The net stock of information processing equipment and software of private \
      business, at current cost, as a share of GDP (BEA Fixed Assets, Table 2.1).",
    category := .economy, unit := "% of GDP", measure := .share,
    sources := #[bea "ict-capital-bea" "Information processing equipment and software, \
      current-cost net stock" "https://apps.bea.gov/national/FixedAssets/Release/TXT/\
      FixedAssets.txt" (scale := 100)] },
  { id := "ict-price", name := "Relative price of ICT capital",
    description := "The price of a unit of information processing equipment and software \
      relative to the GDP deflator (BEA Fixed Assets, current cost over real stock).",
    category := .prices, unit := "index, 2017 = 100", measure := .index,
    sources := #[bea "ict-price-bea" "Information processing equipment and software, price \
      relative to the GDP deflator" "https://apps.bea.gov/national/FixedAssets/Release/TXT/\
      FixedAssets.txt" (scale := 100)] },
  { id := "unemployment-rate-cps", name := "Unemployment rate (household survey)",
    description := "The civilian unemployment rate, 16 and over, from the Current Population \
      Survey (BLS, LNS14000000), annual mean.",
    category := .labour, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[bls "unemployment-rate-cps" "Unemployment rate" (scale := 100)] },
  { id := "unemployment-rate-degree", name := "Unemployment rate, with a degree",
    description := "The unemployment rate of people of 25 and over with a bachelor's degree or \
      higher (BLS, LNS14027662).",
    category := .labour, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[bls "unemployment-rate-degree-cps" "Unemployment rate, bachelor's degree and \
      higher, 25 years and over" (scale := 100)] },
  { id := "unemployment-rate-no-degree", name := "Unemployment rate, without a degree",
    description := "The unemployment rate of people of 25 and over without a bachelor's degree, \
      weighted by labour force (BLS, LNS14027659, LNS14027660, LNS14027689).",
    category := .labour, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[bls "unemployment-rate-no-degree-cps" "Unemployment rate, less than a \
      bachelor's degree, 25 years and over" (scale := 100)] },
  { id := "degree-share-labour-force", name := "Workers with a degree",
    description := "The share of the labour force of 25 and over with a bachelor's degree or \
      higher (BLS Current Population Survey).",
    category := .education, unit := "%", measure := .share, bounded := true,
    sources := #[bls "degree-share-labour-force-cps" "Labour force, bachelor's degree and \
      higher, 25 years and over" (scale := 100)] },
  { id := "job-finding-rate", name := "Job-finding rate",
    description := "The rate at which the unemployed find work, per year, from unemployment by \
      duration by the method of Shimer (2012); short-term unemployment after the 1994 redesign \
      of the survey is scaled by 1.1. The annual rate is the mean of the twelve monthly ones; \
      2020 is missing: in the jump of unemployment that spring, the method gives no rate for \
      at least one month.",
    category := .labour, unit := "per year", decimals := 2, polarity := .higherIsBetter,
    sources := #[bls "job-finding-rate-cps" "Job-finding hazard (Shimer method)"] },
  { id := "separation-rate", name := "Job separation rate",
    description := "The rate at which workers lose or leave their jobs into unemployment, per \
      year, by the method of Shimer (2012). The annual rate is the mean of the twelve monthly \
      ones; 2020 is missing: in the jump of unemployment that spring, the method gives no rate \
      for at least one month.",
    category := .labour, unit := "per year", decimals := 2, polarity := .lowerIsBetter,
    sources := #[bls "separation-rate-cps" "Separation hazard (Shimer method)"] },
  { id := "earnings-degree", name := "Mean earnings, with a degree",
    description := "Mean annual earnings of workers of 18 and over with a bachelor's degree or \
      higher, in 2017 dollars by the consumer price index (Census CPS Table A-3). Earnings \
      include differences in hours and weeks worked.",
    category := .income, unit := "USD (2017 prices)", decimals := 0, polarity := .higherIsBetter,
    sources := #[census "earnings-degree-census" "Mean earnings of workers, bachelor's degree \
      and higher"] },
  { id := "earnings-no-degree", name := "Mean earnings, without a degree",
    description := "Mean annual earnings of workers of 18 and over without a bachelor's degree, \
      in 2017 dollars by the consumer price index (Census CPS Table A-3).",
    category := .income, unit := "USD (2017 prices)", decimals := 0, polarity := .higherIsBetter,
    sources := #[census "earnings-no-degree-census" "Mean earnings of workers, less than a \
      bachelor's degree"] },
  { id := "college-premium", name := "College wage premium",
    description := "Mean annual earnings of workers with a bachelor's degree or higher over \
      those of workers without one (Census CPS Table A-3).",
    category := .income, unit := "ratio", decimals := 2,
    sources := #[census "college-premium-census" "Ratio of mean earnings, bachelor's degree and \
      higher to less than a bachelor's degree"] },
  { id := "degree-share-earners", name := "Earners with a degree",
    description := "The share of workers of 18 and over with earnings who hold a bachelor's \
      degree or higher (Census CPS Table A-3).",
    category := .education, unit := "%", measure := .share, bounded := true,
    sources := #[census "degree-share-earners-census" "Workers with earnings, bachelor's degree \
      and higher" (scale := 100)] },
  -- The labour market across countries, for Agenda 2010
  { id := "unemployment-rate-lfs", name := "Unemployment rate (15–64, labour force survey)",
    description := "Unemployed people aged 15–64 as a share of the labour force of that age, by \
      the ILO definition, from each country's labour force survey as the OECD harmonises it; for \
      Germany the Mikrozensus, which became a survey spread over the whole year in 2005.",
    category := .labour, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[oecd "OECD.ELS.SAE,DSD_LFS@DF_LFS_INDIC,1.1" "UNE_RATE.PT_LF_SUB._T.Y15T64.UNE"] },
  { id := "employment-rate-lfs", name := "Employment rate (15–64, labour force survey)",
    description := "People aged 15–64 in work, as a share of all people that age, from each \
      country's labour force survey as the OECD harmonises it. Anyone who worked an hour in the \
      reference week counts, so a mini-job counts as much as a full-time job.",
    category := .labour, unit := "%", measure := .share, bounded := true,
    polarity := .higherIsBetter,
    sources := #[oecd "OECD.ELS.SAE,DSD_LFS@DF_LFS_INDIC,1.1" "EMP_RATIO.PT_POP_SUB._T.Y15T64.EMP"] },
  { id := "long-term-unemployment-share", name := "Long-term unemployed",
    description := "People unemployed for a year or more, as a share of all unemployed, from the \
      labour force survey (OECD).",
    category := .labour, unit := "% of the unemployed", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[oecd "OECD.ELS.SAE,DSD_DUR@DF_DUR_I,1.0" "UNEMP.PT_POP_SUB._T._T.Y_GE1.A"] },
  { id := "hours-per-worker", name := "Hours worked per worker",
    description := "Average hours actually worked in a year per person in work, employees and \
      the self-employed, from the national accounts or the labour force survey (OECD). More \
      part-time work lowers it without anyone working less in their job.",
    category := .labour, unit := "hours per year", decimals := 0, polarity := .neutral,
    sources := #[oecd "OECD.ELS.SAE,DSD_HW@DF_AVG_ANN_HRS_WKD,1.0"
      "HW.H_Y_PS._Z._Z.EMP.A.ACTUAL._T._Z.MEAN._Z._T"] },
  { id := "earnings-p90-p10", name := "Earnings, 90th over 10th percentile",
    description := "The gross earnings of the full-time employee at the 90th percentile divided by \
      those of the employee at the 10th percentile (OECD earnings database). Part-time and \
      mini-job earners are not counted.",
    category := .income, unit := "ratio", decimals := 2, polarity := .lowerIsBetter,
    measure := .share,
    sources := #[oecd "OECD.ELS.SAE,DSD_EARNINGS@DEC_I,1.0" "IR_GE.FCTR_D1._Z._Z.D9_1._T"] },
  { id := "earnings-p50-p10", name := "Earnings, median over 10th percentile",
    description := "The gross earnings of the median full-time employee divided by those of the \
      employee at the 10th percentile (OECD earnings database): how far the bottom lies below \
      the middle.",
    category := .income, unit := "ratio", decimals := 2, polarity := .lowerIsBetter,
    measure := .share,
    sources := #[oecd "OECD.ELS.SAE,DSD_EARNINGS@DEC_I,1.0" "IR_GE.FCTR_D1._Z._Z.D5_1._T"] },
  { id := "earnings-p90-p50", name := "Earnings, 90th percentile over median",
    description := "The gross earnings of the full-time employee at the 90th percentile divided by \
      those of the median employee (OECD earnings database): how far the top lies above the \
      middle.",
    category := .income, unit := "ratio", decimals := 2, polarity := .neutral,
    measure := .share,
    sources := #[oecd "OECD.ELS.SAE,DSD_EARNINGS@DEC_I,1.0" "IR_GE.FCTR_D5._Z._Z.D9_5._T"] },
  { id := "low-pay-incidence", name := "Low-paid full-time employees",
    description := "Full-time employees earning less than two thirds of the median gross earnings \
      of full-time employees, as a share of all full-time employees (OECD earnings database). \
      Part-time and mini-job earners are not counted, unlike in the Structure of Earnings \
      Survey's low-wage share.",
    category := .income, unit := "% of full-time employees", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[oecd "OECD.ELS.SAE,DSD_EARNINGS@PAY_INCIDENCE,1.0" "LP_I.PT_EMP_FT._Z._Z._Z._T"] },
  { id := "real-average-wage", name := "Average annual wage, real",
    description := "Average gross annual wage per full-time equivalent employee in the whole \
      economy, in US dollars at constant prices and purchasing power parities of the OECD's \
      latest base year, so that both time and countries compare.",
    category := .income, unit := "USD at constant prices and PPP", decimals := 0,
    polarity := .higherIsBetter,
    sources := #[oecd "OECD.ELS.SAE,DSD_EARNINGS@AV_AN_WAGE,1.0" "WG.USD_PPP.A.Q.MEAN._Z"] },
  { id := "involuntary-part-time", name := "Involuntary part-time work",
    description := "People working part time because they could not find a full-time job, as a \
      share of all part-time workers, from the labour force survey (OECD).",
    category := .labour, unit := "% of part-time workers", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[oecd "OECD.ELS.SAE,DSD_INVPT_EMP@DF_INVPT_I,1.1" "EMP_INVPT.PT_EMP_PT._T._T._T.A"] },
  { id := "temporary-employment", name := "Temporary employees",
    description := "Employees on a fixed-term contract, as a share of all employees, from the \
      labour force survey (OECD). Agency workers count only if their own contract is fixed-term.",
    category := .labour, unit := "% of employees", measure := .share, bounded := true,
    polarity := .neutral,
    sources := #[oecd "OECD.ELS.SAE,DSD_TEMP@DF_TEMP_I,1.0" "EMP_TEMP.PT_POP_SUB._T._T.ICSE93_1.A"] },
  { id := "bargaining-coverage", name := "Collective bargaining coverage",
    description := "Employees covered by a collective wage agreement, as a share of all employees \
      with the right to bargain (OECD/AIAS ICTWSS database).",
    category := .labour, unit := "% of employees", measure := .share, bounded := true,
    polarity := .neutral,
    sources := #[oecd "OECD.ELS.SAE,DSD_TUD_CBC@DF_CBC,1.0" "ERB.PT_SAL"] },
  { id := "registered-unemployed", name := "Registered unemployed",
    description := "People registered as unemployed with the public employment service, yearly \
      average, in thousands (OECD, from the Bundesagentur für Arbeit for Germany). From 2005 \
      in Germany it counts the recipients of Arbeitslosengeld II able to work, many of whom had \
      received social assistance before and had not been registered.",
    category := .labour, unit := "thousands", decimals := 0, polarity := .lowerIsBetter,
    sources := #[{ oecd "OECD.SDD.TPS,DSD_OLAB@DF_OIALAB_INDIC,1.1" "REG_UNE.PS._Z.N.S1.A" with
      scale := 1 / 1000 }] },
  { id := "registered-vacancies", name := "Registered vacancies",
    description := "Unfilled vacancies registered with the public employment service, yearly \
      average, in thousands (OECD, from the Bundesagentur für Arbeit for Germany). Firms report \
      only part of their vacancies to it, about half in Germany.",
    category := .labour, unit := "thousands", decimals := 0, polarity := .neutral,
    sources := #[{ oecd "OECD.SDD.TPS,DSD_OLAB@DF_OIALAB_INDIC,1.1" "VAC_U.PS._Z.N.S1.A" with
      scale := 1 / 1000 }] },
  { id := "poverty-rate-unemployed", name := "At risk of poverty, unemployed",
    description := "Share of people of 16 and over whose main activity in the previous year was \
      unemployment, and whose income after tax and benefits, adjusted for household size, is \
      below 60% of the national median. From the European Community Household Panel until 2001 \
      and EU-SILC from 2005; for Germany Eurostat publishes only some years of EU-SILC by \
      activity.",
    category := .income, unit := "%", measure := .share, bounded := true,
    polarity := .lowerIsBetter,
    sources := #[es "ilc_li04" [("wstatus", "UNE"), ("age", "Y_GE16"), ("sex", "T"),
      ("unit", "PC"), ("statinfo", "MED_EI"), ("rskpovth", "B_60")]] },
  { id := "minijobs", name := "Mini-jobs",
    description := "People whose only job is a mini-job (ausschließlich geringfügig entlohnte \
      Beschäftigte: earnings up to a limit, €400 a month from April 2003, without the employee's \
      social contributions), on 30 June, in thousands (Bundesagentur für Arbeit). The table \
      begins in June 2003, after the mini-job reform of April 2003.",
    category := .labour, unit := "thousands", decimals := 0, polarity := .neutral,
    sources := #[file "minijobs-ba" "Bundesagentur für Arbeit"
      "Beschäftigte nach ausgewählten Merkmalen, Zeitreihe, Tab. 9"
      "https://statistik.arbeitsagentur.de/Statistikdaten/Detail/Aktuell/iiia6/\
        beschaeftigung-sozbe-zr-zr-ausgewmerkmale-altersgr/\
        zr-ausgewmerkmale-altersgr-d-0-xlsx.xlsx?__blob=publicationFile&v=1"] },
  { id := "jobs-social-insurance", name := "Jobs with social insurance",
    description := "Employees subject to social insurance contributions \
      (sozialversicherungspflichtig Beschäftigte), on 30 June, in thousands (Bundesagentur für \
      Arbeit), as revised in 2014 back to 1999.",
    category := .labour, unit := "thousands", decimals := 0, polarity := .higherIsBetter,
    sources := #[file "jobs-social-insurance-ba" "Bundesagentur für Arbeit"
      "Beschäftigte nach ausgewählten Merkmalen, Zeitreihe, Tab. 1"
      "https://statistik.arbeitsagentur.de/Statistikdaten/Detail/Aktuell/iiia6/\
        beschaeftigung-sozbe-zr-zr-ausgewmerkmale-altersgr/\
        zr-ausgewmerkmale-altersgr-d-0-xlsx.xlsx?__blob=publicationFile&v=1"] },
  { id := "agency-workers", name := "Agency workers",
    description := "Temporary agency workers (Leiharbeitnehmer), at the end of June, in thousands \
      (Bundesagentur für Arbeit): until 2012 from the agencies' own reports, from 2013 from the \
      employment statistics, which flag each agency worker.",
    category := .labour, unit := "thousands", decimals := 0, polarity := .neutral,
    sources := #[file "agency-workers-ba" "Bundesagentur für Arbeit"
      "Arbeitnehmerüberlassung, Zeitreihe ab 1973 (to 2012); Beschäftigung von \
        Leiharbeitnehmenden, Tab. 1.1 (from 2013)"
      "https://statistik.arbeitsagentur.de/Statistikdaten/Detail/202512/iiia6/\
        anue-beschaeftigung-leiharbeitnehmende/\
        beschaeftigung-leiharbeitnehmende-d-0-202512-xlsx.xlsx?__blob=publicationFile&v=1"] },
  { id := "exports-share", name := "Exports",
    description := "Exports of goods and services as a share of GDP (World Bank, from the \
      national accounts).",
    category := .economy, unit := "% of GDP", measure := .share, polarity := .neutral,
    sources := #[wb "NE.EXP.GNFS.ZS"] },
  { id := "working-age-share", name := "People of working age",
    description := "People aged 15–64 as a share of the whole population (World Bank).",
    category := .demography, unit := "% of the population", measure := .share, bounded := true,
    polarity := .neutral, sources := #[wb "SP.POP.1564.TO.ZS"] }
]

def indicator? (id : String) : Option Indicator := indicators.find? (·.id == id)

def families : Array Family := #[
  { id := "income-distribution", name := "Income distribution",
    description := "Yearly income after tax and benefits, adjusted for household size, at points \
      from the poorest tenth to the richest hundredth. The EU survey (EU-SILC) asks about the \
      income of the year before; until 2004 the survey was the ECHP.",
    members := #["income-p10", "income-p25", "median-income", "income-p75", "income-p90",
      "income-p95", "income-p99"],
    headline := some "median-income" },
  { id := "earnings-distribution", name := "Earnings distribution",
    description := "Gross monthly earnings of full-time employees at the 10th percentile, the \
      median and the 90th percentile, every four years.",
    members := #["earnings-p10", "earnings-p50", "earnings-p90"], headline := some "earnings-p50" },
  { id := "housing-overburden", name := "Housing costs above 40% of income, by income",
    description := "Share of people whose household spends more than 40% of its income after tax \
      and benefits on housing, by fifth of the income distribution.",
    members := #["housing-overburden-q1", "housing-overburden-q2", "housing-overburden-q3",
      "housing-overburden-q4", "housing-overburden-q5"],
    total := some "housing-cost-overburden", headline := some "housing-cost-overburden" },
  { id := "housing-cost-share", name := "Housing costs as a share of income",
    description := "Housing costs as a share of household income after tax and benefits, for \
      people below and above the poverty threshold.",
    members := #["housing-cost-share-poor", "housing-cost-share-others"],
    total := some "housing-cost-share", headline := some "housing-cost-share" },
  { id := "polls-bundestag", name := "Polls for the Bundestag",
    description := "Each party's share in published polls for the next federal election, \
      averaged over each month's polls, from 2017 (DAWUM).",
    members := #["poll-cdu-csu", "poll-afd", "poll-spd", "poll-greens", "poll-left", "poll-bsw",
      "poll-fdp", "poll-others"] }
]

def family? (id : String) : Option Family := families.find? (·.id == id)

/-- The indicator whose series deflates `Transform.real`. -/
def deflatorId : String := "cpi"

/-- The indicator whose series divides `Transform.perCapita`. -/
def populationId : String := "population"

/-- The indicators economic crises are found in (`Polity.Analysis.Crises`). -/
def gdpGrowthId : String := "gdp-growth"

def inflationId : String := "inflation"

end Polity.Catalog
