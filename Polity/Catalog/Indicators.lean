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
    nominal := true, sources := #[es "ilc_di03" [("age", "TOTAL"), ("sex", "T"),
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
  { id := "housing-cost-overburden", name := "Housing cost overburden rate",
    description := "Share of persons living in a household that spends more than 40% of its \
      disposable income on housing.",
    category := .housing, unit := "%", measure := .share,
    bounded := true, polarity := .lowerIsBetter,
    sources := #[es "ilc_lvho07a" [("rskpovth", "TOTAL"), ("age", "TOTAL"), ("sex", "T"),
      ("unit", "PC")]] },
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

/-- The indicator whose series deflates `Transform.real`. -/
def deflatorId : String := "cpi"

/-- The indicator whose series divides `Transform.perCapita`. -/
def populationId : String := "population"

end Polity.Catalog
