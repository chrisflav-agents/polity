import Polity.Data.Pension

/-!
# Pension systems: figures from publications

Contribution rates, investment returns and tax shares for the pension comparison, each from the
publication cited. The implicit return of pay-as-you-go schemes is not here: it is computed from
the wage bill in the store (`Polity.Analysis.Pensions`).
-/

namespace Polity.Catalog

open Polity

private def pag2025 : Link :=
  { label := "OECD, Pensions at a Glance 2025, Table 8.1",
    url := "https://www.oecd.org/content/dam/oecd/en/publications/reports/2025/11/\
      pensions-at-a-glance-2025_76510fe4/e40274c1-en.pdf" }

/-- Mandatory contribution rates in 2024. -/
def contributionRates : Array ContributionRate :=
  #[("DE", 18.6, 0, 18.6), ("AT", 22.8, 0, 22.8), ("FR", 27.8, 0, 27.8), ("IT", 33.0, 0, 33.0),
    ("ES", 28.3, 0, 28.3), ("NL", 18.0, 18.6, 22.0), ("DK", 0, 12.0, 12.7),
    ("SE", 17.81, 4.5, 22.3), ("NO", 20.8, 2.0, 22.8), ("FI", 24.81, 0, 24.81),
    ("CH", 8.7, 12.5, 16.6), ("GB", 21.8, 8.0, 26.6), ("PL", 19.52, 0, 19.52),
    ("CZ", 31.3, 0, 31.3), ("US", 10.6, 0, 10.6), ("CA", 11.9, 0, 9.2), ("AU", 0, 11.5, 11.5),
    ("JP", 18.3, 0, 18.3), ("CL", 0, 12.6, 12.6), ("BE", 16.36, 0, 16.4), ("GR", 26.0, 0, 26.0),
    ("PT", 22.7, 0, 22.7), ("IS", 6.25, 15.5, 21.8), ("IL", 14.6, 12.5, 19.3),
    ("KR", 9.0, 0, 9.0), ("EE", 20.0, 0, 20.0), ("HU", 21.6, 0, 21.6), ("SI", 24.35, 0, 24.35),
    ("NZ", 0, 0, 0)].map fun (country, publicRate, privateRate, effective) =>
    { country, year := 2024, publicRate, privateRate, effective, source := pag2025 }

private def pmf2025 : Link :=
  { label := "OECD, Pension Markets in Focus 2025, Figure 2.2, Panels A and C (20-year averages)",
    url := "https://stat.link/4ers8n" }

/-- The first and last year of the returns the OECD averages over twenty years. The growth of total
wages is taken over the same years (`Polity.Analyses.Pensions`). -/
def pmfFirstYear : Nat := 2005
def pmfLastYear : Nat := 2024

private def pmf (id country scheme : String) (financing : Financing) (value : Float) :
    RealReturn :=
  { id, country, scheme, financing, value, period := s!"{pmfFirstYear}–{pmfLastYear}",
    source := pmf2025, note := some "Mostly after investment costs." }

/-- The private pension providers of Figure 2.2, Panel A: every country of the catalog with a
20-year average, none left out. -/
private def pmfProviders : Array RealReturn :=
  #[("CA", 4.29), ("AU", 3.94), ("NO", 3.12), ("DK", 3.08), ("CH", 2.93), ("IS", 2.67),
    ("NL", 2.58), ("CL", 2.51), ("BE", 2.34), ("DE", 1.61), ("PT", 1.33), ("IT", 1.01),
    ("US", 0.79), ("AT", 0.61), ("EE", -0.62), ("LV", -1.03), ("CZ", -1.25)].map
    fun (country, value) =>
      pmf s!"{country.toLower}-providers" country "Pension funds and insurers" .funded value

/-- The public pension reserve funds of Figure 2.2, Panel C: every fund of a country of the
catalog with a 20-year average, none left out. -/
private def pmfReserveFunds : Array RealReturn :=
  #[("nz-nzsf", "NZ", "New Zealand Superannuation Fund", 7.15),
    ("se-ap6", "SE", "AP6", 6.78),
    ("ca-cpp", "CA", "CPP Investments", 5.93),
    ("se-ap4", "SE", "AP4", 5.73),
    ("se-ap3", "SE", "AP3", 5.43),
    ("se-ap1", "SE", "AP1", 5.06),
    ("ca-qpp", "CA", "Quebec Pension Plan reserve", 4.95),
    ("no-gpfn", "NO", "Government Pension Fund Norway", 4.95),
    ("se-ap2", "SE", "AP2", 4.66),
    ("jp-gpif", "JP", "Government Pension Investment Fund", 4.05),
    ("kr-nps", "KR", "National Pension Fund", 3.74),
    ("fi-ver", "FI", "State Pension Fund (VER)", 3.50),
    ("lu-fdc", "LU", "Fonds de compensation", 2.49),
    ("fr-frr", "FR", "Fonds de réserve pour les retraites", 1.99),
    ("us-oasi", "US", "Social Security trust fund", 1.12),
    ("pl-frd", "PL", "Demographic Reserve Fund", 0.95),
    ("es-frss", "ES", "Social Security Reserve Fund", 0.31)].map
    fun (id, country, scheme, value) => pmf id country scheme .reserveFund value

/-- Average real returns: every private pension provider and public reserve fund of the catalog's
countries that the OECD reports over twenty years, and two pay-as-you-go schemes measured
otherwise than by the wage bill. -/
def realReturns : Array RealReturn := pmfProviders ++ pmfReserveFunds ++ #[
  { id := "se-ndc", country := "SE",
    scheme := "Income pension (personal accounts, paid from current wages)",
    financing := .payAsYouGo, value := 1.49, period := "2001–2023",
    note := some "The income index credited to the accounts (103.20 in 2001, 203.13 in 2023), \
      after inflation measured by the price base amount (SEK 36 900 and 52 500).",
    source := { label := "Pensionsmyndigheten, Bilaga till pressmeddelande: inkomst- och \
                  tilläggspensionens utveckling 2023, table Basbelopp och index",
                url := "https://www.pensionsmyndigheten.se/content/dam/pensionsmyndigheten/\
                  pressmeddelanden/Bilaga%20till%20pressmeddelande%20inkomstpensionens%20\
                  utveckling%202023.pdf" } },
  { id := "de-cohort-1945", country := "DE", scheme := "Statutory pension, men born 1945",
    financing := .payAsYouGo, value := 1.2, period := "lifetime",
    note := some "The internal rate of return above inflation on a lifetime of contributions to \
      the old-age pension, for men born that year.",
    source := { label := "Lüthen, H., Die „Verzinsung“ von Rentenbeiträgen, DIW Wochenbericht \
                  37/2015, p. 816",
                url := "https://www.diw.de/documents/publikationen/73/diw_01.c.513464.de/\
                  15-37-3.pdf" } }
]

/-- The share of public pension schemes paid from general taxes. -/
def taxFinancing : Array TaxFinancing := #[
  { country := "DE", scheme := "Statutory pension insurance", year := 2025, share := 27.4,
    note := "The federal budget pays €117.0bn of €426.5bn; 22.9% without the contributions the \
      state pays for years spent raising children.",
    source := { label := "Rentenversicherungsbericht 2026, BT-Drs. 21/9300",
                url := "https://dserver.bundestag.de/btd/21/093/2109300.pdf" } },
  { country := "AT", scheme := "Statutory pension insurance", year := 2024, share := 25.4,
    note := "€15.8bn from the federal budget, against €45.7bn in contributions.",
    source := { label := "Parlament, Budgetdienst, UG 22 analysis 2025/26",
                url := "https://www.parlament.gv.at/dokument/budgetdienst/untergliederungsanalysen/\
                  BD-UG-22-Pensionsversicherung-Budgets-2025-und-2026.pdf" } },
  { country := "JP", scheme := "Public pensions", year := 2024, share := 21.7,
    note := "Subsidies of ¥12.1tn of ¥55.7tn income, not counting investment returns; the \
      Treasury pays half of the basic pension.",
    source := { label := "MHLW, Annual Actuarial Report FY2024",
                url := "https://www.mhlw.go.jp/content/12501000/001764955.pdf" } },
  { country := "FR", scheme := "All pension schemes", year := 2025, share := 17.1,
    note := "Taxes set aside for pensions (15.3%, the CSG included) and grants to cover \
      deficits (1.8%); 29% counting what the state pays as employer of civil servants.",
    source := { label := "COR, Rapport annuel 2026, Tableau 2.2",
                url := "https://www.cor-retraites.fr/sites/default/files/2026-06/\
                  RA_Part2_Chap2.pdf" } },
  { country := "NL", scheme := "AOW (flat-rate state pension)", year := 2024, share := 54.9,
    note := "€28.5bn of €51.9bn from the general budget; workplace pensions are wholly saved and \
      invested.",
    source := { label := "CBS, AOW voor het eerst meer dan de helft bekostigd uit belastinggeld",
                url := "https://www.cbs.nl/nl-nl/nieuws/2025/29/\
                  aow-voor-het-eerst-meer-dan-de-helft-bekostigd-uit-belastinggeld" } },
  { country := "US", scheme := "Social Security (OASDI)", year := 2024, share := 3.9,
    note := "Only the income tax on benefits; a 12.4% tax on wages pays the rest.",
    source := { label := "SSA, 2025 Trustees Report",
                url := "https://www.ssa.gov/oact/TR/2025/" } },
  { country := "SE", scheme := "Income pension (personal accounts, paid from current wages)",
    year := 2025, share := 0,
    note := "Keeps itself in balance; the state budget pays the guarantee pension separately.",
    source := { label := "Pensionsmyndigheten, Orange rapport 2025",
                url := "https://www.pensionsmyndigheten.se/statistik/publikationer/\
                  orange-rapport-2025/orange-rapport-2025.pdf" } },
  { country := "CA", scheme := "Canada Pension Plan", year := 2025, share := 0,
    note := "Paid by contributions and investment returns; Old Age Security, paid from taxes, is \
      separate.",
    source := { label := "CPP Investments, F2025 results",
                url := "https://www.cppinvestments.com/wp-content/uploads/attachments/\
                  CPP-Investments-F25-news-release-English.pdf" } }
]

private def rvb (year : Nat) (drs url : String) : Link :=
  { label := s!"Rentenversicherungsbericht {year}, BT-Drs. {drs}", url }

/-- The accounts of Germany's statutory pension insurance. -/
def pensionAccounts : Array PensionAccounts := #[
  { country := "DE", year := 2023, stateFunds := 106.5, contributions := 289.7,
    expenditure := 379.8,
    source := rvb 2024 "20/14085" "https://dserver.bundestag.de/btd/20/140/2014085.pdf" },
  { country := "DE", year := 2024, stateFunds := 110.8, contributions := 305.9,
    expenditure := 402.8,
    source := rvb 2025 "21/3080" "https://dserver.bundestag.de/btd/21/030/2103080.pdf" },
  { country := "DE", year := 2025, stateFunds := 117.0, contributions := 321.6,
    expenditure := 426.5,
    source := rvb 2026 "21/9300" "https://dserver.bundestag.de/btd/21/093/2109300.pdf" }
]

end Polity.Catalog
