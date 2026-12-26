import Polity.Data.Catalog.Crises.DE

/-!
# Reforms and events in Germany

A first selection: the measures most discussed for their effect on the labour market, incomes,
families, public finances and energy, and the events without which the series cannot be read.
The `indicators` of each are the ones it was expected to move, not a claim that it did.
-/

namespace Polity.Catalog.DE

open Polity

private def gii (label path : String) : Link :=
  { label, url := s!"https://www.gesetze-im-internet.de/{path}" }

/-- A printed paper (Drucksache) of the 21st Bundestag, by its number in five digits. -/
private def drucksache (label number : String) : Link :=
  { label, url := s!"https://dserver.bundestag.de/btd/21/{number.take 3}/21{number}.pdf" }

private def bmfIncomeTax : Link :=
  { label := "Federal Ministry of Finance, 2 September 2026",
    url := "https://www.bundesfinanzministerium.de/Content/DE/Pressemitteilungen/" ++
      "Finanzpolitik/2026/09/2026-09-02-einkommensteuerreform.html" }

private def minimumWageCommission : Link :=
  { label := "Minimum Wage Commission, Fifth report on the effects of the minimum wage, 2025",
    url := "https://www.sozialpolitik-aktuell.de/files/sozialpolitik-aktuell/_Politikfelder/\
      Einkommen-Armut/Dokumente/2025_06_Mindestlohnkommission_Bericht2025.pdf" }

private def minimumWage2026 : Link :=
  { label := "Federal Government, Minimum wage 2027, 21 December 2026",
    url := "https://www.bundesregierung.de/breg-de/schwerpunkte/wirksam-regieren/" ++
      "mindestlohn-steigt-2391010" }

private def bmgStabilisation : Link :=
  { label := "Federal Ministry of Health, FAQ on the GKV-Beitragssatzstabilisierungsgesetz",
    url := "https://www.bundesgesundheitsministerium.de/service/gesetze-und-verordnungen/" ++
      "guv-21-lp/gkv-beitragssatzstabilisierungsgesetz-faq" }

private def co2Price2027 : Link :=
  { label := "Bundestag, hib 692/2026, 8 September 2026",
    url := "https://www.bundestag.de/presse/hib/kurzmeldungen-1210950" }

def reforms : Array Reform := #[
  { id := "reunification-1990", country := "DE", title := "Reunification",
    nativeTitle := "Deutsche Wiedervereinigung", date := "1990-10-03", kind := .event,
    category := .economy,
    summary := "East Germany joined the Federal Republic. Before 1991 every national series \
      covers either West Germany alone or an estimate for the whole.",
    indicators := #["gdp-per-capita", "population", "unemployment-rate"] },
  { id := "eeg-2000", country := "DE", title := "Renewable Energy Sources Act",
    nativeTitle := "Erneuerbare-Energien-Gesetz (EEG)", date := "2000-04-01", kind := .law,
    category := .environment,
    summary := "Guaranteed fixed prices for twenty years for renewable electricity fed into the \
      grid, paid for by a surcharge on the price of electricity.",
    indicators := #["renewable-energy-share", "co2-per-capita"],
    links := #[gii "EEG (current version)" "eeg_2014/"] },
  { id := "income-tax-reform-2001", country := "DE", title := "Income tax reform 2000",
    nativeTitle := "Steuersenkungsgesetz", date := "2001-01-01", kind := .law,
    category := .publicFinance,
    summary := "Lowered the income tax rates in steps from 2001 to 2005, the top rate from 51% \
      to 42% and the entry rate from 22.9% to 15%, and cut the corporate tax rate to 25%.",
    indicators := #["tax-revenue", "gini", "government-balance"] },
  { id := "euro-cash-2002", country := "DE", title := "Euro cash introduction",
    nativeTitle := "Euro-Bargeldeinführung", date := "2002-01-01", kind := .event,
    category := .prices,
    summary := "Euro notes and coins replaced the Deutsche Mark; the euro had been the unit of \
      account since 1999.",
    indicators := #["inflation"] },
  { id := "hartz-iv-2005", country := "DE", title := "Hartz IV",
    nativeTitle := "Viertes Gesetz für moderne Dienstleistungen am Arbeitsmarkt",
    date := "2005-01-01",
    kind := .law, category := .labour,
    summary := "Merged unemployment assistance and social assistance for those able to work into \
      one benefit for those in need (Arbeitslosengeld II), with stricter duties to accept work; \
      the last step of the Hartz reforms of the Agenda 2010.",
    indicators := #["unemployment-rate", "employment-rate", "youth-unemployment-rate",
      "poverty-risk-rate"],
    links := #[gii "SGB II" "sgb_2/"] },
  { id := "vat-increase-2007", country := "DE", title := "VAT increase to 19%",
    nativeTitle := "Mehrwertsteuererhöhung", date := "2007-01-01", kind := .law,
    category := .prices,
    summary := "The standard rate of value-added tax rose from 16% to 19%.",
    indicators := #["inflation", "tax-revenue", "government-balance"],
    links := #[gii "UStG" "ustg_1980/"] },
  { id := "parental-allowance-2007", country := "DE", title := "Parental allowance",
    nativeTitle := "Elterngeld", date := "2007-01-01", kind := .law, category := .demography,
    summary := "Replaced the fixed child-rearing allowance with a benefit of 67% of previous net \
      income for up to twelve months, fourteen if both parents take part.",
    indicators := #["fertility-rate", "female-labour-participation"],
    links := #[gii "BEEG" "beeg/"] },
  { id := "debt-brake-2009", country := "DE", title := "Debt brake",
    nativeTitle := "Schuldenbremse", date := "2009-08-01", kind := .law,
    category := .publicFinance,
    summary := "A limit in the constitution on deficits, leaving aside the effect of booms and \
      slumps: 0.35% of GDP for the federal government from 2016, none for the states from 2020, \
      phased in from 2011.",
    indicators := #["government-debt", "government-balance"],
    links := #[gii "Basic Law, Article 115" "gg/art_115.html"] },
  { id := "free-movement-2011", country := "DE",
    title := "Free movement for workers from the countries that joined the EU in 2004",
    nativeTitle := "Arbeitnehmerfreizügigkeit für die EU-8-Staaten", date := "2011-05-01",
    kind := .policy, category := .labour,
    summary := "The last limits on workers from the countries that joined the EU in 2004 ended.",
    indicators := #["net-migration", "employment-rate"] },
  { id := "nuclear-phase-out-2011", country := "DE", title := "Nuclear phase-out",
    nativeTitle := "Atomausstieg", date := "2011-08-06", kind := .law,
    category := .environment,
    summary := "After Fukushima, eight reactors lost their licence at once and the law set end \
      dates for the rest; the last three shut down in April 2023.",
    indicators := #["renewable-energy-share", "co2-per-capita"],
    links := #[gii "AtG" "atg/"] },
  { id := "pension-at-67-2012", country := "DE", title := "Retirement age 67",
    nativeTitle := "Rente mit 67", date := "2012-01-01", kind := .law, category := .labour,
    summary := "The standard retirement age began to rise from 65, by one month a year and \
      later two, to reach 67 for those born in 1964.",
    indicators := #["employment-rate"] },
  { id := "childcare-entitlement-2013", country := "DE", title := "Right to childcare from age one",
    nativeTitle := "Rechtsanspruch auf einen Betreuungsplatz ab dem ersten Lebensjahr",
    date := "2013-08-01", kind := .law, category := .demography,
    summary := "Every child from the age of one has a legal right to a place in day care.",
    indicators := #["female-labour-participation", "fertility-rate", "employment-rate"],
    links := #[gii "SGB VIII § 24" "sgb_8/__24.html"] },
  { id := "pension-at-63-2014", country := "DE", title := "Retirement at 63 after 45 years",
    nativeTitle := "Rente mit 63", date := "2014-07-01", kind := .law, category := .labour,
    summary := "People with 45 years of contributions may retire at 63 with no cut in their \
      pension.",
    indicators := #["employment-rate"] },
  { id := "minimum-wage-2015", country := "DE", title := "Statutory minimum wage",
    nativeTitle := "Mindestlohngesetz", date := "2015-01-01", kind := .law, category := .labour,
    summary := "A minimum wage set by law for all sectors, €8.50 an hour, raised since on the \
      advice of a commission of employers and unions.",
    indicators := #["minimum-wage", "unemployment-rate", "employment-rate", "poverty-risk-rate",
      "net-earnings", "low-wage-share", "earnings-p10", "earnings-p50"],
    links := #[gii "MiLoG" "milog/"] },
  { id := "rent-brake-2015", country := "DE", title := "Rent brake",
    nativeTitle := "Mietpreisbremse", date := "2015-06-01", kind := .law, category := .housing,
    summary := "Where a state declares the housing market tight, the rent of a new tenancy may \
      exceed the usual local rent by at most 10%.",
    indicators := #["housing-cost-overburden", "house-prices"],
    links := #[gii "BGB § 556d" "bgb/__556d.html"] },
  { id := "refugee-arrivals-2015", country := "DE", title := "Refugee arrivals",
    nativeTitle := "Flüchtlingszuwanderung 2015", date := "2015-09-04", kind := .event,
    category := .demography,
    summary := "Germany admitted the refugees stranded in Hungary; about 890,000 asylum seekers \
      arrived in 2015.",
    indicators := #["net-migration", "population"],
    links := #[
      { label := "BAMF, Migrationsbericht 2015",
        url := "https://www.bamf.de/SharedDocs/Anlagen/DE/Forschung/Migrationsberichte/" ++
          "migrationsbericht-2015.pdf" },
      bamfInZahlen "2016"],
    crisis := some
      { domain := .refugees, lastYear := some 2016,
        basis := "441,899 first applications for asylum in 2015 and 722,370 in 2016 (BAMF)." } },
  { id := "skilled-immigration-2020", country := "DE", title := "Skilled Immigration Act",
    nativeTitle := "Fachkräfteeinwanderungsgesetz", date := "2020-03-01", kind := .law,
    category := .labour,
    summary := "Opened the labour market to workers from outside the EU with vocational \
      qualifications, not only university graduates.",
    indicators := #["net-migration", "employment-rate"] },
  { id := "covid-19-2020", country := "DE", title := "COVID-19 pandemic",
    nativeTitle := "COVID-19-Pandemie", date := "2020-03-22", kind := .event,
    category := .health,
    summary := "The first nationwide restrictions on contact; short-time work and aid programmes \
      followed.",
    indicators := #["gdp-growth", "unemployment-rate", "government-balance", "government-debt",
      "life-expectancy"],
    crisis := some
      { domain := .pandemic, lastYear := some 2023,
        basis := "The WHO declared a pandemic on 11 March 2020 and ended the emergency on 5 May \
          2023." },
    economyWide := true },
  { id := "energy-price-shock-2022", country := "DE", title := "Energy price shock",
    nativeTitle := "Energiepreiskrise", date := "2022-02-24", kind := .event,
    category := .prices,
    summary := "Russia's invasion of Ukraine and the end of Russian gas deliveries drove up \
      energy and then consumer prices.",
    indicators := #["inflation", "cpi", "hicp", "gdp-growth"],
    crisis := some
      { domain := .economy, basis := "Names the economic crisis the series show around it.",
        linkedTo := some "ukraine-invasion-2022" },
    economyWide := true },
  { id := "minimum-wage-12-2022", country := "DE", title := "Minimum wage €12",
    nativeTitle := "Mindestlohnerhöhung auf 12 Euro", date := "2022-10-01", kind := .law,
    category := .labour,
    summary := "Parliament raised the minimum wage to €12 an hour, bypassing the commission.",
    indicators := #["minimum-wage", "employment-rate", "unemployment-rate", "poverty-risk-rate",
      "low-wage-share", "earnings-p10", "earnings-p50"],
    links := #[gii "MiLoG" "milog/"] },
  { id := "citizens-income-2023", country := "DE", title := "Citizen's income",
    nativeTitle := "Bürgergeld", date := "2023-01-01", kind := .law, category := .labour,
    summary := "Replaced Arbeitslosengeld II: higher standard rates, a grace period for savings \
      and housing costs, and training put before job placement.",
    indicators := #["unemployment-rate", "employment-rate", "poverty-risk-rate"],
    links := #[gii "SGB II" "sgb_2/"] },
  { id := "deutschlandticket-2023", country := "DE", title := "Deutschlandticket",
    nativeTitle := "Deutschlandticket", date := "2023-05-01", kind := .policy,
    category := .environment,
    summary := "A monthly ticket for all local and regional public transport in Germany, launched \
      at €49 a month.",
    indicators := #["inflation", "co2-per-capita"],
    links := #[{ label := "bpb, Deutschlandticket",
                 url := "https://www.bpb.de/kurz-knapp/taegliche-dosis-politik/574792/" ++
                   "deutschlandticket/" }] },
  -- Under way and to come: what is expected of them is recorded with them.
  { id := "minimum-wage-2026-2027", country := "DE", title := "Minimum wage €13.90 and €14.60",
    nativeTitle := "Mindestlohnerhöhung 2026 und 2027", date := "2026-01-01",
    announced := some "2025-06-27", kind := .law, category := .labour,
    summary := "On the Minimum Wage Commission's advice, the minimum wage rose from \
      €12.82 to €13.90 an hour in January 2026 and rises to €14.60 in January 2027; the limit \
      for minijobs follows, to €633 a month.",
    indicators := #["minimum-wage", "earnings-p10", "low-wage-share", "employment-rate",
      "income-p10"],
    links := #[gii "MiLoG" "milog/",
      drucksache "Bundestag, Drucksache 21/1403 (the Commission's decision of 27 June 2025)" "01403",
      minimumWage2026],
    comparisons := #[
      { id := "earnings-bottom-to-middle", treated := "earnings-p10", control := "earnings-p50",
        label := "Earnings at the 10th percentile, relative to the median",
        description := "Gross monthly earnings of full-time employees at the 10th percentile as \
          a percentage of the median: a minimum wage raises the bottom, not the middle." },
      { id := "income-bottom-to-middle", treated := "income-p10", control := "median-income",
        label := "Net income at the 10th percentile, relative to the median",
        description := "Income after tax and benefits, adjusted for household size, at the 10th \
          percentile as a percentage of the median." }],
    expectations := #[
      { indicator := "earnings-bottom-to-middle", direction := .up, horizon := 1,
        claim := "The aim: the Minimum Wage Commission looks to the EU's reference value of 60% \
          of the median wage of full-time employees, so the lowest wages rise towards the middle.",
        source := some minimumWage2026 },
      { indicator := "low-wage-share", direction := .down, horizon := 1,
        claim := "Polity's reading: follows if the bottom rises towards the middle; the 2026 \
          earnings survey will show it." },
      { indicator := "employment-rate", direction := .unclear, horizon := 2,
        claim := "Disputed: employers' economists expect simple jobs to be lost (German \
          Economic Institute); studies of the 2015 introduction found no notable effect on jobs \
          with social insurance, fewer minijobs, and at most a moderately negative effect on \
          overall employment (Minimum Wage Commission).",
        source := some minimumWageCommission,
        moreSources := #[
          { label := "German Economic Institute (IW), 27 June 2025",
            url := "https://www.iwkoeln.de/presse/iw-nachrichten/" ++
              "hagen-lesch-schleichender-verlust-von-einfachen-jobs.html" }] }] },
  { id := "grundsicherungsgeld-2026", country := "DE", title := "Basic income support",
    nativeTitle := "Neue Grundsicherung (Grundsicherungsgeld)", date := "2026-07-01",
    announced := some "2026-03-05", kind := .law, category := .labour,
    summary := "Replaced the citizen's income: the same standard rates, but stricter duties to \
      cooperate, a 30% cut for refusing work, the loss of the whole standard rate for repeated \
      refusal, and a lower limit on the savings claimants may keep.",
    indicators := #["unemployment-rate", "employment-rate", "poverty-risk-rate",
      "severe-deprivation-rate", "standard-rate"],
    links := #[gii "SGB II" "sgb_2/"],
    expectations := #[
      { indicator := "unemployment-rate", direction := .down, horizon := 2,
        claim := "The coalition: stricter duties bring more claimants into work.",
        source := some { label := "Bundestag, 5 March 2026",
                         url := "https://www.bundestag.de/dokumente/textarchiv/2026/" ++
                           "kw10-de-grundsicherung-1150460" } },
      { indicator := "severe-deprivation-rate", direction := .unclear, horizon := 3,
        claim := "Disputed: welfare associations warn that the sanctions can end in homelessness \
          (Diakonie) and ask for support instead of pressure (VdK); the coalition expects work to \
          reduce hardship.",
        source := some
          { label := "epd, Diakonie criticises the reform, 5 March 2026",
            url := "https://www.evangelisch.de/inhalte/253370/05-03-2026/" ++
              "grundsicherung-diakonie-ruegt-von-misstrauen-gepraegte-reform" },
        moreSources := #[
          { label := "ZDFheute, Welfare associations criticise the basic income support, \
              5 March 2026",
            url := "https://www.zdfheute.de/politik/deutschland/" ++
              "grundsicherung-kritik-sozialverbaende-100.html" },
          { label := "Bundestag, 5 March 2026",
            url := "https://www.bundestag.de/dokumente/textarchiv/2026/" ++
              "kw10-de-grundsicherung-1150460" }] }] },
  { id := "pension-package-2026", country := "DE", title := "Pension package and active pension",
    nativeTitle := "Rentenpaket 2025 und Aktivrente", date := "2026-01-01", kind := .law,
    category := .labour,
    summary := "Holds the pension level at 48% of average earnings until 2031 and, from 2027, \
      gives more pension credit for raising children born before 1992; since January 2026 up to \
      €2,000 a month earned past the retirement age is free of income tax.",
    indicators := #["employment-rate-65-69", "pension-expenditure", "poverty-rate-65plus"],
    links := #[drucksache "Bundestag, Drucksache 21/1929 (the pension package)" "01929"],
    comparisons := #[
      { id := "older-workers", treated := "employment-rate-65-69",
        control := "employment-rate-60-64",
        label := "Employment at 65–69, relative to 60–64",
        description := "The employment rate of 65 to 69-year-olds minus that of 60 to \
          64-year-olds: the tax exemption applies only past the retirement age." }],
    expectations := #[
      { indicator := "older-workers", direction := .up, horizon := 2,
        claim := "The aim of the active pension: working longer, by choice, is to pay off.",
        source := some
          { label := "Federal Ministry of Finance, 15 October 2025",
            url := "https://www.bundesfinanzministerium.de/Content/DE/Pressemitteilungen/" ++
              "Finanzpolitik/2025/10/2025-10-15-gesetzentwurf-zur-neuen-aktivrente.html" } },
      { indicator := "pension-expenditure", direction := .up, horizon := 5,
        size := some "about €11 billion in 2031 for the pension level, about €5 billion a year \
          from 2027 for the extra credits",
        claim := "The bill: holding the pension level and the extra credits cost money that the \
          old formula would have saved.",
        source := some (drucksache "Bundestag, Drucksache 21/1929" "01929") }] },
  { id := "heating-law-2026", country := "DE", title := "Building Modernisation Act",
    nativeTitle := "Gebäudemodernisierungsgesetz (GModG)", date := "2026-07-29",
    announced := some "2026-07-10", kind := .law, category := .environment,
    summary := "Replaced the Buildings Energy Act: new heating systems no longer have to run on \
      65% renewable energy, and older gas and oil boilers need not be replaced; a quota for \
      climate-neutral fuels will follow. A government bill keeps the CO₂ price on heating and \
      fuel at €55–65 in 2027 and puts off EU emissions trading for them to 2028.",
    indicators := #["renewable-heating", "energy-prices", "co2-per-capita"],
    links := #[
      { label := "Federal Government, The new Building Modernisation Act",
        url := "https://www.bundesregierung.de/breg-de/aktuelles/" ++
          "neues-gebaeudemodernisierungsgesetz-2430284" },
      co2Price2027],
    expectations := #[
      { indicator := "renewable-heating", direction := .down, horizon := 3,
        claim := "Critics: the law keeps fossil heating alive (Deutsche Umwelthilfe); the \
          coalition expects leaving the choice of technology open to do no worse.",
        source := some
          { label := "Deutsche Umwelthilfe, 10 July 2026",
            url := "https://www.duh.de/presse/pressemitteilungen/pressemitteilung/" ++
              "katastrophales-gebaeudemodernisierungsgesetz-deutsche-umwelthilfe-bereitet-" ++
              "verfassungsbeschwerde-vor/" } },
      { indicator := "energy-prices", direction := .unclear, horizon := 2,
        claim := "The government bill: a CO₂ price held in a corridor keeps heating costs down \
          until 2028; then EU emissions trading sets it.",
        source := some co2Price2027 }] },
  { id := "health-contribution-stabilisation-2027", country := "DE",
    title := "Health insurance contribution stabilisation",
    nativeTitle := "GKV-Beitragssatzstabilisierungsgesetz", date := "2027-01-01",
    announced := some "2026-07-10", status := .enacted, kind := .law, category := .health,
    summary := "To keep contribution rates stable: co-payments for medicines and treatment rise \
      once by about 50%, and the income above which no contributions are due rises by €300 a \
      month more than usual.",
    indicators := #["out-of-pocket-health", "health-expenditure"],
    links := #[gii "SGB V § 61" "sgb_5/__61.html", bmgStabilisation],
    expectations := #[
      { indicator := "out-of-pocket-health", direction := .up, horizon := 1,
        size := some "co-payments about 50% higher",
        claim := "Federal Ministry of Health: co-payments rise, so patients pay more of the cost \
          themselves.",
        source := some bmgStabilisation },
      { indicator := "health-expenditure", direction := .down, horizon := 2,
        claim := "The aim: spending grows more slowly than it would have, so that contribution \
          rates stay stable.",
        source := some
          { label := "Federal Ministry of Health, 10 July 2026",
            url := "https://www.bundesgesundheitsministerium.de/presse/pressemitteilungen/" ++
              "bundestag-beschliesst-gkv-beitragssatzstabilisierunggesetz-pm-10-07-2026" } }] },
  { id := "income-tax-reform-2027", country := "DE", title := "Income tax reform 2027",
    nativeTitle := "Einkommensteuerreformgesetz 2027", date := "2027-01-01",
    announced := some "2026-09-02", status := .inParliament, kind := .law,
    category := .publicFinance,
    summary := "Raises the basic tax allowance to €12,564 in 2027 and €12,900 in 2028 and child \
      benefit from €259 to €267 and then €272 a month per child. In parliament since 8 October \
      2026; the Bundesrat must agree.",
    indicators := #["net-earnings", "net-earnings-family", "tax-revenue", "poverty-rate-families"],
    links := #[bmfIncomeTax],
    comparisons := #[
      { id := "families-to-childless", treated := "poverty-rate-families",
        control := "poverty-rate-childless",
        label := "Poverty risk of families, relative to households without children",
        description := "The share at risk of poverty in households with children minus that in \
          households without: higher child benefit should narrow the gap." }],
    expectations := #[
      { indicator := "net-earnings-family", direction := .up, horizon := 1,
        size := some "about €10 billion a year for all taxpayers",
        claim := "Federal Ministry of Finance: a higher basic allowance and higher child benefit, \
          about €10 billion of relief in all.",
        source := some bmfIncomeTax },
      { indicator := "families-to-childless", direction := .down, horizon := 3,
        claim := "Polity's reading: follows from higher child benefit, if it reaches poor \
          families (the state deducts it from basic income support)." },
      { indicator := "tax-revenue", direction := .down, horizon := 1,
        size := some "about €10 billion a year",
        claim := "Federal Ministry of Finance: the relief is revenue the state forgoes.",
        source := some bmfIncomeTax }] }
]

end Polity.Catalog.DE
