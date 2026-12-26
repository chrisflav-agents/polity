import Polity.Data.Series
import Polity.Data.Crisis

/-!
# Breaks in series

Providers flag most changes in how a series is measured (`b` in the observation's flag), but not
all: the World Bank's population of Germany drops in 2011 because the census of that year
replaced an estimate carried forward from the censuses of the 1980s, and nothing marks it. Such
breaks are recorded here, with what changed and where it is documented, and the store flags them
when it loads the series (`Store.load`), so that every model treats them like the provider's own.
Breaks the provider flags may be recorded too, to say what changed.
-/

namespace Polity

open Lean

/-- A change in how a series is measured, from `period` on. -/
structure SeriesBreak where
  country : String
  indicator : String
  /-- The first period measured the new way. -/
  period : Period
  /-- What changed. -/
  reason : String
  source : Link
  deriving Repr, Inhabited, ToJson, FromJson

/-- Flag, for each break in `breaks` that belongs to `s`, the first observation measured the new
way as a break (`b`): the observation of the break's period or, where the series has none for it,
the first one after it, so that a break in a gap of the series still separates the observations
on either side. -/
def Series.withBreaks (s : Series) (breaks : Array SeriesBreak) : Series :=
  let ps := (breaks.filter fun b => b.country == s.country && b.indicator == s.indicator).map
    (·.period)
  if ps.isEmpty then s else
  let firsts := ps.filterMap fun p => (s.observations.find? fun o => !(o.period < p)).map (·.period)
  { s with observations := s.observations.map fun o =>
      if !firsts.contains o.period || o.flag.any (·.contains 'b') then o
      else { o with flag := some ((o.flag.getD "") ++ "b") } }

namespace Catalog

/-- Destatis on the Mikrozensus of 2005, which became a survey spread over the whole year. -/
def mikrozensus2005 : Link :=
  { label := "Destatis, Das Mikrozensusgesetz 2005 und der Übergang zur Unterjährigkeit, \
      Wirtschaft und Statistik 1/2007",
    url := "https://www.destatis.de/DE/Methoden/WISTA-Wirtschaft-und-Statistik/2007/01/\
      mikrozensus-2005-012007.html" }

/-- What the registered count of the unemployed took in from 2005. -/
def alg2Reason : String :=
  "Arbeitslosengeld II merged unemployment assistance and social assistance, and the recipients \
    of social assistance able to work, most of them not registered before, were counted as \
    unemployed; the municipal job centres began to report as well"

def alg2Source : Link :=
  { label := "Statistisches Bundesamt, Qualitätsbericht Arbeitsmarktstatistik der Bundesagentur \
      für Arbeit, 2005",
    url := "https://www.statistischebibliothek.de/mir/servlets/MCRFileNodeServlet/\
      DEMonografie_derivate_00000836/Qualitaetsbericht.Arbeitsmarktstatistik.BA.2005.pdf" }

/-- The breaks recorded in the catalog. -/
def seriesBreaks : Array SeriesBreak := #[
  { country := "DE", indicator := "population", period := .annual 2011,
    reason := "the 2011 census replaced the estimate carried forward from the censuses of 1987 \
      in the west and 1981 in the east",
    source := { label := "bpb, Bevölkerung nach demografischen Strukturmerkmalen (Zensus 2011)",
                url := "https://www.bpb.de/kurz-knapp/zahlen-und-fakten/soziale-situation-in-\
                  deutschland/169557/bevoelkerung-nach-demografischen-strukturmerkmalen/" } },
  { country := "DE", indicator := "poverty-risk-rate", period := .annual 2005,
    reason := "EU-SILC replaced the European Community Household Panel",
    source := { label := "Eurostat, EU statistics on income and living conditions, metadata",
                url := "https://ec.europa.eu/eurostat/cache/metadata/en/ilc_sieusilc.htm" } },
  { country := "DE", indicator := "poverty-rate-unemployed", period := .annual 2005,
    reason := "EU-SILC replaced the European Community Household Panel",
    source := { label := "Eurostat, EU statistics on income and living conditions, metadata",
                url := "https://ec.europa.eu/eurostat/cache/metadata/en/ilc_sieusilc.htm" } },
  { country := "DE", indicator := "registered-unemployed", period := .annual 2005,
    reason := alg2Reason, source := alg2Source },
  { country := "DE", indicator := "unemployment-rate-long", period := .annual 2005,
    reason := alg2Reason, source := alg2Source },
  { country := "DE", indicator := "unemployment-rate-lfs", period := .annual 2005,
    reason := "the Mikrozensus became a survey spread over the whole year instead of one \
      reference week in spring",
    source := mikrozensus2005 },
  { country := "DE", indicator := "unemployment-rate", period := .annual 2005,
    reason := "the Mikrozensus, the labour force survey from which the ILO estimates Germany's \
      rate, became a survey spread over the whole year instead of one reference week in spring",
    source := mikrozensus2005 },
  { country := "DE", indicator := "youth-unemployment-rate", period := .annual 2005,
    reason := "the Mikrozensus, the labour force survey from which the ILO estimates Germany's \
      rate, became a survey spread over the whole year instead of one reference week in spring",
    source := mikrozensus2005 },
  { country := "DE", indicator := "youth-unemployment-long", period := .annual 2005,
    reason := "the Mikrozensus became a survey spread over the whole year instead of one \
      reference week in spring",
    source := mikrozensus2005 },
  { country := "DE", indicator := "employment-rate-lfs", period := .annual 2005,
    reason := "the Mikrozensus became a survey spread over the whole year instead of one \
      reference week in spring",
    source := mikrozensus2005 },
  { country := "DE", indicator := "long-term-unemployment-share", period := .annual 2005,
    reason := "the Mikrozensus became a survey spread over the whole year instead of one \
      reference week in spring",
    source := mikrozensus2005 },
  { country := "DE", indicator := "agency-workers", period := .annual 2013,
    reason := "the employment statistics, which flag each agency worker, replaced the agencies' \
      own half-yearly reports",
    source := { label := "Statistik der Bundesagentur für Arbeit, Beschäftigung von \
                  Leiharbeitnehmenden, Deutschland",
                url := "https://statistik.arbeitsagentur.de/Statistikdaten/Detail/202512/iiia6/\
                  anue-beschaeftigung-leiharbeitnehmende/\
                  beschaeftigung-leiharbeitnehmende-d-0-202512-xlsx.xlsx?__blob=publicationFile&v=1" } }]

/-- The recorded break of a series at a period, if there is one. -/
def seriesBreak? (country indicator : String) (period : Period) : Option SeriesBreak :=
  seriesBreaks.find? fun b => b.country == country && b.indicator == indicator && b.period == period

end Catalog

end Polity
