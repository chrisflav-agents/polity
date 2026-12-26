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

/-- Flag the observation of each break in `breaks` that belongs to `s` as a break (`b`). -/
def Series.withBreaks (s : Series) (breaks : Array SeriesBreak) : Series :=
  let ps := (breaks.filter fun b => b.country == s.country && b.indicator == s.indicator).map
    (·.period)
  if ps.isEmpty then s else
  { s with observations := s.observations.map fun o =>
      if !ps.contains o.period || o.flag.any (·.contains 'b') then o
      else { o with flag := some ((o.flag.getD "") ++ "b") } }

namespace Catalog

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
                url := "https://ec.europa.eu/eurostat/cache/metadata/en/ilc_sieusilc.htm" } }]

/-- The recorded break of a series at a period, if there is one. -/
def seriesBreak? (country indicator : String) (period : Period) : Option SeriesBreak :=
  seriesBreaks.find? fun b => b.country == country && b.indicator == indicator && b.period == period

end Catalog

end Polity
