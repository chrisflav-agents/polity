import Polity.Data.Series
import Polity.Data.Crisis
import Polity.I18n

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
  /-- What changed, in German: a clause after "als" (`reason` follows "when"); empty if not
  translated. -/
  reasonDe : String := ""
  /-- The source's label in German where it has English words; empty keeps it. -/
  sourceLabelDe : String := ""
  deriving Repr, Inhabited, ToJson, FromJson

/-- What changed, in each language. -/
def SeriesBreak.reasonText (b : SeriesBreak) : LText := tr b.reason b.reasonDe

/-- The source of the break, labelled in the language. -/
def SeriesBreak.sourceIn (b : SeriesBreak) : Locale → Link
  | .de => if b.sourceLabelDe.isEmpty then b.source else { b.source with label := b.sourceLabelDe }
  | .en => b.source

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

/-- The same, in German, as a clause after "als". -/
def alg2ReasonDe : String :=
  "das Arbeitslosengeld II die Arbeitslosenhilfe und die Sozialhilfe zusammenführte und die \
    erwerbsfähigen Bezieher von Sozialhilfe, von denen die meisten zuvor nicht gemeldet waren, \
    als arbeitslos gezählt wurden und die kommunalen Jobcenter ebenfalls zu melden begannen"

/-- The Mikrozensus of 2005, in German, as a clause after "als". -/
def mikrozensusReasonDe : String :=
  "der Mikrozensus von einer Erhebung in einer Berichtswoche im Frühjahr auf eine über das ganze \
    Jahr verteilte Erhebung umgestellt wurde"

/-- The same for a rate the ILO estimates from the Mikrozensus. -/
def mikrozensusIloReasonDe : String :=
  "der Mikrozensus, die Arbeitskräfteerhebung, aus der die ILO die Quote Deutschlands schätzt, \
    von einer Erhebung in einer Berichtswoche im Frühjahr auf eine über das ganze Jahr verteilte \
    Erhebung umgestellt wurde"

/-- Eurostat's metadata of EU-SILC, in German. -/
def silcSourceDe : String :=
  "Eurostat, Statistik der Europäischen Union über Einkommen und Lebensbedingungen (EU-SILC), \
    Metadaten"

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
    reasonDe := "der Zensus 2011 die Fortschreibung der Volkszählungen von 1987 im Westen und \
      1981 im Osten ablöste",
    source := { label := "bpb, Bevölkerung nach demografischen Strukturmerkmalen (Zensus 2011)",
                url := "https://www.bpb.de/kurz-knapp/zahlen-und-fakten/soziale-situation-in-\
                  deutschland/169557/bevoelkerung-nach-demografischen-strukturmerkmalen/" } },
  { country := "DE", indicator := "poverty-risk-rate", period := .annual 2005,
    reason := "EU-SILC replaced the European Community Household Panel",
    source := { label := "Eurostat, EU statistics on income and living conditions, metadata",
                url := "https://ec.europa.eu/eurostat/cache/metadata/en/ilc_sieusilc.htm" },
    reasonDe := "EU-SILC das Europäische Haushaltspanel ablöste", sourceLabelDe := silcSourceDe },
  { country := "DE", indicator := "poverty-rate-unemployed", period := .annual 2005,
    reason := "EU-SILC replaced the European Community Household Panel",
    source := { label := "Eurostat, EU statistics on income and living conditions, metadata",
                url := "https://ec.europa.eu/eurostat/cache/metadata/en/ilc_sieusilc.htm" },
    reasonDe := "EU-SILC das Europäische Haushaltspanel ablöste", sourceLabelDe := silcSourceDe },
  { country := "DE", indicator := "registered-unemployed", period := .annual 2005,
    reason := alg2Reason, source := alg2Source, reasonDe := alg2ReasonDe },
  { country := "DE", indicator := "unemployment-rate-long", period := .annual 2005,
    reason := alg2Reason, source := alg2Source, reasonDe := alg2ReasonDe },
  { country := "DE", indicator := "unemployment-rate-lfs", period := .annual 2005,
    reason := "the Mikrozensus became a survey spread over the whole year instead of one \
      reference week in spring",
    source := mikrozensus2005, reasonDe := mikrozensusReasonDe },
  { country := "DE", indicator := "unemployment-rate", period := .annual 2005,
    reason := "the Mikrozensus, the labour force survey from which the ILO estimates Germany's \
      rate, became a survey spread over the whole year instead of one reference week in spring",
    source := mikrozensus2005, reasonDe := mikrozensusIloReasonDe },
  { country := "DE", indicator := "youth-unemployment-rate", period := .annual 2005,
    reason := "the Mikrozensus, the labour force survey from which the ILO estimates Germany's \
      rate, became a survey spread over the whole year instead of one reference week in spring",
    source := mikrozensus2005, reasonDe := mikrozensusIloReasonDe },
  { country := "DE", indicator := "youth-unemployment-long", period := .annual 2005,
    reason := "the Mikrozensus became a survey spread over the whole year instead of one \
      reference week in spring",
    source := mikrozensus2005, reasonDe := mikrozensusReasonDe },
  { country := "DE", indicator := "employment-rate-lfs", period := .annual 2005,
    reason := "the Mikrozensus became a survey spread over the whole year instead of one \
      reference week in spring",
    source := mikrozensus2005, reasonDe := mikrozensusReasonDe },
  { country := "DE", indicator := "long-term-unemployment-share", period := .annual 2005,
    reason := "the Mikrozensus became a survey spread over the whole year instead of one \
      reference week in spring",
    source := mikrozensus2005, reasonDe := mikrozensusReasonDe },
  { country := "DE", indicator := "agency-workers", period := .annual 2013,
    reason := "the employment statistics, which flag each agency worker, replaced the agencies' \
      own half-yearly reports",
    reasonDe := "die Beschäftigungsstatistik, die jeden Leiharbeitnehmer kennzeichnet, die \
      halbjährlichen Meldungen der Verleiher ablöste",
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
