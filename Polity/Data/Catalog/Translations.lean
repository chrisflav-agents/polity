import Polity.Data.Catalog.Countries
import Polity.Data.Catalog.Indicators

/-!
# The catalog in other languages

The words of the catalog that a reader sees, in each language other than English: the names,
descriptions and units of indicators, and the names of countries. Each table is keyed by the id
the English catalog uses; an indicator not in a language's table is shown in English and marked
as not yet translated (`Indicator.fallback`). The tests check that every key names an indicator or
country of the catalog.

To translate an indicator, add its id with its text to `indicatorsDe`; see `docs/i18n.md`.
-/

namespace Polity.Catalog

/-- The words of an indicator in another language. -/
structure IndicatorText where
  name : String
  description : String
  unit : String

/-- The indicators in German, as Destatis and Eurostat name them. -/
def indicatorsDe : Array (String × IndicatorText) := #[
  ("cpi", { name := "Verbraucherpreisindex",
            description := "Verbraucherpreise, 2010 = 100. Polity teilt andere Reihen durch ihn, \
              um sie preisbereinigt zu zeigen.",
            unit := "Index, 2010 = 100" })]

/-- The countries' names in German. -/
def countriesDe : Array (String × String) := #[
  ("DE", "Deutschland"), ("AT", "Österreich"), ("AU", "Australien"), ("BE", "Belgien"),
  ("CA", "Kanada"), ("CH", "Schweiz"), ("CL", "Chile"), ("CZ", "Tschechien"), ("DK", "Dänemark"),
  ("EE", "Estland"), ("ES", "Spanien"), ("FI", "Finnland"), ("FR", "Frankreich"),
  ("GB", "Vereinigtes Königreich"), ("GR", "Griechenland"), ("HU", "Ungarn"), ("IE", "Irland"),
  ("IL", "Israel"), ("IS", "Island"), ("IT", "Italien"), ("JP", "Japan"), ("KR", "Korea"),
  ("LT", "Litauen"), ("LU", "Luxemburg"), ("LV", "Lettland"), ("NL", "Niederlande"),
  ("NO", "Norwegen"), ("NZ", "Neuseeland"), ("PL", "Polen"), ("PT", "Portugal"),
  ("SE", "Schweden"), ("SI", "Slowenien"), ("SK", "Slowakei"), ("US", "Vereinigte Staaten")]

/-- The table of indicator texts of a language. -/
def indicatorTexts : Locale → Array (String × IndicatorText)
  | .en => #[]
  | .de => indicatorsDe

/-- The table of country names of a language. -/
def countryNames : Locale → Array (String × String)
  | .en => #[]
  | .de => countriesDe

/-- An indicator in a language, and whether its words are the English ones for want of a
translation. -/
def localize (l : Locale) (i : Indicator) : Indicator × Bool :=
  if l == .en then (i, false) else
  match (indicatorTexts l).find? (·.1 == i.id) with
  | some (_, t) => ({ i with name := t.name, description := t.description, unit := t.unit }, false)
  | none => ({ i with fallback := some true }, true)

/-- A country in a language: its name there, or the English one. -/
def localizeCountry (l : Locale) (c : Country) : Country :=
  match (countryNames l).find? (·.1 == c.code) with
  | some (_, n) => { c with name := n }
  | none => c

end Polity.Catalog
