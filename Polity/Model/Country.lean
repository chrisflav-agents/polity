import Lean.Data.Json

/-!
# Countries

A country is data, not code: adding one to `Polity.Catalog.countries` is enough for the ingestion
to fetch its series and for the API to serve them. The codes say how each statistical provider
names it.
-/

namespace Polity

open Lean

structure Country where
  /-- ISO 3166-1 alpha-2 code, the country's id throughout the API (`DE`). -/
  code : String
  /-- ISO 3166-1 alpha-3 code (`DEU`). -/
  iso3 : String
  /-- English name. -/
  name : String
  /-- Name in the country's own language. -/
  nativeName : String
  /-- ISO 4217 code of the currency its national statistics are published in. -/
  currency : String
  /-- Code in Eurostat's `geo` dimension, if Eurostat covers the country. -/
  eurostatCode : Option String := none
  /-- Code in the World Bank's API, if it covers the country. -/
  worldBankCode : Option String := none
  deriving Repr, Inhabited, ToJson, FromJson

end Polity
