import Polity.Doc.Genre
import Polity.Models.Catalog
import Polity.Api.Handlers

/-!
# Then and now

Every indicator in two years, side by side.
-/

namespace Polity.Analyses.ThenAndNow

open Polity

def focus : String := "DE"

def fromYear : Nat := 1995

def toYear : Nat := 2024

def categoryName : Category → String
  | .economy => "Economy"
  | .prices => "Prices"
  | .labour => "Work"
  | .income => "Income and poverty"
  | .socialProtection => "Social protection"
  | .publicFinance => "Public finances"
  | .demography => "Population"
  | .health => "Health"
  | .housing => "Housing"
  | .environment => "Environment"
  | .education => "Education and access"
  | .politics => "Democracy and politics"
  | .safety => "Crime and safety"

def categoryOrder : Array Category := #[.economy, .income, .socialProtection, .labour, .prices,
  .housing, .publicFinance, .demography, .health, .education, .politics, .safety, .environment]

/-- Every indicator of a category in the two years. -/
def table (cat : Category) : Calc Figure := do
  let ids := (Catalog.indicators.filter (·.category == cat)).map (·.id)
  let store ← Calc.storeOf #[focus] (ids.push Catalog.deflatorId)
  let some country := Catalog.country? focus | throw s!"no country {focus}"
  Calc.step s!"Took each indicator in {fromYear} and {toYear}, or the nearest year within two, \
    and its change: in percent for amounts, in points for shares and rates."
  Calc.uses Models.realPrices "Deflated the change of amounts in euros by consumer prices."
    (some "change after inflation = (b ÷ (a × CPI(to) ÷ CPI(from)) − 1) × 100")
  let rows := (Api.compare store country fromYear toYear).filter fun r => ids.contains r.indicator
  if rows.isEmpty then throw s!"no indicator of {categoryName cat}"
  let num (v : Option Float) (d : Nat) (unit := "") : Cell :=
    { text := (v.map fun x => formatNumber x d ++ unit).getD "–", value := v }
  let year (v : Option Float) (y : Option Nat) (asked : Nat) (d : Nat) : Cell :=
    match v, y with
    | some x, some y =>
      { text := formatNumber x d ++ (if y != asked then s!" ({y})" else ""), value := some x }
    | _, _ => { text := "no data" }
  return {
    title := categoryName cat, kind := .table,
    columns := #["Indicator", "Unit", toString fromYear, toString toYear, "Change",
      "After inflation"],
    cells := rows.filterMap fun r => do
      let i ← Catalog.indicator? r.indicator
      let rel := i.measure.relativeChange
      return #[{ text := i.name }, { text := i.unit },
        year r.fromValue r.fromYear fromYear i.decimals, year r.toValue r.toYear toYear i.decimals,
        if rel then num r.pctChange 1 "%" else num r.change i.decimals,
        num r.realPctChange 1 "%"] }

def economy : Calc Figure := table .economy
def income : Calc Figure := table .income
def socialProtection : Calc Figure := table .socialProtection
def labour : Calc Figure := table .labour
def prices : Calc Figure := table .prices
def housing : Calc Figure := table .housing
def publicFinance : Calc Figure := table .publicFinance
def demography : Calc Figure := table .demography
def health : Calc Figure := table .health
def education : Calc Figure := table .education
def politics : Calc Figure := table .politics
def safety : Calc Figure := table .safety
def environment : Calc Figure := table .environment

end Polity.Analyses.ThenAndNow

open Polity Polity.Doc Polity.Analyses.ThenAndNow

def Polity.Analyses.ThenAndNow.doc : Verso.Doc.VersoDoc Analysis := #doc (Analysis) "Then and now" =>
%%%
slug := "then-and-now"
date := "2026-12-18"
summary := "Every indicator in 1995 and in 2024, side by side, with amounts in euros also after inflation."
tags := #["overview", "Germany"]
%%%

Every indicator in 1995 and 2024, side by side. Where a year has no figure, the table uses the nearest year within two and shows which. Amounts in euros also appear {model "real-prices"}[after inflation]. Each series can be followed year by year in the {series "DE" "cpi"}[data].

:::figure economy
:::

:::figure income
:::

:::figure socialProtection
:::

:::figure labour
:::

:::figure prices
:::

:::figure housing
:::

:::figure publicFinance
:::

:::figure demography
:::

:::figure health
:::

:::figure education
:::

:::figure politics
:::

:::figure safety
:::

:::figure environment
:::
