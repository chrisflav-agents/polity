import Polity.Model.Country

/-!
# Countries

The countries the project covers. Germany is the first and the only one with reforms; the others
are the OECD members its pension system is compared with (`Polity.Analysis.Pensions`). Mexico,
Colombia, Costa Rica and Turkey are left out: with young populations and low pension coverage their
spending per older person compares nothing. Another country needs an entry here and, for its
reforms, a module under `Polity.Catalog.Reforms`.
-/

namespace Polity.Catalog

open Polity

def countries : Array Country := #[
  { code := "DE", iso3 := "DEU", name := "Germany", nativeName := "Deutschland",
    currency := "EUR", eurostatCode := some "DE", worldBankCode := some "DEU" },
  { code := "AT", iso3 := "AUT", name := "Austria", nativeName := "Österreich",
    currency := "EUR", eurostatCode := some "AT", worldBankCode := some "AUT" },
  { code := "AU", iso3 := "AUS", name := "Australia", nativeName := "Australia",
    currency := "AUD", eurostatCode := none, worldBankCode := some "AUS" },
  { code := "BE", iso3 := "BEL", name := "Belgium", nativeName := "België",
    currency := "EUR", eurostatCode := some "BE", worldBankCode := some "BEL" },
  { code := "CA", iso3 := "CAN", name := "Canada", nativeName := "Canada",
    currency := "CAD", eurostatCode := none, worldBankCode := some "CAN" },
  { code := "CH", iso3 := "CHE", name := "Switzerland", nativeName := "Schweiz",
    currency := "CHF", eurostatCode := some "CH", worldBankCode := some "CHE" },
  { code := "CL", iso3 := "CHL", name := "Chile", nativeName := "Chile",
    currency := "CLP", eurostatCode := none, worldBankCode := some "CHL" },
  { code := "CZ", iso3 := "CZE", name := "Czechia", nativeName := "Česko",
    currency := "CZK", eurostatCode := some "CZ", worldBankCode := some "CZE" },
  { code := "DK", iso3 := "DNK", name := "Denmark", nativeName := "Danmark",
    currency := "DKK", eurostatCode := some "DK", worldBankCode := some "DNK" },
  { code := "EE", iso3 := "EST", name := "Estonia", nativeName := "Eesti",
    currency := "EUR", eurostatCode := some "EE", worldBankCode := some "EST" },
  { code := "ES", iso3 := "ESP", name := "Spain", nativeName := "España",
    currency := "EUR", eurostatCode := some "ES", worldBankCode := some "ESP" },
  { code := "FI", iso3 := "FIN", name := "Finland", nativeName := "Suomi",
    currency := "EUR", eurostatCode := some "FI", worldBankCode := some "FIN" },
  { code := "FR", iso3 := "FRA", name := "France", nativeName := "France",
    currency := "EUR", eurostatCode := some "FR", worldBankCode := some "FRA" },
  { code := "GB", iso3 := "GBR", name := "United Kingdom", nativeName := "United Kingdom",
    currency := "GBP", eurostatCode := none, worldBankCode := some "GBR" },
  { code := "GR", iso3 := "GRC", name := "Greece", nativeName := "Ελλάδα",
    currency := "EUR", eurostatCode := some "EL", worldBankCode := some "GRC" },
  { code := "HU", iso3 := "HUN", name := "Hungary", nativeName := "Magyarország",
    currency := "HUF", eurostatCode := some "HU", worldBankCode := some "HUN" },
  { code := "IE", iso3 := "IRL", name := "Ireland", nativeName := "Éire",
    currency := "EUR", eurostatCode := some "IE", worldBankCode := some "IRL" },
  { code := "IL", iso3 := "ISR", name := "Israel", nativeName := "ישראל",
    currency := "ILS", eurostatCode := none, worldBankCode := some "ISR" },
  { code := "IS", iso3 := "ISL", name := "Iceland", nativeName := "Ísland",
    currency := "ISK", eurostatCode := some "IS", worldBankCode := some "ISL" },
  { code := "IT", iso3 := "ITA", name := "Italy", nativeName := "Italia",
    currency := "EUR", eurostatCode := some "IT", worldBankCode := some "ITA" },
  { code := "JP", iso3 := "JPN", name := "Japan", nativeName := "日本",
    currency := "JPY", eurostatCode := none, worldBankCode := some "JPN" },
  { code := "KR", iso3 := "KOR", name := "Korea", nativeName := "대한민국",
    currency := "KRW", eurostatCode := none, worldBankCode := some "KOR" },
  { code := "LT", iso3 := "LTU", name := "Lithuania", nativeName := "Lietuva",
    currency := "EUR", eurostatCode := some "LT", worldBankCode := some "LTU" },
  { code := "LU", iso3 := "LUX", name := "Luxembourg", nativeName := "Lëtzebuerg",
    currency := "EUR", eurostatCode := some "LU", worldBankCode := some "LUX" },
  { code := "LV", iso3 := "LVA", name := "Latvia", nativeName := "Latvija",
    currency := "EUR", eurostatCode := some "LV", worldBankCode := some "LVA" },
  { code := "NL", iso3 := "NLD", name := "Netherlands", nativeName := "Nederland",
    currency := "EUR", eurostatCode := some "NL", worldBankCode := some "NLD" },
  { code := "NO", iso3 := "NOR", name := "Norway", nativeName := "Norge",
    currency := "NOK", eurostatCode := some "NO", worldBankCode := some "NOR" },
  { code := "NZ", iso3 := "NZL", name := "New Zealand", nativeName := "Aotearoa New Zealand",
    currency := "NZD", eurostatCode := none, worldBankCode := some "NZL" },
  { code := "PL", iso3 := "POL", name := "Poland", nativeName := "Polska",
    currency := "PLN", eurostatCode := some "PL", worldBankCode := some "POL" },
  { code := "PT", iso3 := "PRT", name := "Portugal", nativeName := "Portugal",
    currency := "EUR", eurostatCode := some "PT", worldBankCode := some "PRT" },
  { code := "SE", iso3 := "SWE", name := "Sweden", nativeName := "Sverige",
    currency := "SEK", eurostatCode := some "SE", worldBankCode := some "SWE" },
  { code := "SI", iso3 := "SVN", name := "Slovenia", nativeName := "Slovenija",
    currency := "EUR", eurostatCode := some "SI", worldBankCode := some "SVN" },
  { code := "SK", iso3 := "SVK", name := "Slovakia", nativeName := "Slovensko",
    currency := "EUR", eurostatCode := some "SK", worldBankCode := some "SVK" },
  { code := "US", iso3 := "USA", name := "United States", nativeName := "United States",
    currency := "USD", eurostatCode := none, worldBankCode := some "USA" }
]

def country? (code : String) : Option Country := countries.find? (·.code == code)

end Polity.Catalog
