import Polity.Model.Country

/-!
# Countries

The countries the project covers. Germany is the first; another country needs an entry here and,
for its reforms, a module under `Polity.Catalog.Reforms`.
-/

namespace Polity.Catalog

open Polity

def countries : Array Country := #[
  { code := "DE", iso3 := "DEU", name := "Germany", nativeName := "Deutschland",
    currency := "EUR", eurostatCode := some "DE", worldBankCode := some "DEU" }
]

def country? (code : String) : Option Country := countries.find? (·.code == code)

end Polity.Catalog
