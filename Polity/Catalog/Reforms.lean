import Polity.Catalog.Reforms.DE

/-!
# Reforms of all countries
-/

namespace Polity.Catalog

open Polity

def reforms : Array Reform := DE.reforms

def reformsOf (country : String) : Array Reform := reforms.filter (·.country == country)

def reform? (country id : String) : Option Reform :=
  reforms.find? fun r => r.country == country && r.id == id

end Polity.Catalog
