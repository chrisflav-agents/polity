import Polity.Data.Catalog.Crises.DE
import Polity.Data.Catalog.Reforms.DE
import Polity.Data.Catalog.Reforms.German

/-!
# Reforms of all countries
-/

namespace Polity.Catalog

open Polity

/-- Every reform and event, by the date it took effect. -/
def reforms : Array Reform :=
  ((DE.reforms ++ DE.crises).toList.mergeSort fun a b => a.date ≤ b.date).toArray

def reformsOf (country : String) : Array Reform := reforms.filter (·.country == country)

def reform? (country id : String) : Option Reform :=
  reforms.find? fun r => r.country == country && r.id == id

end Polity.Catalog
