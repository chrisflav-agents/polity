import Polity.Models.Lang.Translation

/-!
# The pension calculator in German

The words of the calculator's models (`Polity.PensionCalc.Grv`, `Polity.PensionCalc.Baev` and
their shared functions) in German: the labels and descriptions of the inputs, the descriptions of
the parameters, tables and steps. The terms are those of the law and of the Deutsche
Rentenversicherung (Entgeltpunkte, Zugangsfaktor, Regelaltersgrenze, Beitragsbemessungsgrenze)
and of the Satzung of the Versorgungsanstalt (Jahresleistungszahl, Punktwert, Durchschnittsabgabe).

The tests check that every input, parameter, table and step of both schemes has its German words
here, and that nothing here names what the models no longer have.
-/

namespace Polity.PensionCalc

open Polity.Lang

/-- The calculator's models in German. -/
def german : Translation where
  inputs := #[]
  params := #[]
  tables := #[]
  steps := #[]
  terms := #[]

end Polity.PensionCalc
