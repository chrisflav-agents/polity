import Polity.Site
import Polity.Analyses.Pensions
import Polity.Analyses.Crises
import Polity.Analyses.Society
import Polity.Analyses.LivingStandards
import Polity.Analyses.ThenAndNow
import Polity.Analyses.Reforms
import Polity.Analyses.Health
import Polity.Analyses.AiLabour
import Polity.Analyses.PensionCalculator
import Polity.Analyses.Agenda2010

/-!
# The analyses

Every analysis the website publishes. A new one is a module under `Polity/Analyses/` whose last
declaration is its document, listed here.
-/

namespace Polity.Analyses

/-- The analyses, each with the file it is written in. -/
def all : Array Site.Entry := #[
  { doc := Pensions.doc.toPart, source := source% Pensions.doc,
    translations := #[(.de, Pensions.docDe.toPart)] },
  { doc := Crises.doc.toPart, source := source% Crises.doc,
    translations := #[(.de, Crises.docDe.toPart)] },
  { doc := Society.doc.toPart, source := source% Society.doc,
    translations := #[(.de, Society.docDe.toPart)] },
  { doc := LivingStandards.doc.toPart, source := source% LivingStandards.doc,
    translations := #[(.de, LivingStandards.docDe.toPart)] },
<<<<<<< HEAD
  { doc := ThenAndNow.doc.toPart, source := source% ThenAndNow.doc },
  { doc := Reforms.doc.toPart, source := source% Reforms.doc,
    translations := #[(.de, Reforms.docDe.toPart)] },
=======
  { doc := ThenAndNow.doc.toPart, source := source% ThenAndNow.doc,
    translations := #[(.de, ThenAndNow.docDe.toPart)] },
  { doc := Reforms.doc.toPart, source := source% Reforms.doc },
>>>>>>> 712c9a3929a5a8e4835462142b65b11f68f00b63
  { doc := Health.doc.toPart, source := source% Health.doc,
    translations := #[(.de, Health.docDe.toPart)] },
  { doc := AiLabour.doc.toPart, source := source% AiLabour.doc,
    translations := #[(.de, AiLabour.docDe.toPart)] },
  { doc := PensionCalculator.doc.toPart, source := source% PensionCalculator.doc,
    translations := #[(.de, PensionCalculator.docDe.toPart)] },
  { doc := Agenda2010.doc.toPart, source := source% Agenda2010.doc,
    translations := #[(.de, Agenda2010.docDe.toPart)] }] ++ Reforms.pages

end Polity.Analyses
