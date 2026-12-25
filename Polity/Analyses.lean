import Polity.Site
import Polity.Analyses.Pensions
import Polity.Analyses.Crises
import Polity.Analyses.Society
import Polity.Analyses.LivingStandards

/-!
# The analyses

Every analysis the website publishes. A new one is a module under `Polity/Analyses/` whose last
declaration is its document, listed here.
-/

namespace Polity.Analyses

/-- The analyses, each with the file it is written in. -/
def all : Array Site.Entry := #[
  { doc := Pensions.doc.toPart, source := source% Pensions.doc },
  { doc := Crises.doc.toPart, source := source% Crises.doc },
  { doc := Society.doc.toPart, source := source% Society.doc },
  { doc := LivingStandards.doc.toPart, source := source% LivingStandards.doc }]

end Polity.Analyses
