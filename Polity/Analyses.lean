import Polity.Site
import Polity.Analyses.Pensions

/-!
# The analyses

Every analysis the website publishes. A new one is a module under `Polity/Analyses/` whose last
declaration is its document, listed here.
-/

namespace Polity.Analyses

/-- The analyses, each with the file it is written in. -/
def all : Array Site.Entry := #[
  { doc := Pensions.doc.toPart, source := source% Pensions.doc }]

end Polity.Analyses
