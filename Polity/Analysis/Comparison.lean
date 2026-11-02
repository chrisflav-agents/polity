import Polity.Analysis.Transform
import Polity.Model.Reform

/-!
# Comparing a targeted group with an untargeted one

A reform that targets a group — the low-paid, families with children — is read against a similar
group it leaves alone. The comparison series is the targeted group's value relative to the other
group's: a ratio in percent for amounts and indices, a difference in points for shares. What
moves both groups alike (a recession, prices) cancels; what moves only the targeted group stays.
The series is then evaluated like any other, so its trend before the reform is the counterfactual
of how the two groups would have kept moving apart or together.
-/

namespace Polity

/-- The targeted series relative to the comparison series, at the periods both have. -/
def Comparison.series (treated control : Transformed) : Except String Transformed := do
  if treated.measure != control.measure then
    throw "the two groups are measured differently"
  let ratio := treated.measure.relativeChange
  let obs := treated.observations.filterMap fun o =>
    (control.observations.find? (·.period == o.period)).bind fun c =>
      if ratio then
        if c.value == 0 then none
        else some { o with value := o.value / c.value * 100,
                           flag := o.flag.orElse fun _ => c.flag }
      else some { o with value := o.value - c.value, flag := o.flag.orElse fun _ => c.flag }
  let unit := if ratio then "% of the comparison group" else "points above the comparison group"
  return { unit, observations := obs, nominal := false, measure := .share, bounded := false }

end Polity
