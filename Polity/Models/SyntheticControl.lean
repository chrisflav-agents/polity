import Lean.Data.Json

/-!
# Synthetic control

What would a country's outcome have been without a reform? The synthetic control method (Abadie
and Gardeazabal 2003; Abadie, Diamond and Hainmueller 2010) builds the answer from other countries:
a weighted average of countries the reform did not reach (the donors), with weights that are not
negative and add up to one, chosen so that the average follows the treated country's outcome as
closely as possible in the years before the reform. After the reform, the gap between the country
and its synthetic twin is the estimate of what the reform changed, if nothing else set the country
apart from its twin in those years.

The weights minimise the squared distance over the years before, on the simplex. They are found
by accelerated projected gradient descent (FISTA, Beck and Teboulle 2009), with the Euclidean
projection onto the simplex of Duchi et al. (2008); the problem is convex, so the minimum found is
the minimum.

Whether a gap is unusual is judged by placebos: every donor is treated in turn as if it had had the
reform, with the other donors as its pool, and the ratio of the gap after to the misfit before
(root mean squared) is compared across all of them. The treated country's rank among these ratios
gives a permutation p-value (Abadie et al. 2010).
-/

namespace Polity.SyntheticControl

open Lean

/-- One country's outcome by year. -/
structure Outcome where
  id : String
  values : Array (Nat × Float)
  deriving Repr, Inhabited

def Outcome.value? (u : Outcome) (year : Nat) : Option Float := (u.values.find? (·.1 == year)).map (·.2)

/-- Whether the unit has a value in every one of the years. -/
def Outcome.covers (u : Outcome) (years : Array Nat) : Bool := years.all fun y => (u.value? y).isSome

private def dot (a b : Array Float) : Float :=
  (a.zip b).foldl (fun s (x, y) => s + x * y) 0

/-- The Euclidean projection of `v` onto the simplex `{w | w ≥ 0, Σ w = 1}` (Duchi, Shalev-Shwartz,
Singer and Chandra 2008): subtract the largest `θ` that leaves the positive parts summing to one. -/
def projectSimplex (v : Array Float) : Array Float := Id.run do
  if v.isEmpty then return v
  let u := v.qsort (· > ·)
  let mut sum := 0.0
  let mut theta := 0.0
  for i in [0:u.size] do
    sum := sum + u[i]!
    let t := (sum - 1) / (i + 1).toFloat
    if u[i]! - t > 0 then theta := t
  return v.map fun x => max (x - theta) 0

/-- The largest eigenvalue of a symmetric positive semi-definite matrix, by power iteration from
the vector of ones; at least a tiny positive number. -/
def largestEigenvalue (g : Array (Array Float)) (iterations : Nat := 100) : Float := Id.run do
  let n := g.size
  if n == 0 then return 1e-12
  let mut v : Array Float := Array.replicate n 1
  let mut lambda := 0.0
  for _ in [0:iterations] do
    let w := g.map (dot · v)
    let norm := Float.sqrt (dot w w)
    if norm ≤ 1e-300 then return 1e-12
    lambda := norm / Float.sqrt (dot v v)
    v := w.map (· / norm)
  return max lambda 1e-12

/-- The weights `w ≥ 0`, `Σ w = 1` that minimise `Σₜ (yₜ − Σⱼ wⱼ xⱼₜ)²`, where `xs[j]` is donor `j`'s
outcome over the same years as `y`: accelerated projected gradient descent with the step
`1 / L`, `L` twice the largest eigenvalue of the Gram matrix of the donors. -/
def fitWeights (y : Array Float) (xs : Array (Array Float)) (iterations : Nat := 5000) :
    Array Float := Id.run do
  let n := xs.size
  if n == 0 then return #[]
  if n == 1 then return #[1]
  -- The objective is wᵀGw − 2bᵀw + yᵀy with G the Gram matrix of the donors and b = X y.
  let g := xs.map fun a => xs.map (dot a ·)
  let b := xs.map (dot · y)
  let step := 1 / (2 * largestEigenvalue g)
  let mut w : Array Float := Array.replicate n (1 / n.toFloat)
  let mut z := w
  let mut t := 1.0
  for _ in [0:iterations] do
    let grad := (g.zip b).map fun (row, bj) => 2 * (dot row z - bj)
    let next := projectSimplex ((z.zip grad).map fun (zj, dj) => zj - step * dj)
    let t' := (1 + Float.sqrt (1 + 4 * t * t)) / 2
    z := (next.zip w).map fun (a, p) => a + (t - 1) / t' * (a - p)
    w := next
    t := t'
  return w

/-- A synthetic control to fit: the treated country, the countries it may be built from, the years
the weights are fitted to and the years after the reform. -/
structure Spec where
  treated : String
  pool : Array String
  preYears : Array Nat
  postYears : Array Nat
  deriving Repr, Inhabited

/-- A fitted synthetic control. -/
structure Result where
  treated : String
  /-- The donors used: the members of the pool with a value in every year, the treated left out. -/
  donors : Array String
  weights : Array Float
  preYears : Array Nat
  postYears : Array Nat
  /-- The treated country's outcome and its synthetic twin's, over the years before and after. -/
  actual : Array (Nat × Float)
  synthetic : Array (Nat × Float)
  /-- The root mean squared gap over the years before (the misfit) and after. -/
  preRmspe : Float
  postRmspe : Float
  /-- The mean gap, actual less synthetic, over the years after. -/
  meanPostGap : Float
  /-- The donors left out of the pool for want of data. -/
  missing : Array String
  deriving Repr, Inhabited

private def rms (xs : Array Float) : Float :=
  if xs.isEmpty then 0 else Float.sqrt (xs.foldl (fun s x => s + x * x) 0 / xs.size.toFloat)

private def meanOf (xs : Array Float) : Float :=
  if xs.isEmpty then 0 else xs.foldl (· + ·) 0 / xs.size.toFloat

def Result.gap? (r : Result) (year : Nat) : Option Float := do
  let a ← (r.actual.find? (·.1 == year)).map (·.2)
  let s ← (r.synthetic.find? (·.1 == year)).map (·.2)
  return a - s

def Result.gaps (r : Result) : Array (Nat × Float) :=
  (r.preYears ++ r.postYears).filterMap fun y => (r.gap? y).map (y, ·)

/-- The misfit after over the misfit before: large when the gap after is large against how well
the twin followed the country before. A perfect fit before counts as a misfit of 10⁻⁹, so that
any gap after it is very large. -/
def Result.ratio (r : Result) : Float := r.postRmspe / max r.preRmspe 1e-9

/-- The weight of a donor, 0 if it is not one. -/
def Result.weightOf (r : Result) (id : String) : Float :=
  ((r.donors.zip r.weights).find? (·.1 == id)).map (·.2) |>.getD 0

/-- The donors with a weight of at least `least`, heaviest first. -/
def Result.mainDonors (r : Result) (least : Float := 0.01) : Array (String × Float) :=
  ((r.donors.zip r.weights).filter (·.2 ≥ least)).qsort (·.2 > ·.2)

/-- The twin's outcome in a year from given weights. -/
private def combine (units : Array Outcome) (donors : Array String) (weights : Array Float)
    (year : Nat) : Float :=
  (donors.zip weights).foldl (init := 0) fun s (d, w) =>
    s + w * (((units.find? (·.id == d)).bind (·.value? year)).getD 0)

/-- A synthetic control with the given weights on the given donors, which must cover the years. -/
def withWeights (units : Array Outcome) (spec : Spec) (donors : Array String)
    (weights : Array Float) (missing : Array String := #[]) : Option Result := do
  let t ← units.find? (·.id == spec.treated)
  let years := spec.preYears ++ spec.postYears
  guard (t.covers years)
  let actual := years.map fun y => (y, (t.value? y).getD 0)
  let synthetic := years.map fun y => (y, combine units donors weights y)
  let gapIn (ys : Array Nat) := ys.map fun y =>
    (t.value? y).getD 0 - combine units donors weights y
  return { treated := spec.treated, donors, weights, preYears := spec.preYears,
           postYears := spec.postYears, actual, synthetic,
           preRmspe := rms (gapIn spec.preYears), postRmspe := rms (gapIn spec.postYears),
           meanPostGap := meanOf (gapIn spec.postYears), missing }

/-- The donors of a spec: the members of the pool other than the treated country with a value in
every year before and after, in the order of the pool; and those left out for want of data. -/
def donorsOf (units : Array Outcome) (spec : Spec) : Array String × Array String :=
  let years := spec.preYears ++ spec.postYears
  let pool := spec.pool.filter (· != spec.treated)
  pool.partition fun d => (units.find? (·.id == d)).any (·.covers years)

/-- Fit the synthetic control of a spec; `none` if the treated country lacks a year, or no donor
covers every year. -/
def fit (units : Array Outcome) (spec : Spec) (iterations : Nat := 5000) : Option Result := do
  let (donors, missing) := donorsOf units spec
  guard !donors.isEmpty
  let t ← units.find? (·.id == spec.treated)
  guard (t.covers (spec.preYears ++ spec.postYears))
  let y := spec.preYears.map fun yr => (t.value? yr).getD 0
  let xs := donors.map fun d =>
    let u := (units.find? (·.id == d)).get!
    spec.preYears.map fun yr => (u.value? yr).getD 0
  withWeights units spec donors (fitWeights y xs iterations) missing

/-- Germany against the unweighted mean of the donors: a difference-in-differences, the change of
the gap from the years before to the years after. -/
def equalWeights (units : Array Outcome) (spec : Spec) : Option Result := do
  let (donors, missing) := donorsOf units spec
  guard !donors.isEmpty
  withWeights units spec donors (Array.replicate donors.size (1 / donors.size.toFloat)) missing

/-- The difference-in-differences of a result: the mean gap after less the mean gap before. -/
def Result.difference (r : Result) : Float :=
  r.meanPostGap - meanOf (r.preYears.filterMap r.gap?)

/-- One placebo: a donor treated as if it had had the reform. -/
structure Placebo where
  unit : String
  ratio : Float
  meanPostGap : Float
  preRmspe : Float
  deriving Repr, Inhabited

/-- The placebos in space: each donor of `r` in turn, fitted from the other donors of `r`. -/
def placebos (units : Array Outcome) (r : Result) (iterations : Nat := 5000) : Array Placebo :=
  r.donors.filterMap fun d => do
    let p ← fit units { treated := d, pool := r.donors.filter (· != d), preYears := r.preYears,
                         postYears := r.postYears } iterations
    return { unit := d, ratio := p.ratio, meanPostGap := p.meanPostGap, preRmspe := p.preRmspe }

/-- The rank of the treated country's ratio among its own and the placebos' (1 = the largest; ties
count against the treated), and the permutation p-value: the rank over the number of countries. -/
def rank (r : Result) (ps : Array Placebo) : Nat × Float :=
  let k := 1 + (ps.filter (·.ratio ≥ r.ratio)).size
  (k, k.toFloat / (ps.size + 1).toFloat)

/-- The fits without each donor of weight at least `least` in turn. -/
def leaveOneOut (units : Array Outcome) (r : Result) (least : Float := 0.01)
    (iterations : Nat := 5000) : Array (String × Result) :=
  (r.mainDonors least).filterMap fun (d, _) => do
    let s ← fit units { treated := r.treated, pool := r.donors.filter (· != d),
                         preYears := r.preYears, postYears := r.postYears } iterations
    return (d, s)

/-- Years from `a` to `b`, both included. -/
def years (a b : Nat) : Array Nat := (List.range (b + 1 - a)).toArray.map (a + ·)

end Polity.SyntheticControl
