import Polity.Figure
import Polity.Doc.Source
import Polity.Models.Pensions

/-!
# The models, documented

Each model of the website has a page made from its entry here: what it does, its formulas, what
it assumes and where its code is. A figure names the models it uses (`Calc.uses`), and the site
build checks that each is listed in `Models.all`.
-/

namespace Polity.Models

/-- Pension spending per old person, against national income per person of working age. -/
def costPerOldPerson : Model where
  id := "cost-per-old-person"
  name := "Pension cost per old person"
  summary := "What a country spends on pensions for each person of 65 and over, as a share of the \
    national income per person of working age."
  description := #[
    "Countries spend very different shares of their GDP on pensions, mostly because they have \
    different numbers of old people. Dividing the share by the number of people of 65 and over \
    per person aged 15 to 64 takes out the age of the population. What is left is the spending \
    on each old person, as a share of the output of each person of working age.",
    "The OECD gives spending as a share of GDP. Multiplying by GDP over gross national income \
    (GNI) of the same year, both in the national currency, turns it into a share of national \
    income. GNI is GDP without the income that leaves the country: the profits of foreign-owned \
    firms, which make Ireland's GDP 40% larger than its national income, and the wages of \
    commuters from abroad, which do the same for Luxembourg. Against GDP, both would look cheaper \
    than they are.",
    "Since both sides are shares of the same country's income in the same year, currencies and \
    price levels cancel."]
  formulas := #[
    "cost = spending (% of GDP) × GDP ÷ GNI ÷ (people 65+ ÷ people 15–64) × 100"]
  assumptions := #[
    "The dependency ratio and GDP are taken from the same year as the spending, or up to two \
    years away if that year is missing.",
    "Private pension spending, where counted, is the OECD's mandatory and voluntary private \
    spending; it is not published for every country."]
  implementation := "Polity.Pensions.countryPensions"
  source := source% Polity.Pensions.countryPensions

/-- The countries that no other country beats on both cost and outcome. -/
def costFrontier : Model where
  id := "cost-frontier"
  name := "Frontier of cost and outcome"
  summary := "The countries that no other country beats on both cost and outcome: along it, a \
    better outcome costs more."
  description := #[
    "A country is beaten if another costs as little or less and has an outcome as good or better, \
    and is strictly better on one of the two. The countries no one beats form the frontier, also \
    called the Pareto frontier after the economist Vilfredo Pareto.",
    "A country off the frontier could, on these two measures alone, have the same outcome for \
    less money, or a better one for the same. The frontier says nothing about why: other measures \
    left out of the picture may explain the gap."]
  formulas := #[
    "a beats b ⇔ cost(a) ≤ cost(b) ∧ outcome(a) ≥ outcome(b) ∧ \
      (cost(a) < cost(b) ∨ outcome(a) > outcome(b))",
    "frontier = { b | no a beats b }, ordered by cost"]
  assumptions := #["Lower cost is better and a higher outcome is better."]
  implementation := "Polity.Pensions.frontier"
  source := source% Polity.Pensions.frontier

/-- The contribution rate a pension needs, by the return contributions earn. -/
def lifeCycle : Model where
  id := "life-cycle"
  name := "Contribution over a working life"
  summary := "The share of every wage a worker must pay in for a given pension, at a given return \
    above inflation."
  description := #[
    "A worker pays the same share of the wage every year of work. Wages rise by a fixed rate \
    above inflation. Each year's contribution earns a fixed real return until retirement. The \
    pension is a fixed share of the last wage and rises with wages every year of retirement; \
    what is left of the savings keeps earning the same return.",
    "The contribution rate is the one at which the savings at retirement pay for the pensions \
    exactly. A pension paid from current wages earns, in this sense, the growth of total wages \
    (Samuelson 1958, Aaron 1966); a saved and invested one earns what markets pay."]
  formulas := #[
    "C(r) = Σₖ₌₀ⁿ⁻¹ gᵏ (1 + r)ⁿ⁻¹⁻ᵏ ÷ gⁿ⁻¹, the savings at retirement per unit of the last wage",
    "P(r) = Σⱼ₌₀ᵐ⁻¹ gʲ⁺¹ ÷ (1 + r)ʲ, the pensions' value at retirement per unit of the last wage",
    "contribution rate = replacement × P(r) ÷ C(r)"]
  assumptions := #[
    "The working life, the retirement and the growth of wages are the same for everyone and fixed.",
    "Returns are steady: no year of losses, no fees, no taxes.",
    "Moving from one system to the other makes one generation pay twice, for its parents' \
    pensions and for its own; the model leaves that out."]
  parameters := #[("Working years", "45"), ("Years of retirement", "20"),
    ("Real growth of wages", "1% a year"), ("Pension", "48% of the last wage")]
  references := #[
    "Samuelson, P. A. (1958), An Exact Consumption-Loan Model of Interest, Journal of Political \
    Economy 66(6).",
    "Aaron, H. (1966), The Social Insurance Paradox, Canadian Journal of Economics 32(3)."]
  implementation := "Polity.Pensions.LifeCycle.contributionRate"
  source := source% Polity.Pensions.LifeCycle.contributionRate

/-- The return of paying pensions from current wages: the growth of the wage bill. -/
def wageBillReturn : Model where
  id := "wage-bill-return"
  name := "Return of paying from current wages"
  summary := "The average growth of total wages above inflation over twenty years: what a pension \
    paid from current wages earns."
  description := #[
    "When today's workers pay today's pensioners, the contributions of each year pay that year's \
    pensions. The pensions can grow only as fast as the total wages the contributions are taken \
    from: the number of workers times their wages. That growth is the return of the system.",
    "Total wages here are the compensation of employees in the national accounts, employers' \
    contributions included, deflated by the consumer price index. The return is the average \
    yearly growth between the first and last of twenty years."]
  formulas := #["return = ((W_last ÷ P_last) ÷ (W_first ÷ P_first))^(1 ÷ years) − 1"]
  assumptions := #[
    "The past twenty years say something about the next forty. As the workforce shrinks, the \
    return shrinks with it."]
  implementation := "Polity.Pensions.realGrowth"
  source := source% Polity.Pensions.realGrowth

/-- The median of the countries, used as a reference line. -/
def median : Model where
  id := "median"
  name := "Median"
  summary := "The middle value: half the countries are above it and half below."
  description := #[
    "The median of a set of numbers is the one in the middle when they are sorted, or the mean \
    of the two in the middle when there is an even number of them. Unlike the average, a few \
    extreme values do not move it."]
  implementation := "Polity.Pensions.median"
  source := source% Polity.Pensions.median

/-- Every model, in the order of the list of models. -/
def all : Array Model := #[costPerOldPerson, costFrontier, lifeCycle, wageBillReturn, median]

end Polity.Models
