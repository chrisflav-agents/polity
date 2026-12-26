import Polity.Figure
import Polity.Doc.Source
import Polity.Models.AiLabour.Scenarios

/-!
# The models of AI and the labour market, documented

The pages of the three models the analysis of AI and the labour market uses: the economy, its
calibration and back-test, and the value chain laid over it. `Polity.Models.all` lists them.
-/

namespace Polity.Models

/-- The economy: tasks, automation, search in the labour market, and the distribution. -/
def aiLabourMarket : Model where
  id := "ai-labour-market"
  name := "Tasks, AI and the labour market"
  summary := "An economy in which AI takes over tasks from two groups of workers, each with a \
    labour market of its own, year by year from 2025: unemployment, wages, the labour share, \
    output, consumption and inequality."
  description := #[
    "Output is made from ordinary capital and a range of tasks (Acemoglu and Restrepo). Each \
    task is done either by workers of one of two groups, or, once it is automated, by AI \
    capital: software, computing power, robots. The groups are workers without a university \
    degree, whose work is more routine, and workers with one. Four forces move tasks: what AI \
    can do grows along a logistic curve of capability; firms automate what AI can do at a \
    finite speed, and only where it is cheaper than labour; new tasks in which labour has the \
    advantage keep appearing and dilute the automated share; and AI makes workers more \
    productive in the tasks they keep.",
    "Labour and AI-performed tasks are combined with an elasticity of substitution below one: \
    the less there is of the work only people do, the more it is worth. Between the two groups \
    of workers the elasticity is above one, as estimates of the college wage premium suggest.",
    "Each group has a labour market with search frictions (Diamond, Mortensen and Pissarides): \
    firms post vacancies, wages are bargained, and workers lose and find jobs at rates that \
    depend on how tight the market is. A worker whose tasks are automated loses the job with \
    some probability and must retrain before searching again: that is structural \
    unemployment. Frictional unemployment is the rate the current flows would sustain without \
    displacement. Unemployed workers drift towards the better-paid group.",
    "Households save a share of their income that rises with the return on capital and hold \
    ordinary and AI capital so that both earn the same after tax. The state taxes labour, \
    capital and the net income of AI capital, and pays benefits, a basic income and \
    retraining; a transfer in proportion to market income balances its budget. Incomes of \
    capital owners and of employed and unemployed workers of each group give a Gini \
    coefficient: a lower bound, since incomes within each group are equal.",
    "The model runs in quarterly steps and reports each year. Money values are relative to \
    output per adult in the first year."]
  formulas := #[
    "Y = Z · K^β · X^(1−β)",
    "X = CES_σ((S_C, S_L), (C, B)),  B = S_L · CES_σL(S_g ÷ S_L, h A_g E_g ÷ S_L)",
    "S_C = Σ_g a_g m_g,  S_g = (1 − a_g) m_g",
    "c(t) = 1 ÷ (1 + e^(−k (t − t_mid)))",
    "dφ_g/dt = k c(t) (φ̄_g − φ_g) − ν_g φ_g",
    "da_g/dt = κ π_g (φ_g − a_g)⁺ − ν_g a_g",
    "π_g = logistic(ln[(w_g ÷ h A_g) ÷ (p_C (r ÷ (1 − τ_C) + δ_C + g_p))] ÷ ς)",
    "c_g y_g ÷ q(θ_g) = (1 − η)(y_g − z_g) ÷ (r̄ + s_g + η f(θ_g)),  f(θ) = μ θ^(1−ξ)",
    "w_g = min(y_g, (1 − η) z_g + η y_g (1 + c_g θ_g)),  z_g = (b + ℓ) w_g(previous)",
    "displaced_g = χ · κ π_g (φ_g − a_g)⁺ dt ÷ (1 − a_g) · E_g",
    "labour share = Σ_g w_g E_g ÷ Y",
    "Gini = Σ_i Σ_j p_i p_j |y_i − y_j| ÷ (2 P Σ_i p_i y_i)"]
  assumptions := #[
    "One good: relative prices of goods and services do not change, only that of AI capital.",
    "Technology is a path, not an outcome: capability, the share of tasks AI can ever do, and \
    the rate of new tasks are scenario choices. New tasks are not more productive than old ones.",
    "Saving follows a rule, not a plan: it rises with the return on capital up to 40% of income.",
    "A closed economy with two groups of workers and fixed shares of wealth.",
    "Displacement, retraining and moves between groups are reduced forms without empirical \
    counterparts in the data used: they set the height of the unemployment peak.",
    "Labour supply does not respond to wages or a basic income, except through the hours policy."]
  parameters := #[
    ("σ, elasticity between AI and labour tasks", "0.7 (literature, 0.5–0.9)"),
    ("σ_L, elasticity between the groups", "1.4 (Katz and Murphy 1992)"),
    ("β, capital elasticity", "0.356 (estimated)"),
    ("t_mid, k, capability midpoint and steepness", "2040, 0.2 a year (scenario)"),
    ("φ̄, share of tasks AI can do at full capability", "0.45 / 0.40 (scenario)"),
    ("κ, adoption hazard", "0.094 a year (diffusion of past technologies)"),
    ("ν, new tasks", "0.4% / 0.6% of the tasks a year (Acemoglu and Restrepo 2019)"),
    ("α, productivity gain from AI at full capability", "10% / 15% (field experiments)"),
    ("μ, job-finding rate", "5.53 a year (CPS flows)"),
    ("s, separation rates", "0.244 / 0.127 a year (estimated)"),
    ("χ, share of displaced workers who lose the job", "0.5 (no estimate, 0.25–0.75)"),
    ("ρ_M, retraining rate", "0.5 a year (no estimate, 0.25–1)"),
    ("δ_C, g_p, depreciation and price fall of AI capital", "0.286, 0.041 a year (BEA, ICT)"),
    ("τ_L, τ_K, labour and capital taxes", "30%, 25%")]
  references := #[
    "Acemoglu, D. and Restrepo, P. (2018). The race between man and machine. American \
    Economic Review 108(6).",
    "Acemoglu, D. and Restrepo, P. (2022). Tasks, automation, and the rise in US wage \
    inequality. Econometrica 90(5).",
    "Pissarides, C. (2000). Equilibrium Unemployment Theory, 2nd ed. MIT Press.",
    "Katz, L. and Murphy, K. (1992). Changes in relative wages, 1963–1987. Quarterly Journal \
    of Economics 107(1).",
    "AI and society: model specification. \
    https://github.com/chrisflav/ai-and-society/blob/main/docs/model.md"]
  implementation := "Polity.AiLabour.simulate"
  source := source% Polity.AiLabour.simulate

/-- How the parameters are set from data, and the test on computerisation. -/
def aiLabourCalibration : Model where
  id := "ai-labour-calibration"
  name := "Calibration and back-test of the AI labour model"
  summary := "How the parameters of the model of AI and the labour market are set from US data \
    of 2015–2024, and how the model does when run on computerisation from 1980."
  description := #[
    "Parameters with a direct counterpart in the data are set from it: the depreciation and \
    price decline of AI capital are those of information and communication technology (ICT) \
    in the BEA's fixed-asset accounts, the job-finding rate comes from the flows of the \
    Current Population Survey, the adoption speed from the diffusion of 31 household \
    technologies since 1900.",
    "Seven parameters without a counterpart are estimated so that the model's first decade \
    matches eight statistics of the data: the labour share, ICT capital relative to GDP, the \
    college wage premium, investment, growth of GDP per person, unemployment with and without \
    a degree, and a stable wealth-to-output ratio. Each statistic is weighted by how precisely \
    it is known, judged from the spread of alternative measures. Growth is matched in a run \
    without new AI, since the years of the data had none.",
    "The search takes about half an hour and is run by the study (`ai-society calibrate`); \
    polity copies its estimates and checks that they reproduce the statistics.",
    "The back-test runs the same model from 1980, with ICT as the AI capital. It is \
    calibrated to the economy of 1980, the path of ICT capital, the growth of output per \
    worker and the share of college graduates in 2015, and leaves the labour share, wages by \
    education and unemployment free. A variant adds a productivity trend of its own for \
    college workers, estimated to match the college premium of 2015."]
  formulas := #[
    "estimate = argmin Σ_k ((m_k(θ) − d_k) ÷ sd_k)²",
    "Var θ ≈ (J'WJ)⁻¹,  J = ∂m ÷ ∂θ,  W = diag(1 ÷ sd²)",
    "δ_K = (δ Ω − δ_C c) ÷ (Ω − c)",
    "κ = k ÷ 2, k the median logistic slope of past technologies"]
  assumptions := #[
    "The target uncertainties are judgements, not sampling errors.",
    "ICT stands in for AI capital: its depreciation, price decline and initial share.",
    "The elasticity σ, displacement and retraining, and future capability are not identified by \
    the data: every value of σ between 0.5 and 0.9 fits about equally well."]
  parameters := #[
    ("labour share, 2015–2023", "0.589 (PWT)"),
    ("ICT capital, 2015–2024", "11.5% of GDP (BEA)"),
    ("college premium, 2015–2024", "2.07 (Census)"),
    ("investment, 2015–2024", "21.5% of GDP (BEA)"),
    ("growth of GDP per person, 2000–2024",
      "1.34% a year in the study's vintage of the BEA data"),
    ("unemployment without and with a degree", "4.2%, 2.25% (BLS)")]
  references := #[
    "Shimer, R. (2012). Reassessing the ins and outs of unemployment. Review of Economic \
    Dynamics 15(2).",
    "Comin, D. and Hobijn, B. (2004). Cross-country technology adoption. Journal of Monetary \
    Economics 51(1).",
    "Feenstra, R., Inklaar, R. and Timmer, M. (2015). The next generation of the Penn World \
    Table. American Economic Review 105(10).",
    "AI and society: calibration and back-test. \
    https://github.com/chrisflav/ai-and-society/blob/main/docs/calibration.md"]
  implementation := "Polity.AiLabour.baseline"
  source := source% Polity.AiLabour.baseline

/-- Who captures the gain from AI along the chain that supplies it. -/
def aiValueChain : Model where
  id := "ai-value-chain"
  name := "The AI value chain"
  summary := "How the gain from AI divides between workers, compute and energy, model \
    providers, intermediaries, the owners of the firms that use AI, and consumers."
  description := #[
    "The block runs a scenario's economy twice, as specified and without AI progress, and \
    takes the difference: the gain in net output, the gain in wages, and the spending on AI \
    services, all at competitive prices. It does not feed back into the economy.",
    "AI services reach the firms that use them through three layers: compute and energy, \
    model providers and intermediaries. Each adds a markup: compute a path that falls as \
    capacity is built; providers and intermediaries that of Cournot competition between a \
    number of firms, capped by the alternative of an open-weight model or of building the \
    service in-house. Users buy less at the higher price along a demand curve whose surplus \
    at cost equals the gain of the economy, which fixes its elasticity.",
    "What is left after the deadweight loss, the providers' fixed costs, the workers' gain and \
    the three layers' rents goes to the firms that use AI; a share of it they pass on to their \
    customers in lower prices. The present values of the parts, discounted at 3% a year, give \
    each group's share of the surplus."]
  formulas := #[
    "m = (1 + μ_I)(p_M + θ_I),  p_M = (1 − ω)(1 + μ_M)(p_H + θ_M) + ω (p_H + θ_M),  \
      p_H = (1 + μ_H) θ_H",
    "μ = L ÷ (1 − L),  L = min(1 ÷ (N ε), 0.9)",
    "ε = 1 + Q* ÷ ΔY*",
    "q = m^(−ε),  DWL = Q* [(m^(1−ε) − 1) ÷ (1 − ε) − (m − 1) m^(−ε)]",
    "S = ΔY* − DWL − F,  workers = (1 − DWL ÷ ΔY*) ΔWB*",
    "firms = S − workers − compute − providers − intermediaries,  consumers = ρ · firms"]
  assumptions := #[
    "The parameters are provisional, set from evidence on margins, prices and market shares, \
    not calibrated.",
    "Workers' gain is the competitive economy's, scaled by the deadweight loss: it does not \
    respond to the chain, by construction.",
    "With constant-elasticity demand a monopolist can keep less than 1/e (37%) of the potential \
    surplus; with linear demand it keeps a half. No evidence decides between the two.",
    "Market structure and pass-through are paths, not outcomes of entry or regulation."]
  parameters := #[
    ("cost shares: compute, providers, intermediaries", "0.5, 0.2, 0.3"),
    ("compute markup", "150% falling to 30%, half-life 4 years"),
    ("frontier providers", "3"),
    ("open-weight premium and share", "100% → 20%; 20% → 35% of use"),
    ("intermediaries, in-house premium", "8, 30%"),
    ("pass-through to prices", "50% → 70%"),
    ("discount rate", "3%")]
  references := #[
    "Nordhaus, W. (2004). Schumpeterian profits in the American economy. NBER Working Paper \
    10433.",
    "AI and society: who captures the gains from AI. \
    https://github.com/chrisflav/ai-and-society/blob/main/docs/value-capture.md"]
  implementation := "Polity.AiLabour.ValueChain.simulate"
  source := source% Polity.AiLabour.ValueChain.simulate

end Polity.Models
