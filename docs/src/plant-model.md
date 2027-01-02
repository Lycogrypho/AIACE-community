# The plant model: an ultrafiltration pilot

AIACE controls a simulated process it cannot see - the **plant model**: the controlled system's model, whatever the
system is - a process plant, a machine or a vehicle ("plant" in the control-theory sense). The one shipped is `uf-test`, a small
ultrafiltration pilot skid: one pump, two valves and one membrane module, whose membrane slowly fouls. This page
describes it as AIACE runs it; the definition itself is
[`uf-test.json`](../../demo/src/main/resources/plantmodel/uf-test.json), a JSON document whose equations are
[Leonardo](https://github.com/Lycogrypho/Leonardo) expressions, checked as a whole when it loads.

See also: [Quickstart](getting-started.md) - [Cheat sheet](cheatsheet.md) - [The controller](controller.md) -
[Writing a scenario](scenarios.md) - [the pilot's original brief](../../examples/UF_Test.md).

## The process

![P&ID of the ultrafiltration pilot](../../demo/src/main/resources/plantmodel/uf-test.svg)

The pump **P1** draws feed from tank TK1 and pushes it along the membrane module. Part of the flow passes the
membrane (the **permeate**, the product), leaves through valve **FCV2** and is measured by **FT2**; the rest (the
**retentate**) returns to the tank through valve **FCV1**. **FT1** measures the feed flow, **PT1** and **PT2** the
pressures on either side of the membrane. The difference **PT1 - PT2** pushes water through the membrane - and, above
a limit, breaks it.

## Variables

The controller moves three **manipulated variables** (MVs) and reads four **process variables** (PVs).

| MV | Unit | Range | Start value | Rate limit | What it is |
|---|---|---|---|---|---|
| `P1`   | % | 0 .. 100 | 60  | 10 %/s | pump speed |
| `FCV1` | % | 0 .. 100 | 100 | 5 %/s  | retentate valve opening |
| `FCV2` | % | 0 .. 100 | 0   | 5 %/s  | permeate valve opening |

| PV | Unit | Range | Measures |
|---|---|---|---|
| `FT1` | m3/h | 0 .. 8 | feed flow (`Q_f`) |
| `FT2` | m3/h | 0 .. 2 | permeate flow, the product (`Q_v2`) |
| `PT1` | bar  | 0 .. 4 | feed-side pressure (`P1p`) |
| `PT2` | bar  | 0 .. 4 | permeate-side pressure (`P2p`) |

An actuator moves towards its commanded value no faster than its rate limit, so a step on the page becomes a
ramp in the process. A plant model's MV may also declare a `deadBand` (units; a controller proposes no smaller move)
and a `learnBand` (`[lo, hi]` inside its range: where Learn may move it); uf-test declares neither.

## Equations

Eight states are integrated over each sample time `Ts` with a fourth-order Runge-Kutta method, 20 sub-steps per
cycle, and more when a sub-step would be longer than 0.05 s (`"integration": { "method": "RK4", "substeps": 20,
"maxStep": 0.05 }`): the fastest time constants are 0.05 s, and the method holds stable only while a step is within
about 2.8 of them. The states are the fouling, the two valve openings, the pump's speed and the four transmitters' outputs. The two pressures
are **algebraic unknowns**: at every evaluation they are solved so that the flows balance at both nodes, with
Leonardo's `nsolve`, starting from the last solution. Written as they are in the definition - Leonardo's grammar has no
`sqrt` (a square root is `^0.5`) and calls the scalar maximum `maximum`:

| Element | Expression |
|---|---|
| Pump speed | `d(N)/dt = (P1 - N) / tau_p` |
| Pump head left | `H = a * (N/100)^2 - P1p` |
| Pump and feed channel | `Q_f = H / ((abs(H) + eps) * (b + k_ch))^0.5` |
| Retentate valve FCV1 | `Q_r = Kv1 * (maximum(0, V1)/100) * P1p / (abs(P1p) + eps)^0.5` |
| Membrane | `Q_m = LpA * damage * (P1p - P2p) / (1 + F)` |
| Permeate valve FCV2 | `Q_v2 = Kv2 * (maximum(0, V2)/100) * P2p / (abs(P2p) + eps)^0.5` |
| Feed-side node, solved for `P1p` | `Q_f - Q_r - Q_m = 0` |
| Permeate node, solved for `P2p` | `Q_m - Q_v2 = 0` |
| Valve openings | `d(V1)/dt = (FCV1 - V1) / tau_v1`, `d(V2)/dt = (FCV2 - V2) / tau_v2` |
| Fouling | `d(F)/dt = accel * (k_t + k_v * Q_m / 3600)` |
| Transmitters | `d(FT1_t)/dt = (Q_f - FT1_t) / tau_ft`, `FT2_t` the same on `Q_v2`; `d(PT1_t)/dt = (P1p - PT1_t) / tau_pt`, `PT2_t` the same on `P2p`; the PVs FT1, FT2, PT1, PT2 are these |

The pump follows the affinity laws (pressure with the square of the speed, a droop with the flow); the valves pass
a flow proportional to the square root of the pressure across them; the membrane follows Darcy's law with the
fouling `F` in series with the clean membrane - so as `F` grows, the same pressure pushes less permeate through.
The liquid is incompressible and the pipes rigid, so the pressures follow the flows within the cycle. What takes
time is physical: the pump's speed follows its command `P1` behind the drive's ramp and the impeller's inertia
(`tau_p`, 2 s), and each transmitter damps what it measures - the flowmeters more (`tau_ft`, 1 s) than the pressure
transmitters (`tau_pt`, 0.5 s). The controller sees the damped values, the alarm the true pressures. The two dampings
differ as they do on a real skid, and it matters: the permeate node makes FT2 exactly proportional to PT1 - PT2
(Darcy's law), so one damping on both would hand Learn two CVs carrying one signal, and it would refuse them. `eps` only smooths the square roots near zero; the pump's root is signed, so with both
valves shut the pump holds its shut-off head `a * (N/100)^2` and delivers nothing. Each valve's opening `V1`, `V2`
follows its position with a time constant
(`tau_v1`, `tau_v2`): 0.05 s for new valves - no lag a cycle can see - and longer as a valve wears, which the
scenario `valve-wear` scripts. The controller sees the positions, never the openings.

## Parameters

Every parameter can be changed while the run goes, in the page's **Parameters...** drawer (top part).

| Parameter | Unit | Default | Range | Meaning |
|---|---|---|---|---|
| `a` | bar | 3.0 | 0.5 .. 10 | pump shut-off pressure at 100 % speed |
| `b` | bar/(m3/h)^2 | 0.0333 | 0.001 .. 1 | pump curve droop |
| `k_ch` | bar/(m3/h)^2 | 0.01875 | 0.001 .. 1 | feed channel pressure drop |
| `Kv1` | m3/h/bar^0.5 | 7 | 0.1 .. 50 | FCV1's flow coefficient, fully open |
| `Kv2` | m3/h/bar^0.5 | 2 | 0.1 .. 50 | FCV2's flow coefficient, fully open |
| `LpA` | m3/(h*bar) | 1.0 | 0.1 .. 10 | membrane area times clean-water permeability |
| `k_t` | 1/s | 1.4e-5 | 0 .. 0.01 | fouling growth with time |
| `k_v` | 1/m3 | 0.55 | 0 .. 100 | fouling growth with the volume filtered |
| `accel` | - | 1 | 0 .. 1000 | fouling acceleration, a demo knob: 1 is honest physics |
| `dP_break` | bar | 2.0 | 0.5 .. 4 | PT1 - PT2 above which the membrane breaks |
| `damage` | - | 1 | 1 .. 100 | the membrane's permeability factor; the break sets it to 5 |
| `eps` | bar | 0.0001 | 1e-8 .. 0.1 | regularisation of the pump's and valves' square roots (numerical) |
| `tau_v1` | s | 0.05 | 0.05 .. 120 | FCV1's response: the time constant of its opening behind its position (wear) |
| `tau_v2` | s | 0.05 | 0.05 .. 120 | FCV2's response, the same |
| `tau_p` | s | 2 | 0.05 .. 60 | P1's response: the time constant of the pump's speed behind its command |
| `tau_ft` | s | 1 | 0.05 .. 30 | the flow transmitters' damping: FT1 and FT2 behind the true flows |
| `tau_pt` | s | 0.5 | 0.05 .. 30 | the pressure transmitters' damping: PT1 and PT2 behind the true pressures |

## Phases and the alarm

| Phase | MVs | Controller |
|---|---|---|
| **Start** | forced to P1 60 %, FCV1 100 %, FCV2 0 % - the skid circulating, nothing produced | not allowed: the station is held in Manual |
| **Process** | the operator's (Manual) or the controller's (Auto) | allowed |

The alarm **`membrane_break`** is raised when `P1p - P2p > dP_break` and **latches**: the membrane stays broken
(`damage` 5, five times the permeability) for the rest of the run, and the page shows a red banner. The controller keeps
PT1 - PT2 under its own, lower limit (1.8 bar by default) precisely so that this never happens.

## Fouling and the demo

With honest physics (`accel` 1) the membrane loses a few percent of its permeability over a working day; a demo
cannot wait that long, so `accel` speeds fouling up - the shipped scenario `hybrid-drift` sets it to 4, and the
controller's Hybrid mode checks its model as the process drifts ([the controller](controller.md#hybrid)).

## Valve wear

The scenario `valve-wear` ages both valves in irregular steps, drawn once from a seeded generator and written into
the script, so every run repeats: their time constants grow from under a second to 60 s, FCV1's `Kv1` grows (erosion,
7 to 12.8) and FCV2's `Kv2` shrinks (clogging, 2 to 1.14). A slower valve alone changes no steady-state gain; the
capacities change the gains, so the model learnt on new valves goes wrong and Hybrid re-learns it.

## Noise lives in the link, not in the plant model

The plant model is always ideal. **Measurement noise** (on every transmitted PV) and **actuator noise** (on every
applied MV) are added between the plant model and the controller, each a fraction of the variable's range, drawn
from the run's seed - so a run with the same seed repeats exactly. Set them with **noise % meas.** and **act.** in
the top bar. **Offsets** (a [scenario](scenarios.md#event-kinds)'s) shift a transmitted PV without touching the process: a
misread instrument.

## Drawing a P&ID

The P&ID above is live on the page: each instrument and actuator shows its value from the latest cycle - an MV's
position, a PV as transmitted - and the membrane turns red while `membrane_break` is raised. It is drawn from the
symbol library AIACE ships,
[`docs/pid/symbols.svg`](../pid/symbols.svg): one named group per element - lines and instruments, valves and
dampers, pumps, fans and drives, vessels, filters and exchangers, rolls and web handling - for `uf-test` and the plant
models planned beside it (HVAC, bio-fermenter, roll-to-roll). Copy the groups into a new drawing, give each placed
symbol to its variable by its tag text or by its id (`FCV1`, `FT2`), and keep its `aiace-value` text: that is where
the page writes the current value; a symbol naming no variable shows "-". A group named after an alarm turns its
`aiace-alarm` shapes red while the alarm is raised. A plant model whose `diagram` names an `.svg` is drawn live; any
other picture is shown as it is, and a plant model without one shows none. A live drawing must be a well-formed SVG
document: the page drops its scripts, its `foreignObject` elements, its event handlers (`on...`), its `javascript:`
links and the `animate` or `set` elements that change a link before drawing it, and binds its symbols once, when it
is loaded; the server lets the page run no script but its own files. The library's header lists every convention.
