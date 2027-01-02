# Cheat sheet

Everything on AIACE's page, and every parameter, on one page. Ranges are the values a field accepts; a value
outside is refused, and the panel you typed it in shows the reason in red.

See also: [Quickstart](getting-started.md) - [The plant model](plant-model.md) - [The controller](controller.md) -
[Writing a scenario](scenarios.md).

## Top bar

| Control | What it does |
|---|---|
| **Run** + `cycles/s or max` | runs at that many cycles per wall-clock second, or `max` as fast as they compute |
| **Pause** / **Step** | stops between cycles / runs exactly one |
| **Ts**, **seed** | the sample time (0.001 .. 3600 s) and the noise seed of the *next* run - applied by Reset |
| plant model selector | the plant model of the next run; shown only when the server offers more than one, and this build has one (`uf-test`) |
| controller selector | a controller kind (**PID** in this build) or *no controller* for the next run; "press Reset to apply" while it differs from the run's |
| **Reset...** | a new run of the plant model with Ts, seed and the chosen controller, from cycle 0, paused. A dialog first offers **Export the current run first** and what to **keep** of this run - setpoints, operator MVs, controller parameters (same controller only), plant model parameters, the identified model (same controller and Ts: the controller is restored with its model and history), all ticked until unticked and remembered; each kept value is checked against the new run and refused there, in the event log, if it no longer fits |
| `scenario...` + **Play** | plays a shipped script, or one of the library (`<name> (library)`, after the shipped ones), from the next cycle - its cycles count from there - and names it beside Play until it ends (`scenario-ended`: at its stop, which pauses the run, or replaced by another); live commands stay possible. A library scenario that does not fit the run is greyed, its reasons in its tooltip |
| **Delete** | shown with a library scenario chosen: removes it from the library, after a confirmation |
| **Load scenario...** | plays a scenario you wrote, from a JSON file, as Play does - checked whole against the run first, refused with every reason ([writing a scenario](scenarios.md)); it lasts for the run, unless **save to library** is ticked: then it is also saved into the library (`scenarios/` beside the database) under the file's name |
| `noise % meas.` / `act.` + **Set noise** | measurement and actuator noise, % of each variable's range (0 .. 50) |
| **Record** / **Stop recording** | writes the run into the database from the next cycle; then *CSV of run n* downloads it |
| **Export** / **Import** | the whole run as one JSON document / a document back, refused whole if any part does not fit |
| status (right) | the cycle, plant time, running or paused, overruns (cycles slower than asked) |
| red banner | a raised alarm (`membrane_break`) |
| *connection to the server lost - retrying* | beside the name: the event stream lost the server, and the browser retries it; a request the server did not answer says so in the panel that sent it |

## Plant panel (left)

| Part | What it shows or does |
|---|---|
| **Start** / **Process** | the phase: Start forces the MVs to a safe circulation and holds the station in Manual |
| Manipulated variables | each MV's actuator position; in **Manual** the field beside it sets the operator's value |
| **M** beside an MV | that MV in manual: the operator's value in Auto too, the controller driving the others; Learn refuses while one is |
| Process variables | each PV as transmitted (noise and offsets included) and its true value (faint) |
| P&ID | the pilot's diagram ([the plant model](plant-model.md)), live: each instrument's and actuator's latest value, the membrane red on `membrane_break` |

## Chart (centre)

| Control | What it shows |
|---|---|
| **Overlay** | every variable in % of its range, on one plot; hover for engineering units |
| **Small multiples** | one plot per variable, in its own units; the time axis under the last |
| line styles | solid: true value - faint: transmitted - dashed: setpoint - dash-dot: commanded MV - dotted: the controller's proposal (Manual, or an MV in manual) |
| `dP` | PT1 - PT2, computed from the two PVs, on its own axis beside its 1.8 bar limit |
| events list | the last eight events: commands, refusals, the controller's (model identified, autotuning, `relearning` and, when the operator or a phase takes the station mid-way or a permission is withheld, `relearning-abandoned`; `model-swapped` / `model-kept`; `permission` when Adaptation or Excitation is switched; `excitation-paused` / `excitation-resumed` at a learning limit or a withheld excitation; `override-active` / `override-released`, `loop-saturated`, `loop-failed`, `pairing-refused`, `tuning-refused`; `performance-degraded`) |
| red line | why the last command of the top bar was refused; a panel's own refusals show in that panel |

## Controller panel (right)

| Control | What it does |
|---|---|
| **Off** / **Learn** / **Control** / **Hybrid** | the mode ([the controller](controller.md#modes)); greyed out while no controller is bound. Off holds the MVs applied, learns and adapts nothing, keeps the model; leaving it starts from the MVs applied |
| **Adaptation** / **Excitation** | the PLC's two permissions, both allowed at start (lit). Adaptation withheld: Hybrid controls as Control does, a re-learning under way abandoned, and autotuning does not start by itself after Learn or a swap (the **Autotune** button still does). Excitation withheld: Learn's approach holds the MVs and its excitation pauses at the learning point (the PID's step tests and relay wait, one under way starting again); Hybrid does not start a re-learning (*re-learning deferred*) and abandons one under way |
| **Auto** / **Manual** | the station: the controller's moves applied, or the operator's (the controller keeps proposing, so the return to Auto is bumpless) |
| **Autotune** / **Stop** | tunes the controller on its own model, in the background; greyed out until there is a model (hover for why); its progress shows under it, and **Stop** ends a search under way, the tuning in force kept (`autotune-stopped`). It searches the loops' closed-loop times - only with the `simc` or `imc` tuning rule, else refused - plus `shift_cycles` in time-shared, or mimo-pi's two factors; it needs a `prbs` or `steps` model |
| Setpoints | each CV's value, its setpoint (`SP`, the limit for `dP`) and its error - setpoint minus value, or for `dP` the margin to the limit, red when passed; a `within` CV shows its `band` and a field per limit (`lower`, `upper` - sent as `<cv>.lower` / `<cv>.upper`), its margin to the nearer one; type new values (the edited fields are marked) and press **Apply** or Enter: every edited setpoint applies together, on one cycle, or none does |
| Status | the controller's phase, its model's quality, and what it is doing |

| Status phase | Meaning |
|---|---|
| `approaching` / `exciting` / `recording` | Learn: going to the learning point / exciting it / recording the operator's moves (Manual) |
| `ready` / `refusing` | Learn: a model identified / identification refused, with the reason |
| `controlling` / `tracking` | its MVs applied (Auto) / proposed but not applied (Manual) |
| `off` | mode Off: the MVs applied held, nothing learnt or adapted |
| `relearning` | Hybrid: re-learning around the held MVs; while a CV is above its learning limit it does not start, the status saying *re-learning deferred* |
| `holding` | the MVs held: a loop's output not a number (`loop-failed`), or a tuning refused (`tuning_rule` cannot tune a loop - the reason is in the status) |
| `refusing` (no model) | Control or Hybrid without a model: it will not guess; on `manual` tuning the PID controls without one |

In Hybrid without a model to check (after a relay or closed-loop Learn) the PID controls on the ultimate points, its
status saying so.

## Parameters... drawer (bottom)

A sheet over the page, scrolling: the plant model's parameters first ([listed on its page](plant-model.md#parameters)),
then the controller's, each as name, value, field, unit and description (also on the name, on hover). Type a value and
press Enter - a choice (`structure`, `tuning_rule`) is picked from its list; it applies between cycles. A set the controller cannot
run with is refused, with the reason. The controller's parameters are listed on its page: [the PID's](controller.md#parameters).

## Compare runs... drawer (bottom)

Two recorded runs on one chart - Control against Hybrid on the same seed and scenario, say. The runs come from
the server's database, which it opens by default. If it could not, its console says why, and the drawer lists nothing.

| Control | Effect |
|---|---|
| **List runs** | lists the recorded runs - id, start, controller, cycles, the first scenario played - and chooses the last two |
| two run selectors | the first run (solid) and the second (dashed) |
| variable boxes | the MVs, PVs and setpoints (`<cv>_sp`) to draw, at most 8 |
| **Compare** | draws the chosen variables of both runs in % of range against the cycle counted from each run's first, a variable one colour in both; the hover shows the value in its unit. A run longer than 2 000 cycles is drawn one cycle in every n |

## Shipped scenarios

| Scenario | Plays | Length |
|---|---|---|
| `nominal-day` | Learn a model, then eight hours of Control through setpoint steps while the membrane fouls | 28800 cycles |
| `manual-intervention` | an operator takes over in Manual, moves the permeate valve, hands back to Auto | 1500 |
| `hybrid-drift` | Learn, then Hybrid while the membrane fouls four times faster than real: the PID re-learns when its model has gone wrong | 7200 |
| `tuning-test` | autotuning's own test case: FT2 and FT1 steps, then an offset on FT2's measurement | 300 |
| `valve-wear` | Learn, then Hybrid through FT2 steps every 400 cycles while the valves wear: slower (to 60 s), FCV1 eroding, FCV2 clogging | 12000 |

Every scenario needs a controller bound, one with the CVs its setpoints name (the PID has them); played without
one, it is refused with that reason. A scenario's cycles count from the cycle Play starts it at. Each that learns
guards its opening Learn with `"unless": "model"`: played when the controller already has a model, it skips the Learn
(`scenario-skipped`) and goes on with that model. Event kinds: `phase`, `station`, `mode`, `sp`, `mv`, `offset`,
`parameter`, `stop` ([writing a scenario](scenarios.md#event-kinds)).

## Command line

```
java -Xmx256m -jar demo/target/aiace.jar [--port n] [--listen local|any] [--trusted-network] [--public-port n] [--no-browser] [--db sqlite|h2] [--db-file path]
```

| Option | Default | Meaning |
|---|---|---|
| `--port n` | 8080 | the port, on 127.0.0.1 unless `--listen any`; `0` takes any free one (the address printed is the real one) |
| `--listen local\|any` | local | `any` listens on every interface - inside a container, whose port the host publishes on its own loopback; the page still answers only requests addressed to `localhost` or `127.0.0.1`, and only from this machine unless `--trusted-network` |
| `--trusted-network` | off | any machine that reaches the port may drive the run: the container image's, whose requests come through the host's forwarding - publish it on the host's loopback only |
| `--public-port n` | none | a second port accepted in the address, the host's side of a container's published port (`-p 127.0.0.1:9090:8080` with `--public-port 9090`) |
| `--no-browser` | off | do not open the page |
| `--db sqlite\|h2` | sqlite | the database runs are recorded into |
| `--db-file path` | `aiace.sqlite` / `aiace.h2` | its file, in the working directory by default; a path with `;` or `?` is refused (the database driver would read what follows as settings) |

`-Xmx256m` (a JVM option, before `-jar`) caps the server's heap: without it the JVM sizes the heap to the machine
(about 730 MiB of memory on the one measured, for under 20 MiB of live data). The self-contained image's launcher
(`AIACE-demo.exe`) sets it itself and takes the same options. From the sources, `sbt demo/run` does
the same after `sbt buildUi`.

At most 8 pages follow one server's run at once; a ninth is refused (503) until one is closed.

The CSV of a recorded run has one row per cycle: `cycle`, `plant_time`, then each MV and PV with its transmitted
value (`FT2`, `FT2_transmitted`) and each setpoint as `<cv>_sp` (`FT2_sp`). The same names choose a run's variables
at `/api/runs/<id>/series?names=FT2,FT2_sp` (JSON, true values, at most 2 000 cycles); `/api/runs` lists the runs.
