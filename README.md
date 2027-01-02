<p align="center"><img src="docs/src/images/Banner.svg" alt="AIACE: a Greek warrior with shield and spear between the letters" width="600"/></p>

# AIACE Community

[![CI](https://github.com/Lycogrypho/AIACE-community/actions/workflows/ci.yml/badge.svg)](https://github.com/Lycogrypho/AIACE-community/actions/workflows/ci.yml)

AIACE Community is the open-source community companion of AIACE (Advanced Industrial Automation Control Engine), a
commercial product for advanced process control. It is a demonstrator of advanced process control: a **multivariable
PID that learns a model of a process it cannot see, pairs and tunes its loops on that model, and re-learns as the
process drifts**, run against a simulated plant in the browser, together with the open libraries it is built from. The
first plant model is an ultrafiltration pilot skid: a pump, two valves and one membrane module, with fouling that
slowly closes the membrane. [AIACE Community and AIACE](#aiace-community-and-aiace) lists what only the commercial AIACE has.

> **Status: released.** The plant model, the simulation loop and its scenarios, the server, the browser page and the
> multivariable PID (Learn, Control, Hybrid, autotuning) run from one JAR, in the
> [releases](https://github.com/Lycogrypho/AIACE-community/releases). The libraries are on Maven Central. What does not
> exist yet is listed apart, under [Planned features](#planned-features).

The program calls itself AIACE-demo. Aiace is also the Italian version of Αἴας, the Greek hero who fought against
Troy.

**Where it fits.** Identifying a process, pairing loops and tuning them is usually left to the engineer, with tools
apart from the controller. AIACE Community shows the whole loop on one screen: excite the process, identify a model,
tune the loops on that model, control, and re-learn when the model goes stale. Every controller is kept free of the
server, the user interface and the plant model, so the controllers become a library of their own. The mathematics
comes from **[Leonardo](https://github.com/Lycogrypho/Leonardo)**, a Scala 3 library for symbolic and numeric mathematics by the same author (see [How Leonardo is used](#how-leonardo-is-used)).

## A first look

Copied from a run of the JAR on 2026-12-25, seed 0, no noise (the [Quickstart](docs/src/getting-started.md) walks
through it). The server starts:

```
AIACE-demo - Advanced Industrial Automation Control Engine: serving http://127.0.0.1:8080/, recording into Sqlite aiace.sqlite
```

In **Learn** mode the PID moves the process for 600 cycles, identifies a model of a plant it cannot see, and reads each
loop's pair off it:

```
model na 3, nb 3, nk 1; validation error 0.0014143353960745914 of range;
FT2-FCV2 K 0.001258 tau 1.06 s theta 0.110 s; FT1-FCV1 K 0.02011 tau 0.950 s theta 0.161 s;
dP-P1 K 0.01212 tau 2.25 s theta 0.459 s; relative gains 0.862, 0.862, Niederlinski 1.160
```

Then it tries to improve its tuning by simulating the closed loop on that model, in the background:

```
Controller: autotuning: at most 300 closed-loop simulations of 'tuning-test' on the identified model
Controller: no tuning better than the one in force found (31 evaluations): J 1.416644804656839
```

In **Control** mode, a step of FT2's setpoint from 0.5 to 0.6 m3/h: FCV2 opens fully within three cycles, and the pump's
valve-position loop takes over the load. FT2 reaches 0.599 after 53 cycles and holds 0.6000 by the 100th, while FT1
stays within 0.004 of its 4.000 m3/h: three MVs for two setpoints.


|                  | Before the step      | 100 cycles after it   |
| ---------------- | -------------------- | --------------------- |
| FT2              | 0.5000 m3/h          | 0.6000 m3/h           |
| FT1              | 4.000 m3/h           | 4.000 m3/h            |
| P1 / FCV1 / FCV2 | 69.6 / 63.4 / 85.3 % | 73.1 / 55.3 / 85.7 %  |
| PT1 - PT2        | 0.535 bar            | 0.649 bar (limit 1.8) |

## Main characteristics

Every characteristic below is built and tested.

- **The controller is black-box.** It sees the variables' names, units and ranges and the values exchanged each
  cycle, never the plant model's equations, so learning a model has a meaning.
- **Three modes, one meaning for every controller kind**: *Learn* acquires a model and a tuning, *Control* uses them
  fixed, *Hybrid* controls and re-learns when the model goes stale. An **Auto / Manual station** is a separate switch:
  in Manual the operator drives the actuators while the controller keeps tracking, so the return to Auto is bumpless.
- **Loops as a plant would run them**: FT2 on its valve, FT1 on its valve, dP's limit overriding the pump, and a
  valve-position loop keeping FCV2 where it can move both ways. The pairing is measured on the identified model
  (relative gains, Niederlinski's index) and refused when it would not stay stable.
- **Tuned on the model**: SIMC, IMC, Ziegler-Nichols or Tyreus-Luyben, from each pair's first-order-plus-dead-time
  model or from a loop's ultimate point; learnt by a pseudo-random experiment, step tests, a relay or Ziegler and
  Nichols' closed loop; coupled in four structures (decentralised, static decoupler, multivariable PI, time-shared).
- **Autotuning**: each loop's closed-loop time chosen by simulating the closed loop **on the identified model**,
  scored by tracking, move effort, limit margin, overshoot and settling. It runs at the end of Learn or on demand, in
  the background, and the tuning in force keeps controlling until a better one is found.
- **The plant model is data**: its equations are Leonardo expressions in a JSON document, checked as a whole when
  loaded (every name resolved, every expression compiled) and refused with every fault named if any part is wrong. The
  ultrafiltration pilot is one such document.
- **Noise belongs to the link**, not to the plant: measurement and actuator noise at separate levels, reproducible
  from one seed.
- **It declines rather than guesses**: a controller without a model refuses to control; every failure has a named
  fallback shown in the page; an autotuning result is labelled "best found", never "optimal".
- **Everything is recorded and portable**: runs are stored into SQLite or H2 in plain, documented tables with a CSV export. It is possible to save the whole state of a run to a JSON document that can be imported again, and two recorded runs can be compared on one chart;
- **Architecture**: a JVM server (plant model, controller, simulation loop, persistence) and a Scala.js client, single
  user on localhost, server-sent events one way and HTTP POST the other.

## AIACE Community and AIACE

AIACE Community is the open part of AIACE, under the GPL. The commercial AIACE adds controllers and an application
that runs them against real plants. Both use the same controller contract: the open Scala interface between a
controller, a plant model and the simulation.


| Feature                                                                  | AIACE Community | AIACE (commercial)                             |
| ------------------------------------------------------------------------ | --------------- | ---------------------------------------------- |
| Multivariable PID: Learn, Control, Hybrid, autotuning                    | Yes             | Yes                                            |
| Model predictive controller (MPC)                                        | No              | Yes                                            |
| Fuzzy controller                                                         | No              | Yes                                            |
| The Advanced Controller Application: controllers against real PLCs       | No              | Yes                                            |
| Controller library and controller contract                               | Yes             | Yes                                            |
| Simulated ultrafiltration pilot, scenarios, recording, export and import | Yes             | Yes                                            |
| Browser demonstration as one runnable JAR                                | With the PID    | With the PID, the MPC and the fuzzy controller |
| Licence                                                                  | GPL-3.0-only    | Commercial                                     |

Only in the commercial AIACE:

- **A model predictive controller (MPC).** It learns a model of a process it cannot see, tunes itself on that model
  and re-learns when the model goes stale, with the same Learn / Control / Hybrid modes and the same Auto / Manual
  station as the PID. It has three designs: a state observer with a Kalman filter (the default), no observer, and a
  grey-box design that fits a structure of the process you describe as a document of expressions.
- **A fuzzy controller**: Mamdani or Sugeno rule bases written as JSON documents. It needs no model.
- **The Advanced Controller Application** runs AIACE's controllers against real PLCs over OPC UA or Modbus TCP. It is
  configured from the PLC and has its own browser page, served over HTTPS with an administrator sign-in. It runs as a
  JAR, as a service or in a container.
- **The demonstration with the MPC and the fuzzy controller included**, as one runnable JAR.

For a commercial licence of AIACE, see [www.grypho.it](https://www.grypho.it).

## Installation

AIACE Community's demonstration runs as one JAR. It needs a **Java 25** runtime (`java -version`). Download `aiace.jar`
from the [releases](https://github.com/Lycogrypho/AIACE-community/releases), or build it from source (next section) with
`sbt dist`, as `demo/target/aiace.jar`. The [changelog](CHANGELOG.md) says what each release holds. Then:

```
java -Xmx256m -jar aiace.jar
```

```
AIACE-demo - Advanced Industrial Automation Control Engine: serving http://127.0.0.1:8080/, recording into Sqlite aiace.sqlite
```

It serves the page on loopback and opens it in the default browser. Options: `--port n` (`0` for any free port; the
address printed is the real one), `--no-browser`, `--db sqlite|h2` and `--db-file path` (runs are recorded into
`aiace.sqlite` in the working directory by default). Stop it with Ctrl+C. The JAR carries `LICENSE`, `COPYING`,
`LICENSE-APACHE` and `NOTICE`, the inventory of what it bundles. On Java 25 it prints one warning about
`sun.misc.Unsafe` (from the Scala runtime); `java --sun-misc-unsafe-memory-access=allow -jar aiace.jar` silences it.

**In Docker**: `sbt demoImage` builds the container image without Docker, as `demo/target/aiace-demo-image.tar`;
`docker load -i demo/target/aiace-demo-image.tar`, then `docker run --rm -p 127.0.0.1:8080:8080 ghcr.io/lycogrypho/aiace:local` serves the page at `http://localhost:8080/`. Publish it on the host's loopback, as
here: the image trusts every peer that reaches it. On another port, add the image's arguments with `--public-port`,
e.g. `-p 127.0.0.1:9090:8080 ... --listen any --trusted-network --no-browser --db-file /data/aiace.sqlite --public-port 9090`. Recordings go to `/data` in the container; `-v aiace-recordings:/data` keeps them.

**Without Java**: `sbt distImage`, on JDK 25.0.5 or later, builds, for the operating system it runs on, a folder with its own Java runtime
and a launcher: `demo/target/image/AIACE-demo/`, zipped as `demo/target/aiace-<os>-<arch>.zip`. Unzip it anywhere and
run the launcher (`AIACE-demo\AIACE-demo.exe` on Windows, `AIACE-demo/bin/AIACE-demo` on Linux) with the same options;
nothing else needs installing. An image built on one operating system runs only on that one.

## Building from source

Requirements: **JDK 25** (`JAVA_HOME`; the floor of Leonardo 3.9.1), sbt 1.13, and Node.js for the Scala.js tests.
Every library, Leonardo 3.9.1 included, comes from Maven Central. Then, in the repository's folder:

```
sbt test            # every project, JVM and Scala.js
sbt checks          # the repository guards: source rules, the controllers' import seam, Scaladoc, binary compatibility
sbt uiTest          # the page's render tests, after `npm install` (jsdom; nothing else needs it)
sbt demo/run        # the demonstration's server, at http://127.0.0.1:8080/
sbt dist            # the runnable JAR, demo/target/aiace.jar, with the page linked into it
sbt distImage       # the JAR with its own Java runtime and a launcher, for this operating system
```

The server runs the ultrafiltration plant model, paused, and serves it on loopback (`--port n` for another port than
8080). Build the browser page into it first:

```
sbt buildUi
sbt demo/run
```

```
AIACE-demo - Advanced Industrial Automation Control Engine: serving http://127.0.0.1:8080/, recording into Sqlite aiace.sqlite
```

## Documentation

- **[Quickstart](docs/src/getting-started.md)** - from the build to a multivariable PID that has learnt the pilot,
  tuned its loops and follows a setpoint step, every value from a real run.
- **[Cheat sheet](docs/src/cheatsheet.md)** - every control of the page and every parameter, in tables.
- **[The plant model](docs/src/plant-model.md)** - the ultrafiltration pilot: variables, equations, phases, the alarm.
- **[The PID](docs/src/controller.md)** - what it sees, its loops and structures, tuning, its modes, autotuning, its
  fallbacks and its parameters.
- **[Writing a scenario](docs/src/scenarios.md)** - the scenario format, every event kind, learning only when needed,
  and loading your own from the page.
- **[Structure](docs/src/images/structure.svg)** - the projects, their packages and the controllers' seam
  ([`docs/structure.puml`](docs/structure.puml)).

## User interface

One page at that address, for a 1920 x 1080 screen. The top bar runs the simulation (run at a number of cycles per
second or `max`, pause, single step, reset with a sample time and a seed) and sets the noise levels in % of each
variable's range; a red banner shows a raised alarm. The plant panel moves the phases (Start, Process), shows every
variable and takes the operator's MV values in Manual, above the plant's P&ID, which is live: each instrument and
actuator shows its latest value, and the membrane turns red on its alarm. The chart overlays every variable in % of
its range (hover for engineering units) or shows one plot per variable (dP, PT1 - PT2, beside its limit). The
controller panel holds the Learn / Control / Hybrid selector, the separate Auto / Manual station, Autotune with its
progress, the setpoints and the controller's status; each panel shows the answers to its own commands. Every parameter
is in the Parameters... sheet over the page. A value the server refuses is shown with its reason.

The controller is chosen beside Reset (the PID, or none) and bound when Reset is pressed. In Learn the PID moves the
process around its learning point, identifies its own model, then tunes its loops on it (**Autotune** asks again);
Control uses them, Hybrid checks and re-learns. A shipped scenario plays a whole path from the top bar:
`nominal-day`, `manual-intervention`, `hybrid-drift` (a membrane fouling four times faster than real), `valve-wear`
(valves that slow down and change capacity), `tuning-test` (autotuning's test case); **Load scenario...** plays one
you wrote ([writing a scenario](docs/src/scenarios.md)) and may save it into a scenario library beside the database,
listed under Play from then on. Reset... can keep the run's setpoints, operator MVs, parameters and identified model.

**Record** writes the run, from the next cycle, into the server's database (SQLite `aiace.sqlite` in the working
directory unless the server was started with `--db h2` or `--db-file <path>`), and the link beside it downloads the run
as CSV: one row per cycle, every variable's true and transmitted value, each setpoint as `<cv>_sp`. The **Compare
runs...** drawer draws chosen variables of two recorded runs on one chart, from each run's first cycle. **Export**
downloads the whole state of the run as a JSON document; **Import** loads one back (refused as a whole, with every
reason named, if any part does not fit) and the run continues from that cycle, paused.

The projects are `shared` (cross-built for the JVM and Scala.js: variable descriptors, values, protocol),
`controllers` (the controller library: the PID, the trivial kinds, the controller contract, identification and
tuning, the configuration reader, the expression compiler), `runtime` (what a server needs beside its domain: the clock,
the HTTP hardening, JDBC access, the job queue, the recorded sample), `demo` (the demonstration server: plant models,
simulation, recording, the page's server), `web` (the page, Scala.js) and `web-render` (the page's render tests).
`guards` holds the repository checks, among them the rule that a controller reaches nothing but the contract, its own
packages, `expression`, Leonardo, ujson and the standard library, which the classpath enforces too: `controllers`
cannot see `demo`.

## How Leonardo is used

AIACE Community keeps the application - what the plant is, when to excite it, what a good tuning means, when a model is stale, but writes no control-theory mathematics of its own: that belongs to Leonardo.


| Part        | Leonardo                                                                                                                                                                                                                                                                                                                             |
| ----------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ |
| Plant model | each equation parsed by `Parser.parse` and compiled once by `compile` over one vector of states, inputs and parameters; integrated by AIACE's Runge-Kutta step                                                                                                                                                                        |
| Noise       | `drawSamples` over a standard normal: Leonardo's stateless SplitMix64, one stream per run, the cycle as the offset                                                                                                                                                                                                                   |
| Learn       | `prbsSequence` for the excitation, `arxOrderSelection` for the orders and the model, `arxPredictionError` for its quality                                                                                                                                                                                                            |
| PID         | `pid`, `pidStep` and `pidTrack` for the loops (velocity form, tracking the MVs applied); `fopdtFit` for each pair's model, `rga` and `niederlinski` for the pairing, `tunePid` for the rules; `relayStep` and `relayAnalyze` for the relay and the closed-loop experiment; `staticDecoupler` and `mimoPi` for the coupled structures |
| Autotuning  | `minimizeDerivativeFree` (pattern search, explicitly uncertified), or `bayesianMinimize` (Bayesian optimisation, uncertified too); `drawSamples` for the test case's noise, the same for every candidate                                                                                                                             |
| Hybrid      | `arxPredictionError` as the re-learn trigger and the new model's judge                                                                                                                                                                                                                                                               |

## Planned features

Candidates, not commitments:

- plant model evolutions (finite tanks, temperature, disturbances, other pumps);
- tuning the PID loops a PLC runs itself.
- other kind of demo-plants (roll-to-roll, biochem-treatment, HVAC)

## Licence

AIACE Community is licensed under the **[GNU General Public License, version 3 only](COPYING)** (GPL-3.0-only);
[`LICENSE`](LICENSE) lists its projects. Copyright 2026 Cosimo Attanasi. The commercial AIACE has its own licence: see
[www.grypho.it](https://www.grypho.it). The libraries the runnable JAR bundles keep their own licences:
see [`NOTICE`](NOTICE), and [`LICENSE-APACHE`](LICENSE-APACHE) for the Apache License 2.0 that many of them are under.
The name AIACE and its logos are not covered by the GPL: all rights reserved.

## Credits

- **[Leonardo](https://github.com/Lycogrypho/Leonardo)** - every piece of control-theory and numerical mathematics
  AIACE Community runs: identification, the PID's tuning and structures, the optimisers, the noise.
- **SIGMA**, the author's industrial-automation code generator - the model for these libraries, build conventions
  and repository guards.
- The libraries the JAR bundles, each with its licence and notice in [`NOTICE`](NOTICE): the Scala 3 runtime,
  Scala.js, upickle, Laminar, sqlite-jdbc, H2 and plotly.js; ScalaTest for the tests.
- The banner and the logos in [`docs/src/images`](docs/src/images) are the author's; their lettering is Manfred Klein's
  font Sigismundo di Fanti, converted to outlines.
