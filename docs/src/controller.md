# The multivariable PID: the loops a plant would run

AIACE's controller holds the pilot's two flows at their setpoints and its membrane under a pressure limit with
**PID loops**, as a plant would run them. It learns a model of the process, pairs and tunes its loops on that model,
tunes them again by simulation, and re-learns when the process drifts. The mathematics is
[Leonardo](https://github.com/Lycogrypho/Leonardo)'s (`pid`, `fopdtFit`, `tunePid`, `rga`, `niederlinski`,
`relayStep`, `relayAnalyze`, `staticDecoupler`, `mimoPi`).

See also: [Quickstart](getting-started.md) - [Cheat sheet](cheatsheet.md) - [The plant model](plant-model.md) -
[Writing a scenario](scenarios.md).

## What it sees

The controller sees the variables' names, units and ranges, and each cycle their values. It never sees the plant
model's equations: its packages may not even import them, and the build's guards check that. What it controls is
configured by the application, as **controlled variables** (CVs), each a combination of PVs:

| CV | Made of | Unit | Range | Kind | Default |
|---|---|---|---|---|---|
| `FT2` | FT2 | m3/h | 0 .. 2 | setpoint | 0.5 |
| `FT1` | FT1 | m3/h | 0 .. 8 | setpoint | 4.0 |
| `dP` | PT1 - PT2 | bar | 0 .. 4 | upper limit | 1.8 |

A CV takes one of four kinds: a **setpoint**, an **upper** or a **lower limit**, or **within**, a band kept between
two limits. A band's limits travel as `<cv>.lower` and `<cv>.upper` wherever a setpoint's name travels: the
Setpoints panel (two fields), a scenario's `sp`, a recorded run's SP columns, the chart (two dashed lines). The PID
holds a band with two override loops, one per limit. [`uf-test`](plant-model.md), the
pilot's plant model, ships no band.

## One cycle

![One cycle of the loop](images/loop.svg)

The plant model integrates over `Ts` and returns its true PVs. The link adds the noise and the offsets. The
controller steps on the transmitted PVs, the setpoints and the MVs **actually applied**, which are the operator's in
Manual. Because every loop starts each cycle from the MVs applied, pressing Auto after Manual, or Control after Learn,
never kicks the process. The controller's proposal goes through the station, then the actuators ramp to it at their
rate limits. The PID already keeps every move within its MV's rate.

## The loops

| Loop | Measures | Moves | How |
|---|---|---|---|
| FT2 | FT2 | FCV2 | PI, tuned on the pair's model |
| FT1 | FT1 | FCV1 | PI, tuned on the pair's model |
| dP override | PT1 - PT2 | P1 | takes the pump through a min selector when dP reaches its limit |
| FCV2's position | FCV2 | P1 | an integral action bringing FCV2 back to 85 %, so it keeps room both ways |

The pairing is measured, not assumed. On the model Learn identifies, FT2 from FCV2 and FT1 from FCV1 have a relative
gain of 0.862 and a Niederlinski index of 1.160: the pairing stays stable with every loop closed. A pairing with a
negative relative gain or Niederlinski index is refused (`pairing-refused`).

FCV2 alone moves FT2 by a ninth of what the pump does, so it cannot carry a setpoint step by itself. On a step it
saturates, and the pump's valve-position loop shifts the load until FCV2 is back near 85 %. On the
[Quickstart](getting-started.md)'s step from 0.5 to 0.6 m3/h, FT2 reaches 0.599 after 53 cycles and holds 0.6000 by
the 100th.

### Structures

The **`structure`** parameter couples the setpoint loops in four ways. The override and the valve-position loop act
the same in every one.

| Structure | What it does |
|---|---|
| decentralised (default) | the loops of the table above, each on its own valve |
| decoupled | Leonardo's static decoupler of the steady gains sits between the loops and their valves, so each loop sees its own pair alone |
| mimo-pi | one multivariable PI on FT2 and FT1 replaces the two loops (Davison's, or Penttinen and Koivo's), tuned by `mimo_epsilon` and `mimo_delta` |
| time-shared | one loop at a time for `shift_cycles` cycles, the other valves held; FCV2's position takes its turn too |

In time-shared, the turn goes to the loop with the largest error as a fraction of its range. The loop just served
waits, unless it alone is still outside `shift_tolerance`. Each structure is bumpless to switch to. On the
Quickstart's step the decoupled and multivariable structures settle as the decentralised one does; time-shared only
holds FT2 within about 0.01 m3/h, since a loop off its turn drifts with the others' moves.

The decoupled and multivariable structures need the steady gains. Without a model, or after a relay alone, they are
refused ("needs a model: Learn with prbs or steps"). In both, a loop whose MV is in manual moves no other MV: its
error, which the operator's MV cannot close, would otherwise drive the other valves to their limits.

### Tuning

From the model's step responses the PID reads each pair's first-order-plus-dead-time model (gain, time constant,
dead time) and the steady gains. uf-test answers within about a second, faster than a two-point reading resolves, so
such a response is read off its first sample instead. The `tuning_rule` then sets each loop's gains:

| Rule | Gives | Needs |
|---|---|---|
| `simc` (default) | Skogestad's PI | the pair's FOPDT |
| `imc` | the IMC PID | the pair's FOPDT |
| `zn-reaction` | Ziegler and Nichols' reaction-curve PID | an FOPDT whose dead time is 0.1 .. 1 of its time constant (uf-test's is not) |
| `zn-ultimate`, `tyreus-luyben` | Ziegler and Nichols' or Tyreus and Luyben's PID | each loop's ultimate point, from a relay or closed-loop Learn |
| `manual` | the gains you set (`kp_`, `ti_`, `td_` + loop) | nothing: the only way to control without a model |

The model's dead time is taken plus half a sample, the usual correction for a sampled controller. A closed-loop time
`tau_c_<cv>` of 0, the default, is that corrected dead time: SIMC's tight tuning. With `derivative` off, a rule gives
its PI part alone. On uf-test the ultimate-point rules need it off: their derivative cycles at the valves' rate.

Every loop runs in the **velocity form**: each cycle its increment is added to the MV actually applied. So a switch
from Manual, a change of structure, an actuator at its limit and a retune are all bumpless, and nothing winds up. A
loop whose MV is saturated (`loop-saturated`) leaves the limit the cycle its setpoint becomes reachable. An override's
limit enters through the integral alone, so a moved limit is approached, not kicked. `override-active` and
`override-released` mark when the override takes the pump and when dP is back inside the limit by 1 % of its range.

## Modes

![Learn, Control, Hybrid](images/modes.svg)

The mode (Off, Learn, Control, Hybrid) and the station (Auto, Manual) are separate switches. **Off** holds the MVs
applied and learns or adapts nothing; the model is kept, and leaving Off starts from the MVs applied. Two
**permissions**, the PLC's in a plant, bound what the controller does by itself: **adaptation** (Hybrid's re-learning
and autotuning by itself) and **excitation** (Learn's and re-learning's experiments; without it they wait). Both are
allowed at start.

### Learn

Learn moves the process to find out how it answers. The default method, `prbs`, works in Auto:

1. The MVs ramp to the **learning point**: P1 68.2 %, FCV1 66.7 %, FCV2 85 %.
2. Each MV jumps by +-10 % of its range around that point, following its own pseudo-random binary sequence: each
   bit held 4 cycles, 600 cycles in all.
3. If PT1 - PT2 crosses the **learning limit** (1.5 bar, below the controller's 1.8 and the membrane's 2.0), the
   excitation pauses and the MVs return to the learning point until it falls back.
4. An ARX model is identified: the orders chosen by BIC (`na`, `nb` 1 .. 3, delay `nk` 1 .. 2) on the first 70 % of
   the records, validated on the last 30 %.

The model's **quality** is the worst CV's one-step prediction error on the validation records, as a fraction of its
range. The status shows it, with each pair's FOPDT and the pairing check. If the records cannot carry a model, Learn
says so and refuses. In Manual, Learn records the operator's moves instead: moving
the station to Auto starts the experiment from step 1, and moving it to Manual goes on recording.

`learn_method` offers three more methods, each in Auto and within the learning limit:

| Method | What it does | Gives |
|---|---|---|
| `steps` | moves one MV at a time by `learn_amplitude`, up and down, each step held until the CVs settle | the same ARX model, from the step records |
| `relay` | Astrom and Hagglund's relay on each loop in turn, the other MVs held; Leonardo reads the ultimate gain and period off the last three cycles, for the amplitude the valve actually delivered | an ultimate point per loop, no model |
| `zn-closed-loop` | closes each loop on a proportional gain, raised by `zn_factor` every `zn_hold` cycles until the CV oscillates without decaying | an ultimate point per loop, no model |

The last two tune with `zn-ultimate` or `tyreus-luyben`, and leave the pump's valve-position loop idle, since it needs
the steady gains. On 1/(s+1)^3 both read the ultimate gain within 10 % of its true value, 8.

### Control

Each cycle every loop steps on its CV and setpoint, the structure couples them, and the overrides take the pump
through their selectors. Every MV stays within its range and rate. Without a model, Control refuses to act unless the
tuning rule is `manual`.

### Hybrid

Hybrid is Control with a check. Every `hybrid_window` cycles (300) the model's one-step error over the window is
compared with 1.1 times the model's own validation error, and never less than 0.3 % of range (`hybrid_floor`). Past
that threshold the PID **re-learns** for 120 cycles around the valves it held, by the PRBS (+-5 %), or by step tests
when its model came from them. It keeps the new model only if that model predicts the re-learning's records better
(`model-swapped`, `model-kept`). The loops are then tuned again on it and start from the valves applied, without a
bump.

Decoupled and mimo-pi invert the steady gains, so for them a candidate must also keep the significant gains of FT2 and
FT1 from their valves within a factor 1.5 of the model in force's, with their signs. A short re-learning under noise
can read gains three times off, signs included. A kept model is measured again: its error on the re-learning's
records, when larger, becomes the threshold's reference, so the next window does not re-learn on the same evidence.
After a relay or closed-loop Learn there is no model to check, so Hybrid controls on the ultimate points and says so.

## Autotuning

At the end of Learn (or on **Autotune**, or after a Hybrid swap if asked), the PID searches its own tuning. Each
candidate is scored by a **closed-loop simulation on the identified model**, never on the process, through the
`tuning-test` case: setpoint steps, then an offset on FT2's measurement, with the run's noise and one seed for every
candidate. The score `J` sums tracking (in units of the step), move effort, excess over the limit, overshoot and
settling time (in units of 50 cycles), each with its weight; lower is better.

| Structure | What the search varies |
|---|---|
| decentralised, decoupled | each loop's closed-loop time `tau_c_<cv>` |
| time-shared | the closed-loop times and `shift_cycles` |
| mimo-pi | `mimo_epsilon` and `mimo_delta` |

The closed-loop times are searched with the `simc` or `imc` rule only; another rule is refused. Each is searched from
its loop's dead time plus half a sample upwards. A faster loop may score better on the model, but Learn's excitation
says little about the process near the sample rate, and on the plant model such a loop cycles every other sample at
the valves' rate limit. The search runs in the background while the tuning in force keeps controlling. Its result is
applied only if it scores better, and is called the **best found**, never optimal. On the Quickstart, after Learn, no
tuning scored better than the default (J 1.417, 31 evaluations), so the default stays. Autotuning starts by itself
only while adaptation is allowed; the Autotune button runs regardless.

**The performance monitor** watches the loop against what its tuning promised: the score the tuning in force got at
the last autotuning. Over each window of 500 cycles it scores the loop as it ran, with the same score and weights.
When a window scores more than 50 % worse than the promise, it reports `performance-degraded`; autotuning then starts
by itself if adaptation is allowed, and is only advised otherwise. A window is not judged when, in any of its cycles:

- the station or an MV is in Manual;
- the mode is not Control or Hybrid, or the controller is learning or has no model;
- the tuning in force is no longer the one autotuning scored;
- a CV is at or past its limit;
- an MV sits at a range bound while a setpoint CV is off its setpoint by more than 2 % of its range.

Without an autotuning since the model was learnt, there is no promise and nothing to judge.

What autotuning searches, and the manual gains, are the **tuned** parameters. Every other parameter is
**engineered**: set by the configuration alone.

## Manual

In Manual the operator moves the MVs (the fields in the plant panel). The loops keep running on the applied values
and show their proposal, dotted on the chart. Back in Auto they continue from where the operator left the process.

**One MV in manual** (the **M** beside it in the plant panel): in Auto that MV takes the operator's value while the
controller drives the others. The loops on it track it and keep proposing; the loops on other MVs carry on. Back in
Auto the MV is the controller's again, without a bump. Learn refuses to start while an MV is in manual, since an
experiment without it would identify nothing about it. Hybrid controls without re-learning.

## When something fails

The PID declines rather than guesses. Each failure holds the MVs or refuses, with the reason in the status and an
event:

| Failure | What the PID does | Event |
|---|---|---|
| the rule cannot tune a loop (no FOPDT, no ultimate point, `manual` with a gain of 0) | holds the MVs, the reason in the status | `tuning-refused` |
| the pairing is unstable on the model | refuses the pairing | `pairing-refused` |
| a loop's output is not a finite number (a setpoint or an applied MV missing) | holds every MV | `loop-failed` |
| an MV at a range limit | keeps the loop at the limit, without winding up | `loop-saturated` |
| Control or Hybrid without a model, tuning not `manual` | refuses to act, saying why in the status | - |

## Parameters

In the page's **Parameters...** drawer, after the plant model's. A value outside its range is refused with the reason.

| Parameter | Default | Range | Meaning |
|---|---|---|---|
| `structure` | decentralised | decentralised, decoupled, mimo-pi, time-shared | how the setpoint loops are coupled ([structures](#structures)); decoupled and mimo-pi need a model (a `prbs` or `steps` Learn) |
| `mimo_method` | davison | davison, penttinen-koivo | mimo-pi: Kp from the steady gains' inverse (Davison) or the first Markov parameter's (Penttinen and Koivo); Ki from the steady gains' inverse |
| `mimo_epsilon`, `mimo_delta` | 0.2, 0.3 | 0.0001 .. 10, 0 .. 10 | mimo-pi: the integral factor per cycle and the proportional factor |
| `shift_cycles`, `shift_tolerance` | 20, 0.005 | 1 .. 100000 cycles, 0 .. 1 | time-shared: a turn's cycles; the error, fraction of range, a loop is within when served |
| `tuning_rule` | simc | simc, imc, zn-reaction, zn-ultimate, tyreus-luyben, manual | how each loop is tuned ([tuning](#tuning)) |
| `ts` | the run's Ts | 0.001 .. 3600 s | sample time; set by Reset |
| `derivative_n` | 10 | 1 .. 100 | the derivative's filter, Td / N |
| `derivative` | on | on, off | off: a rule's PI part alone |
| `setpoint_weight` | 1 | 0 .. 1 | the setpoint's weight on the proportional term; an override's limit always enters through the integral alone |
| `tau_c_FT2`, `_FT1`, `_dP` | 0 | 0 .. 1e5 s | SIMC's closed-loop time constant / IMC's filter per loop; 0 for the loop's dead time plus half a sample |
| `kp_`, `ti_`, `td_` + loop | 0 | -1e6 .. 1e6 / 0 .. 1e6 s | `manual` tuning: gain (MV per CV, negative when more MV lowers the CV), integral time (0: none), derivative time |
| `vp_time_FCV2` | 30 | 1 .. 1e6 s | how fast the pump brings FCV2 back to 85 % |
| `learn_method` | prbs | prbs, steps, relay, zn-closed-loop | Learn's method ([Learn](#learn)); steps, relay and zn-closed-loop need Auto |
| `learn_amplitude` | 10 | 0.5 .. 50 % | Learn: the PRBS's amplitude, % of each MV's range; also the steps' and the relay's |
| `learn_bit` | 4 | 1 .. 100 cycles | Learn: cycles per PRBS bit |
| `learn_cycles` | 600 | 31 .. 100000 | Learn: cycles recorded; in a relay or closed-loop experiment, each loop's most cycles. By prbs at most 10181 here: identification takes at most 10182 records of 3 CVs and 3 MVs, so a longer Learn is refused when set |
| `learn_hysteresis` | 0.025 | 0 .. 0.5 | Learn: fraction of range under a learning limit before excitation resumes |
| `relay_hysteresis` | 0.005 | 0.0001 .. 0.2 | the relay's half-band, and the least move the steps and experiments read, fraction of the CV's range |
| `step_hold` | 60 | 10 .. 100000 cycles | the most cycles a step test is held, settled or not; at most 847 here, so the 12 steps' records stay identifiable |
| `zn_factor`, `zn_hold` | 1.15, 30 | 1.01 .. 2, 8 .. 100000 cycles | the closed-loop experiment: the gain's factor at each raise, the cycles at each gain |
| `hybrid_window` | 300 | 30 .. 100000 cycles | Hybrid: control cycles between checks |
| `hybrid_ratio` | 1.1 | 1 .. 100 | Hybrid: re-learn when the one-step error passes this multiple of the model's validation error |
| `hybrid_floor` | 0.003 | 0 .. 1 | Hybrid: the least re-learn threshold, fraction of range; a run without noise has no other |
| `hybrid_threshold` | 0.05 | 1e-6 .. 1 | Hybrid: the absolute threshold, for a model of unknown quality |
| `hybrid_amplitude` | 5 | 0.5 .. 50 % | Hybrid: re-learning excitation around the held MVs |
| `hybrid_cycles` | 120 | 31 .. 100000 | Hybrid: re-learning cycles; at most 10181 here, as `learn_cycles` |
| `autotune_evaluations` | 300 | 1 .. 100000 | autotuning: closed-loop simulations the search may run |
| `autotune_after_learn` / `_after_swap` | true / false | true, false | autotuning by itself after Learn / after Hybrid swaps the model |
| `score_tracking`, `_move`, `_constraint`, `_overshoot`, `_settling` | 1, 0.1, 100, 0.5, 0.5 | 0 .. 1e6 | autotuning score's weights |
