# Quickstart: the first simulation

In about five minutes you go from a fresh build to a multivariable PID that has learnt a model of the ultrafiltration
pilot, tuned its loops on it, and follows a setpoint step. Every value below comes from a real run of the JAR
(2026-12-25, seed 0, no noise). A run with the same settings repeats it.

See also: [Cheat sheet](cheatsheet.md) - [The plant model](plant-model.md) - [The PID](controller.md).

## 1. Build and launch

You need a **JDK 25** and sbt (the README's [Building from source](../../README.md#building-from-source) lists the
requirements). Then, in AIACE:

```
sbt dist
java -Xmx256m -jar demo/target/aiace.jar
```

```
AIACE-demo - Advanced Industrial Automation Control Engine: serving http://127.0.0.1:8080/, recording into Sqlite aiace.sqlite
```

`-Xmx256m` caps the server's memory; without it the JVM sizes its heap to the machine. The page opens in your
browser. If it does not, open the address yourself.

No Java on the machine that will run it? `sbt distImage` builds a folder with its own runtime: run
`demo/target/image/AIACE-demo/AIACE-demo.exe` instead. An image runs on the operating system that built it (here
Windows). With Docker, `sbt demoImage` builds a container image: `docker load -i demo/target/aiace-demo-image.tar`, then
`docker run --rm -p 127.0.0.1:8080:8080 ghcr.io/lycogrypho/aiace:local`, and open `http://localhost:8080/`. Publish
the port on the host's loopback, as here: the image lets every peer that reaches the port drive the run. Another host
port needs `--public-port` (see the [command line](cheatsheet.md#command-line)).

![The page as it opens](images/pid-page-fresh.png)

A run is waiting, paused, with **no controller**. The modes and the station are greyed out, and the controller panel
says how to bind one.

## 2. Bind the PID

Choose **PID** in the selector beside **Reset...**. Leave **Ts** at 1 and **seed** at 0. Press **Reset...**, then
**Reset** in its dialog; what it keeps of the run so far does not matter yet.

The run restarts at cycle 0 with the PID bound. The controller panel lists its three CVs:

- **FT2** and **FT1**, the two flows it holds at setpoints (0.5 and 4.0 m3/h by default);
- **dP** (PT1 - PT2), the membrane's pressure difference, which it keeps under 1.8 bar.

## 3. Into Process, in Auto, learning

1. Press **Process** in the plant panel. The skid starts in **Start**, with its valves and pump forced to a safe
   circulation and the controller not allowed to act. In **Process** it may act.
2. Press **Auto**: the controller's moves are applied.
3. Press **Learn**.

![Ready to learn](images/pid-page-ready.png)

You might expect the PID to start controlling at once. It cannot tune its loops yet: it knows the variables' names,
units and ranges, but not how the process answers. It learns that by moving the process.

## 4. Run, and watch it learn

Type **100** (cycles per second) beside **Run** and press **Run**. The status in the controller panel tells what Learn
is doing:

| Cycles | Status | What happens |
|---|---|---|
| 0 - 16 | `approaching` | the MVs ramp, at their rate limits, to P1 68.2 %, FCV1 66.7 %, FCV2 85 % |
| 17 - 617 | `exciting - exciting: cycle k of 600` | each MV jumps +-10 % of its range around that point, following its own pseudo-random sequence |
| 618 | `identifying` | the excitation is over; the model is identified, the MVs held at the learning point |
| 619 | `ready, quality 0.001414 - ...` | the model is identified and checked on data it was not fitted on |

The `ready` status goes on with what the PID read off the model:

```
model na 3, nb 3, nk 1; validation error 0.0014143353960745914 of range;
FT2-FCV2 K 0.001258 tau 1.06 s theta 0.110 s; FT1-FCV1 K 0.02011 tau 0.950 s theta 0.161 s;
dP-P1 K 0.01212 tau 2.25 s theta 0.459 s; relative gains 0.862, 0.862, Niederlinski 1.160
```

Each loop's pair is reduced to a gain `K`, a time constant `tau` and a dead time `theta`: that is what its gains are
tuned on. The relative gains and the Niederlinski index check that the pairing (FT2 by FCV2, FT1 by FCV1) stays
stable with every loop closed. A value near 1, and above 0, is what you want.

## 5. Autotuning, by itself

Right after Learn the PID tries to improve its tuning. It runs in the background, on simulations of **its own model**,
never of the process. The events under the chart show it:

```
Controller: autotuning: at most 300 closed-loop simulations of 'tuning-test' on the identified model
Controller: no tuning better than the one in force found (31 evaluations): J 1.416644804656839
```

It takes about a second. J is the score of a fixed test case (setpoint steps, then an offset on FT2's measurement);
lower is better. Here the search found nothing better than the default tuning, SIMC's tight setting, so the default
stays. A tuning found is applied only when it scores better.

## 6. Control, and a setpoint step

Press **Pause**, then **Control**, then **Run**. The loops bring FT2 to its default setpoint, 0.5 m3/h. Then type
**0.6** in FT2's setpoint field and press Enter (or **Apply**).

![A setpoint step under the PID](images/pid-step.svg)

| | Before the step (cycle 822) | 100 cycles after it (cycle 923) |
|---|---|---|
| FT2 | 0.5000 m3/h | 0.6000 m3/h |
| FT1 | 4.000 m3/h | 4.000 m3/h |
| P1 / FCV1 / FCV2 | 69.6 / 63.4 / 85.3 % | 73.1 / 55.3 / 85.7 % |
| PT1 - PT2 | 0.535 bar | 0.649 bar (limit 1.8) |

FT2's loop opens FCV2 at once, and FCV2 is fully open three cycles later. Why does FT2 then take 53 cycles to reach
0.599? FCV2 moves FT2 by only a ninth of what the pump does. So a fourth loop, the pump's valve-position loop, speeds
the pump up slowly until FCV2 can close back towards 85 %, where it keeps room to move both ways. FT2 overshoots to
0.6015 and holds 0.6000 from about the 100th cycle. Meanwhile FT1's loop closes FCV1 as the pump speeds up, and
FT1 stays within 0.004 of 4.000 m3/h: three MVs for two setpoints.

## Where next

- **Overlay / Small multiples** above the chart: every variable in % of its range, or one plot each in its units.
- **structure** in the **Parameters...** drawer: the same step with decoupled loops, one multivariable PI, or one
  loop at a time ([structures](controller.md#structures)).
- **Hybrid** instead of Control: the PID checks its model every 300 cycles and re-learns it when the process has
  drifted. The scenarios (top bar, **Play**, best after a fresh Reset) show it: **hybrid-drift**, a membrane fouling
  four times faster than real, and **valve-wear**, valves that slow down and change capacity.
- **noise % meas.** and **act.**: add measurement and actuator noise, and watch the loops' moves.
- **Manual**: drive the MVs yourself. The PID keeps proposing and takes over without a bump when you press Auto.
- **Record** the run into the database, **Export** it as one JSON document, **Import** it later to continue exactly
  where it was.

Every button, field and parameter is in the [cheat sheet](cheatsheet.md).
