# Changelog

One section per release, newest first: what changed for a user of the demonstration or of the libraries.

Versions follow [early-semver](https://www.scala-lang.org/blog/2021/02/16/preventing-version-conflicts-with-versionscheme.html):
within 1.x, a minor or a patch release keeps binary compatibility.

A section's body is published as it stands as that version's GitHub Release, by
[`release.yml`](.github/workflows/release.yml). Write it before tagging, under the heading `## <version>`.

## 1.1.0

- The pump starts again after standing still for a few minutes: the simulation used to refuse every cycle.
- Learn by PRBS moves an MV without a learning point around where it started. It used to drift away from there.
- Learn follows a switch between Manual and Auto: in Auto it starts its experiment, in Manual it records your moves.
- A recording that fails, on a full disk for example, is an event under the chart while the run goes on, and no longer
  refuses a Reset.
- Import refuses a run whose PID model contradicts itself on the sign of a gain.
- When the server could not open its database, the page says so; it used to suggest the option `--db`, which does not help.
- In `aiace-controllers`, `Learner.base` and `Learner.following` give a controller of your own the two corrections of Learn
  above.

## 1.0.1

- The chart no longer covers the first events listed under it: it follows its space on the page, not only the window.
- `aiace-demo` on Maven Central holds the browser page: 1.0.0 was published without it, so a server started from that
  artifact had no page. The `aiace.jar` of the 1.0.0 release is not affected.

## 1.0.0

The first release: a multivariable PID that learns a model of a process it cannot see, a simulated plant to run it
against in the browser, and the Scala 3 libraries both are built from.

**Run it.** Download `aiace.jar` from this release and start it with a Java 25 runtime; the page opens in your browser:

```
java -Xmx256m -jar aiace.jar
```

**The controller.** The PID holds the setpoints, keeps limited variables inside their limits by overrides, and can keep
a spare valve near a chosen position.

- **Learn** moves the process around a safe point and identifies it, by a pseudo-random sequence, step tests, a relay
  or a closed-loop experiment. Then it checks the pairing of the loops and tunes them.
- **Control** runs the tuned loops: one valve each, decoupled, as one multivariable PI, or one at a time. Every switch
  between Manual and Auto, retune or change of structure is bumpless.
- **Hybrid** keeps checking the model while it controls, and learns again when the process has drifted.
- **Autotuning** searches for a better tuning on the identified model, never on the plant.

**The demonstration.** An ultrafiltration pilot skid - a pump, two valves and a membrane that slowly fouls - simulated
from equations in a JSON document, with noise, actuator limits and an alarm.

- The page shows a live P&ID, the chart, the setpoints and every parameter.
- Five scenarios are included, and you can load and keep your own.
- Runs are recorded into SQLite or H2, compared on one chart and downloaded as CSV. The whole state of a run can be
  exported as JSON and imported again.
- The server listens on the machine's loopback address only, unless told otherwise.

**The libraries**, on Maven Central for Scala 3.9 and Java 25, under the group `it.grypho`:

| Artifact | What it holds |
|---|---|
| `aiace-controllers` | the controller contract, the multivariable PID, identification, autotuning, the reader of the controllers' configuration file |
| `aiace-shared` | descriptors, values and the page's protocol, for the JVM and Scala.js |
| `aiace-runtime` | what a small server needs: a clock, HTTP hardening, a job queue, JDBC access |
| `aiace-demo` | the demonstration's server, plant models and simulation |
| `aiace-web` | the browser page, for Scala.js |

`aiace-runtime` and `aiace-demo` also publish their test helpers, under the classifier `tests`: the fakes, the test
rig and the readers of container images. Their public signatures keep the same compatibility within 1.x as the
libraries.

The mathematics is [Leonardo](https://github.com/Lycogrypho/Leonardo) 3.9.1's. Everything here is licensed under the
GNU General Public License, version 3 only.
