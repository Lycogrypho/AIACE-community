# Writing a scenario

A scenario is a timed script of what you could do by hand on the page - phase, station, mode, setpoints, operator MVs,
parameters - plus offsets on the measurements. It makes a run repeatable. AIACE ships five (listed in the
[cheat sheet](cheatsheet.md#shipped-scenarios)); this page shows how to write your own and play it with
**Load scenario...** in the top bar.

See also: [Quickstart](getting-started.md) - [Cheat sheet](cheatsheet.md) - [The plant model](plant-model.md) -
[The controller](controller.md).

## A first scenario

Save this as `step-test.json`:

```json
{
  "format": 1,
  "name": "step-test",
  "description": "Learn if needed, then one FT2 step in Control",
  "events": [
    { "at": 0,   "phase": "Process" },
    { "at": 0,   "station": "Auto" },
    { "at": 0,   "mode": "Learn", "unless": "model" },
    { "at": 700, "mode": "Control" },
    { "at": 800, "sp": { "FT2": 0.6 } },
    { "at": 1100, "stop": true }
  ]
}
```

Then, on the page: bind a controller (**PID**, then **Reset...**), press **Load scenario...** and choose the file. The
scenario starts at the next cycle and is named beside **Play** until it ends; press **Run**. At cycle 1100 of the
scenario the run pauses.

## The document

| Key | Required | Meaning |
|---|---|---|
| `format` | yes | `1`, the one format this version reads |
| `name` | yes | the name shown beside Play and in the event log |
| `description` | no | one line |
| `events` | yes | the events, in order of `at` |

Any other key refuses the document. An event is an object with `at` - the cycle it is applied before, counted from
the cycle the scenario starts at, a whole number from 0 to 100 000 000 - and **exactly one** kind. Several events may
share a cycle; they are applied in the order written. A scenario holds at most 10 000 events, and a file at most 1 MiB.

## Event kinds

| Kind | Value | Example | Like on the page |
|---|---|---|---|
| `phase` | a phase of the plant model | `{ "at": 0, "phase": "Process" }` | **Start** / **Process** |
| `station` | `Auto` or `Manual` | `{ "at": 900, "station": "Manual" }` | **Auto** / **Manual** |
| `mode` | `Off`, `Learn`, `Control` or `Hybrid` | `{ "at": 700, "mode": "Hybrid" }` | **Off** / **Learn** / **Control** / **Hybrid** |
| `sp` | CV names and setpoints, in each CV's range | `{ "at": 800, "sp": { "FT2": 0.6, "FT1": 4.0 } }` | the setpoint fields and **Apply** |
| `mv` | MV names and operator values, in each MV's range | `{ "at": 900, "mv": { "FCV2": 80 } }` | the Manual fields |
| `offset` | PV names and an offset added to the measurement | `{ "at": 300, "offset": { "FT2": -0.05 } }` | none: a scripted sensor fault |
| `parameter` | `plant.<name>` / `controller.<name>` and values | `{ "at": 30, "parameter": { "plant.accel": 4, "controller.hybrid_window": 200 } }` | the parameter panels |
| `stop` | `true` | `{ "at": 1500, "stop": true }` | **Pause**, and the scenario ends |

A parameter's value has its kind's form: a number for a real, a whole number for an integer, `true` / `false` for a
flag, a string for a choice (`"controller.structure": "decoupled"`). The names and ranges are those of the
[cheat sheet](cheatsheet.md); `sp` names the controller's CVs, so a scenario with setpoints needs a controller bound.

## Learning only when needed: `"unless": "model"`

An event with `"unless": "model"` is applied only while the controller has no identified model; otherwise it is
skipped, and the event log says so (`scenario-skipped`). The shipped scenarios guard their opening Learn this way, so
a scenario played after another - or after a **Reset...** that kept the identified model - goes on with the model in
force instead of learning again. `model` is the only guard, and a `stop` takes none.

## Chaining scenarios

There is no `next`: a scenario does not start another. To chain two, play the second after the first has stopped -
its cycles count from the cycle it starts at, and with its Learn guarded it uses the model the first identified.
Playing a scenario while another is playing replaces it (`scenario-ended ... replaced by ...`).

## When a scenario is refused

The document is checked whole against the run before anything is applied: an unknown key, kind or name, a value out
of range, events out of order, an `at` that is not a cycle. The reasons, events counted from 1, are shown in red under
the chart - for instance `event 5: no sp named XX`. While it plays, an event the run cannot take at that moment - a
station change during Start, which holds Manual - is recorded as `refused` and the scenario goes on: a live action may
have changed what the script assumed.

## Keeping a scenario: the library

Tick **save to library** beside **Load scenario...** before choosing the file: once the scenario is checked and
playing, it is also saved into the server's scenario library, under the file's name - `step-test.json` becomes
`step-test` (letters, digits, `-` and `_`; any other character becomes `-`; at most 64; never a device name of
Windows - `con`, `prn`, `aux`, `nul`, `com0`-`com9`, `lpt0`-`lpt9`, in any case). A scenario saved again under the
same name replaces it whole: a scenario being read meanwhile is the old one or the new, never part of either. Unticked, a loaded scenario lasts for the run; to play it again, load it again.

The library is the `scenarios/` directory beside the database file (`aiace.sqlite` in the working directory by
default, or the file given with `--db-file`), one `<name>.json` per scenario; a file copied there by hand is listed
too. Its scenarios follow the shipped ones in the `scenario...` list, as `<name> (library)`, so a library scenario
never shadows a shipped one of the same name. Each is checked against the run - again whenever its file (its
modification time or size) or the run's plant model, CVs or controller parameters change: one that no longer fits -
written for another controller's CVs, say - is listed greyed, its reasons in its tooltip, and cannot be played. A file
over 1 MiB, the upload's cap, does not fit either. With a library scenario chosen, **Delete** removes it from the library after asking for confirmation. Saves
and deletions are in the event log as `scenario-library`.
