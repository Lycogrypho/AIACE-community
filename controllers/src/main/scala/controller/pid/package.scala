package it.grypho.scala.aiace
package controller

/** The multivariable PID: setpoint loops - each setpoint CV held by one MV -
 *  limit CVs kept within their limits by overrides through min / max selectors, a spare MV driving another MV's
 *  position towards a target, all in the velocity form: every loop's increment taken from the MVs actually applied, so
 *  a Manual / Auto switch, a selector's choice, a saturated actuator, a retune and a change of structure are all
 *  bumpless and nothing winds up.
 *
 *  - `PidKind` / `PidController`: the kind, its parameters and the controller; `PidModel` what it learns.
 *  - `Structures`: how the setpoint loops share their MVs - decentralised, through the static decoupler, one
 *    multivariable PI, or time-shared (`Structure`).
 *  - `Experiments`: Learn by step tests, a relay or Ziegler and Nichols' closed loop (`LearnMethod`), beside the
 *    PRBS experiment of `controller.identify`.
 *  - `PidHybrid` and `PidAutotune`: Hybrid and autotuning on the machinery every kind shares
 *    (`controller.identify`, `controller.tune`).
 *
 *  The PID's mathematics is Leonardo's (`pid`, `pidStep`, `pidTrack`, `fopdtFit`, `tunePid`, `rga`, `niederlinski`,
 *  `relayStep`, `relayAnalyze`, `staticDecoupler`, `mimoPi`); the loops, the selectors, the experiments
 *  and the readings are AIACE's.
 */
package object pid
