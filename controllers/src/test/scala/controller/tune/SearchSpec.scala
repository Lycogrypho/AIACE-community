package it.grypho.scala.aiace
package controller
package tune

import org.scalatest.flatspec.AnyFlatSpec

import java.util.concurrent.atomic.AtomicInteger

class SearchSpec extends AnyFlatSpec:

  private val vars = Vector(Variable("a", -2, 2, integer = false), Variable("b", -2, 2, integer = false))

  "The search" should "find a quadratic's minimum within its budget" in {
    val found = Search.run(vars, Vector(1.5, -1.5), x => x.map(v => (v - 0.25) * (v - 0.25)).sum, 400)
    val near  = found.exists((x, value, _, _) => x.forall(v => math.abs(v - 0.25) < 0.01) && value < 1e-3)
    assert(near, found)
  }

  it should "stop at the next evaluation once its thread is interrupted, not run out its budget (AIACE F_0135)" in {
    val calls = AtomicInteger(0)
    val f: Vector[Double] => Double = x =>
      if calls.incrementAndGet() == 3 then Thread.currentThread.interrupt()
      x.map(v => (v - 0.25) * (v - 0.25)).sum
    intercept[InterruptedException](Search.run(vars, Vector(1.5, -1.5), f, 400))
    val cleared = !Thread.interrupted()
    assert(cleared, "the interruption is consumed by the exception")
    assert(calls.get <= 3, calls.get)
  }

  "Bayesian optimisation" should "come near a quadratic's minimum in its whole budget, the same for a seed (AIACE F_0191)" in {
    def run(seed: Long) = Search.run(vars, Vector(1.5, -1.5), x => x.map(v => (v - 0.25) * (v - 0.25)).sum, 30, SearchMethod.Bayesian, seed)
    val found = run(3L)
    val near  = found.exists((x, value, evaluations, converged) => value < 0.01 && evaluations == 30 && !converged)
    assert(near, found)
    assert(found == run(3L))
  }

  it should "stop at the next evaluation once its thread is interrupted" in {
    val calls = AtomicInteger(0)
    val f: Vector[Double] => Double = x =>
      if calls.incrementAndGet() == 3 then Thread.currentThread.interrupt()
      x.map(v => (v - 0.25) * (v - 0.25)).sum
    intercept[InterruptedException](Search.run(vars, Vector(1.5, -1.5), f, 30, SearchMethod.Bayesian))
    val cleared = !Thread.interrupted()
    assert(cleared && calls.get <= 3, calls.get)
  }
