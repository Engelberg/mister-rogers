package io.github.engelberg.mister_rogers;

import java.util.function.Consumer;
import org.jamesframework.core.problems.Problem;
import org.jamesframework.core.problems.constraints.validations.Validation;
import org.jamesframework.core.problems.objectives.evaluations.Evaluation;
import org.jamesframework.core.problems.sol.Solution;
import org.jamesframework.core.search.algo.MetropolisSearch;
import org.jamesframework.core.search.algo.ParallelTempering;
import org.jamesframework.core.search.neigh.Neighbourhood;

/**
 * Subclass of JAMES ParallelTempering that:
 * 1. Propagates the 3-argument setCurrentSolution(sol, eval, val) call
 *    (used by VNS and PipedLocalSearch) down to every replica.
 * 2. Optionally wraps each replica's start() call via a Consumer<Runnable>
 *    so thread-local context (e.g. Clojure dynamic bindings and search-thread
 *    markers) is installed once per replica batch instead of per evaluation.
 */
public class SafeParallelTempering<SolutionType extends Solution>
        extends ParallelTempering<SolutionType> {

    public SafeParallelTempering(String name,
                                 Problem<SolutionType> problem,
                                 Neighbourhood<? super SolutionType> neighbourhood,
                                 int numReplicas,
                                 double minTemperature,
                                 double maxTemperature,
                                 Consumer<Runnable> replicaWrapper) {
        super(name, problem, neighbourhood, numReplicas, minTemperature, maxTemperature,
              (p, n, t) -> replicaWrapper == null
                  ? new MetropolisSearch<>(p, n, t)
                  : new MetropolisSearch<SolutionType>(p, n, t) {
                      @Override
                      public void start() {
                          replicaWrapper.accept(super::start);
                      }
                  });
    }

    public SafeParallelTempering(Problem<SolutionType> problem,
                                 Neighbourhood<? super SolutionType> neighbourhood,
                                 int numReplicas,
                                 double minTemperature,
                                 double maxTemperature) {
        this("ParallelTempering", problem, neighbourhood, numReplicas, minTemperature, maxTemperature, null);
    }

    @Override
    public void setCurrentSolution(SolutionType solution,
                                   Evaluation evaluation,
                                   Validation validation) {
        // Delegate to ParallelTempering's 1-arg override so every replica is seeded
        setCurrentSolution(solution);
    }
}
