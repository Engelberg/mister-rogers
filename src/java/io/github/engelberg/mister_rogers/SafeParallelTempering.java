package io.github.engelberg.mister_rogers;

import org.jamesframework.core.problems.Problem;
import org.jamesframework.core.problems.constraints.validations.Validation;
import org.jamesframework.core.problems.objectives.evaluations.Evaluation;
import org.jamesframework.core.problems.sol.Solution;
import org.jamesframework.core.search.algo.ParallelTempering;
import org.jamesframework.core.search.neigh.Neighbourhood;

/**
 * Subclass of JAMES ParallelTempering that also propagates the 3-argument
 * setCurrentSolution(sol, eval, val) call (used by VNS and PipedLocalSearch)
 * down to every replica.
 */
public class SafeParallelTempering<SolutionType extends Solution>
        extends ParallelTempering<SolutionType> {

    public SafeParallelTempering(Problem<SolutionType> problem,
                                 Neighbourhood<? super SolutionType> neighbourhood,
                                 int numReplicas,
                                 double minTemperature,
                                 double maxTemperature) {
        super(problem, neighbourhood, numReplicas, minTemperature, maxTemperature);
    }

    @Override
    public void setCurrentSolution(SolutionType solution,
                                   Evaluation evaluation,
                                   Validation validation) {
        // Delegate to ParallelTempering's 1-arg override so every replica is seeded
        setCurrentSolution(solution);
    }
}
