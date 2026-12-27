package io.github.engelberg.mister_rogers;

import org.jamesframework.core.problems.Problem;
import org.jamesframework.core.problems.sol.Solution;
import org.jamesframework.core.search.algo.MetropolisSearch;
import org.jamesframework.core.search.neigh.Neighbourhood;

/**
 * Geometric-cooling Simulated Annealing built on top of JAMES's MetropolisSearch.
 * Supports step-budget cooling, runtime-budget cooling, or per-step multiplicative
 * cooling (when neither step nor runtime budget is known in advance).
 */
public class SimulatedAnnealing<SolutionType extends Solution>
        extends MetropolisSearch<SolutionType> {

    private final double maxTemp;
    private final double minTemp;
    private final double ratio;
    private final long maxSteps;
    private final long maxRuntimeMillis;
    private final double coolingRate;
    private double currentTemp;

    public SimulatedAnnealing(String name,
                              Problem<SolutionType> problem,
                              Neighbourhood<? super SolutionType> neighbourhood,
                              double minTemp,
                              double maxTemp,
                              long maxSteps,
                              long maxRuntimeMillis,
                              double coolingRate) {
        super(name, problem, neighbourhood, maxTemp);
        if (minTemp <= 0.0 || maxTemp <= 0.0) {
            throw new IllegalArgumentException("Temperatures must be strictly positive.");
        }
        if (minTemp > maxTemp) {
            throw new IllegalArgumentException("minTemp must be <= maxTemp.");
        }
        this.minTemp = minTemp;
        this.maxTemp = maxTemp;
        this.ratio = minTemp / maxTemp;
        this.maxSteps = maxSteps;
        this.maxRuntimeMillis = maxRuntimeMillis;
        this.coolingRate = coolingRate;
        this.currentTemp = maxTemp;
    }

    @Override
    protected void searchStarted() {
        super.searchStarted();
        this.currentTemp = maxTemp;
        setTemperature(maxTemp);
    }

    @Override
    protected void searchStep() {
        double nextTemp;
        if (coolingRate > 0.0 && coolingRate < 1.0) {
            nextTemp = Math.max(minTemp, currentTemp * coolingRate);
        } else if (maxSteps > 0) {
            double progress = Math.min(1.0, (double) getSteps() / (double) maxSteps);
            nextTemp = maxTemp * Math.pow(ratio, progress);
        } else if (maxRuntimeMillis > 0) {
            long rt = Math.max(0L, getRuntime());
            double progress = Math.min(1.0, (double) rt / (double) maxRuntimeMillis);
            nextTemp = maxTemp * Math.pow(ratio, progress);
        } else {
            nextTemp = Math.max(minTemp, currentTemp * 0.9999);
        }
        currentTemp = nextTemp;
        setTemperature(nextTemp);
        super.searchStep();
    }
}
