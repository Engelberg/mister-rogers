package io.github.engelberg.mister_rogers;

import org.jamesframework.core.problems.Problem;
import org.jamesframework.core.problems.sol.Solution;
import org.jamesframework.core.search.algo.MetropolisSearch;
import org.jamesframework.core.search.neigh.Neighbourhood;

/**
 * Geometric-cooling Simulated Annealing built on top of JAMES's MetropolisSearch.
 * Interpolates in log-space (preventing underflow on wide ranges like 1e-200..1e200)
 * and uses maxTemp on the first proposal before applying explicit cooling multipliers.
 */
public class SimulatedAnnealing<SolutionType extends Solution>
        extends MetropolisSearch<SolutionType> {

    private final double maxTemp;
    private final double minTemp;
    private final double logMax;
    private final double logMin;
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
        if (!Double.isFinite(minTemp) || !Double.isFinite(maxTemp)
                || minTemp <= 0.0 || maxTemp <= 0.0) {
            throw new IllegalArgumentException("Temperatures must be finite and strictly positive.");
        }
        if (minTemp > maxTemp) {
            throw new IllegalArgumentException("minTemp must be <= maxTemp.");
        }
        if (Double.isNaN(coolingRate) || (coolingRate != 0.0 && (coolingRate <= 0.0 || coolingRate >= 1.0))) {
            throw new IllegalArgumentException("coolingRate must be 0 (unused) or in (0, 1).");
        }
        this.minTemp = minTemp;
        this.maxTemp = maxTemp;
        this.logMax = Math.log(maxTemp);
        this.logMin = Math.log(minTemp);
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

    private double interpolateTemp(double progress) {
        if (progress <= 0.0) return maxTemp;
        if (progress >= 1.0) return minTemp;
        double t = Math.exp(logMax + progress * (logMin - logMax));
        if (!Double.isFinite(t) || t <= 0.0) {
            return minTemp;
        }
        return Math.max(minTemp, Math.min(maxTemp, t));
    }

    @Override
    protected void searchStep() {
        if (coolingRate > 0.0) {
            // Use currentTemp (starts at maxTemp on step 0), then cool for next step
            setTemperature(currentTemp);
            super.searchStep();
            currentTemp = Math.max(minTemp, currentTemp * coolingRate);
        } else if (maxSteps > 0) {
            double progress = (maxSteps == 1)
                    ? 0.0
                    : Math.min(1.0, (double) getSteps() / (double) (maxSteps - 1));
            currentTemp = interpolateTemp(progress);
            setTemperature(currentTemp);
            super.searchStep();
        } else if (maxRuntimeMillis > 0) {
            long rt = Math.max(0L, getRuntime());
            double progress = Math.min(1.0, (double) rt / (double) maxRuntimeMillis);
            currentTemp = interpolateTemp(progress);
            setTemperature(currentTemp);
            super.searchStep();
        } else {
            setTemperature(currentTemp);
            super.searchStep();
            currentTemp = Math.max(minTemp, currentTemp * 0.9999);
        }
    }
}
