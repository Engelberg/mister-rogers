package io.github.engelberg.mister_rogers;

import java.util.List;
import java.util.concurrent.TimeUnit;
import org.jamesframework.core.factory.LocalSearchFactory;
import org.jamesframework.core.problems.Problem;
import org.jamesframework.core.problems.constraints.validations.Validation;
import org.jamesframework.core.problems.objectives.evaluations.Evaluation;
import org.jamesframework.core.problems.sol.Solution;
import org.jamesframework.core.search.LocalSearch;
import org.jamesframework.core.search.algo.vns.VariableNeighbourhoodSearch;
import org.jamesframework.core.search.neigh.Move;
import org.jamesframework.core.search.neigh.Neighbourhood;
import org.jamesframework.core.search.status.SearchStatus;

/**
 * Subclass of JAMES VariableNeighbourhoodSearch that fixes:
 * 1. A valid local-search result always outranks an invalid incumbent.
 * 2. Validates the shaken move before evaluating or applying it; invalid shakes
 *    are rejected immediately without calling the objective or launching a child search.
 * 3. Compares evaluations directly rather than subtracting (avoiding overflow / precision loss).
 */
public class SafeVariableNeighbourhoodSearch<SolutionType extends Solution>
        extends VariableNeighbourhoodSearch<SolutionType> {

    private int s = 0;

    public SafeVariableNeighbourhoodSearch(
            String name,
            Problem<SolutionType> problem,
            List<? extends Neighbourhood<? super SolutionType>> shakingNeighbourhoods,
            LocalSearchFactory<SolutionType> localSearchFactory) {
        super(name, problem, shakingNeighbourhoods, localSearchFactory);
    }

    @Override
    protected void searchStarted() {
        super.searchStarted();
        this.s = 0;
    }

    private boolean isBetter(Evaluation a, Evaluation b) {
        return getProblem().isMinimizing()
                ? a.getValue() < b.getValue()
                : a.getValue() > b.getValue();
    }

    @Override
    protected void searchStep() {
        List<? extends Neighbourhood<? super SolutionType>> neighs = getNeighbourhoods();
        if (s >= neighs.size()) {
            s = 0;
        }

        SolutionType shaken = Solution.checkedCopy(getCurrentSolution());
        Move<? super SolutionType> move = neighs.get(s).getRandomMove(shaken, getRandom());

        Evaluation shakenEval = getCurrentSolutionEvaluation();
        Validation shakenVal = getCurrentSolutionValidation();
        if (move != null) {
            shakenVal = validate(move);
            if (shakenVal == null || !shakenVal.passed()) {
                // Reject invalid shake without evaluating it or launching a child search
                incNumRejectedMoves(1);
                s++;
                return;
            }
            shakenEval = evaluate(move);
            move.apply(shaken);
        }

        LocalSearch<SolutionType> localSearch = getLocalSearchFactory().create(getProblem());
        if (localSearch == null) {
            stop();
            return;
        }
        if (shakenVal != null && shakenVal.passed()) {
            localSearch.setCurrentSolution(shaken, shakenEval, shakenVal);
        } else {
            localSearch.setCurrentSolution(shaken);
        }
        localSearch.addStopCriterion(search -> getStatus() == SearchStatus.TERMINATING);
        localSearch.setStopCriterionCheckPeriod(15, TimeUnit.MILLISECONDS);
        try {
            localSearch.start();
        } finally {
            try {
                localSearch.dispose();
            } catch (Exception ignored) {
            }
        }

        SolutionType localBest = localSearch.getBestSolution();
        Evaluation localBestEval = localSearch.getBestSolutionEvaluation();
        Validation localBestVal = localSearch.getBestSolutionValidation();

        Validation curVal = getCurrentSolutionValidation();
        boolean curValid = curVal != null && curVal.passed();

        if (localBest != null
                && localBestVal != null
                && localBestVal.passed()
                && (!curValid || isBetter(localBestEval, getCurrentSolutionEvaluation()))) {
            incNumAcceptedMoves(1);
            updateCurrentAndBestSolution(localBest, localBestEval, localBestVal);
            s = 0;
        } else {
            incNumRejectedMoves(1);
            s++;
        }
    }
}
