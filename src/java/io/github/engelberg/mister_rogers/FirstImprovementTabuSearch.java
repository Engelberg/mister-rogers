package io.github.engelberg.mister_rogers;

import java.util.List;
import org.jamesframework.core.problems.Problem;
import org.jamesframework.core.problems.constraints.validations.Validation;
import org.jamesframework.core.problems.objectives.evaluations.Evaluation;
import org.jamesframework.core.problems.sol.Solution;
import org.jamesframework.core.search.algo.tabu.TabuMemory;
import org.jamesframework.core.search.algo.tabu.TabuSearch;
import org.jamesframework.core.search.neigh.Move;
import org.jamesframework.core.search.neigh.Neighbourhood;

/**
 * First-improvement variant of JAMES's TabuSearch.
 * Scans the neighbourhood and immediately accepts the first valid admissible
 * move (non-tabu, or satisfying the aspiration criterion) that improves the
 * current solution; if no improving move exists, falls back to the best
 * admissible move in the neighbourhood so the search can still escape local optima.
 */
public class FirstImprovementTabuSearch<SolutionType extends Solution>
        extends TabuSearch<SolutionType> {

    public FirstImprovementTabuSearch(String name,
                                      Problem<SolutionType> problem,
                                      Neighbourhood<? super SolutionType> neighbourhood,
                                      TabuMemory<SolutionType> tabuMemory) {
        super(name, problem, neighbourhood, tabuMemory);
    }

    private boolean isAdmissible(Move<? super SolutionType> move,
                                 Evaluation eval,
                                 Validation val) {
        if (!val.passed()) {
            return false;
        }
        TabuMemory<SolutionType> mem = getTabuMemory();
        if (mem == null || !mem.isTabu(move, getCurrentSolution())) {
            return true;
        }
        // Aspiration criterion: accept a tabu move if it beats the global best
        Evaluation bestEval = getBestSolutionEvaluation();
        return bestEval == null || computeDelta(eval, bestEval) > 0.0;
    }

    @Override
    protected void searchStep() {
        List<? extends Move<? super SolutionType>> moves =
                getNeighbourhood().getAllMoves(getCurrentSolution());
        if (moves == null || moves.isEmpty()) {
            stop();
            return;
        }

        Evaluation curEval = getCurrentSolutionEvaluation();
        Validation curVal = getCurrentSolutionValidation();
        boolean curValid = curVal != null && curVal.passed();

        Move<? super SolutionType> bestFallback = null;
        double bestFallbackDelta = Double.NEGATIVE_INFINITY;

        for (Move<? super SolutionType> move : moves) {
            Validation val = validate(move);
            if (!val.passed()) {
                continue;
            }
            Evaluation eval = evaluate(move);
            if (!isAdmissible(move, eval, val)) {
                continue;
            }
            double delta = curValid ? computeDelta(eval, curEval) : Double.POSITIVE_INFINITY;
            if (delta > 0.0) {
                accept(move);
                return;
            }
            if (delta > bestFallbackDelta) {
                bestFallbackDelta = delta;
                bestFallback = move;
            }
        }

        if (bestFallback != null) {
            accept(bestFallback);
        } else {
            stop();
        }
    }
}
