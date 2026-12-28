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
 * First-improvement variant of TabuSearch.
 * Validates before evaluating, handles absent best evaluation cleanly, and compares
 * evaluations directly (avoiding subtraction overflow or precision loss).
 */
public class FirstImprovementTabuSearch<SolutionType extends Solution>
        extends TabuSearch<SolutionType> {

    public FirstImprovementTabuSearch(String name,
                                      Problem<SolutionType> problem,
                                      Neighbourhood<? super SolutionType> neighbourhood,
                                      TabuMemory<SolutionType> tabuMemory) {
        super(name, problem, neighbourhood, tabuMemory);
    }

    private boolean isBetter(Evaluation a, Evaluation b) {
        return getProblem().isMinimizing()
                ? a.getValue() < b.getValue()
                : a.getValue() > b.getValue();
    }

    private boolean isAdmissible(Move<? super SolutionType> move, Evaluation eval) {
        TabuMemory<SolutionType> mem = getTabuMemory();
        if (mem == null || !mem.isTabu(move, getCurrentSolution())) {
            return true;
        }
        Evaluation bestEval = getBestSolutionEvaluation();
        return bestEval == null || isBetter(eval, bestEval);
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
        Evaluation bestFallbackEval = null;

        for (Move<? super SolutionType> move : moves) {
            Validation val = validate(move);
            if (val == null || !val.passed()) {
                continue;
            }
            Evaluation eval = evaluate(move);
            if (!isAdmissible(move, eval)) {
                continue;
            }
            if (!curValid || isBetter(eval, curEval)) {
                accept(move);
                return;
            }
            if (bestFallback == null || isBetter(eval, bestFallbackEval)) {
                bestFallback = move;
                bestFallbackEval = eval;
            }
        }

        if (bestFallback != null) {
            accept(bestFallback);
        } else {
            stop();
        }
    }
}
