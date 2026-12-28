package io.github.engelberg.mister_rogers;

import java.util.List;
import org.jamesframework.core.problems.Problem;
import org.jamesframework.core.problems.constraints.validations.Validation;
import org.jamesframework.core.problems.objectives.evaluations.Evaluation;
import org.jamesframework.core.problems.sol.Solution;
import org.jamesframework.core.search.algo.SteepestDescent;
import org.jamesframework.core.search.neigh.Move;
import org.jamesframework.core.search.neigh.Neighbourhood;

/**
 * SteepestDescent subclass that ranks candidate moves by comparing their
 * evaluations directly (avoiding subtraction overflow and double cancellation
 * when incumbent and candidate differ by large magnitudes) and always validates
 * before evaluating.
 */
public class SafeSteepestDescent<SolutionType extends Solution>
        extends SteepestDescent<SolutionType> {

    public SafeSteepestDescent(String name,
                               Problem<SolutionType> problem,
                               Neighbourhood<? super SolutionType> neighbourhood) {
        super(name, problem, neighbourhood);
    }

    private boolean isBetter(Evaluation a, Evaluation b) {
        return getProblem().isMinimizing()
                ? a.getValue() < b.getValue()
                : a.getValue() > b.getValue();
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

        Move<? super SolutionType> bestMove = null;
        Evaluation bestEval = null;

        for (Move<? super SolutionType> move : moves) {
            Validation val = validate(move);
            if (val == null || !val.passed()) {
                continue;
            }
            Evaluation eval = evaluate(move);
            if (!curValid || isBetter(eval, curEval)) {
                if (bestMove == null || isBetter(eval, bestEval)) {
                    bestMove = move;
                    bestEval = eval;
                }
            }
        }

        if (bestMove != null) {
            accept(bestMove);
        } else {
            stop();
        }
    }
}
