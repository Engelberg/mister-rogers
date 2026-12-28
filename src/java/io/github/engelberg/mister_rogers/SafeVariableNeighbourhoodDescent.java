package io.github.engelberg.mister_rogers;

import java.util.List;
import org.jamesframework.core.problems.Problem;
import org.jamesframework.core.problems.constraints.validations.Validation;
import org.jamesframework.core.problems.objectives.evaluations.Evaluation;
import org.jamesframework.core.problems.sol.Solution;
import org.jamesframework.core.search.algo.vns.VariableNeighbourhoodDescent;
import org.jamesframework.core.search.neigh.Move;
import org.jamesframework.core.search.neigh.Neighbourhood;

/**
 * VariableNeighbourhoodDescent subclass that ranks candidate moves by direct
 * evaluation comparison (avoiding subtraction overflow and precision loss)
 * and always validates before evaluating.
 */
public class SafeVariableNeighbourhoodDescent<SolutionType extends Solution>
        extends VariableNeighbourhoodDescent<SolutionType> {

    private int k = 0;

    public SafeVariableNeighbourhoodDescent(
            String name,
            Problem<SolutionType> problem,
            List<? extends Neighbourhood<? super SolutionType>> neighbourhoods) {
        super(name, problem, neighbourhoods);
    }

    @Override
    protected void searchStarted() {
        super.searchStarted();
        this.k = 0;
    }

    private boolean isBetter(Evaluation a, Evaluation b) {
        return getProblem().isMinimizing()
                ? a.getValue() < b.getValue()
                : a.getValue() > b.getValue();
    }

    @Override
    protected void searchStep() {
        List<? extends Neighbourhood<? super SolutionType>> neighs = getNeighbourhoods();
        if (k >= neighs.size()) {
            stop();
            return;
        }

        List<? extends Move<? super SolutionType>> moves =
                neighs.get(k).getAllMoves(getCurrentSolution());

        Evaluation curEval = getCurrentSolutionEvaluation();
        Validation curVal = getCurrentSolutionValidation();
        boolean curValid = curVal != null && curVal.passed();

        Move<? super SolutionType> bestMove = null;
        Evaluation bestEval = null;

        if (moves != null) {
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
        }

        if (bestMove != null) {
            accept(bestMove);
            k = 0;
        } else {
            k++;
        }
    }
}
