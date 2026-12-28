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
 * TabuSearch subclass that fixes JAMES 1.2's TabuSearch defects:
 * 1. Validates every candidate BEFORE evaluating or checking aspiration.
 * 2. Handles absent global best evaluation (e.g. infeasible initial solution) without NPE.
 * 3. Ranks candidates by direct evaluation comparison (no subtraction overflow or precision loss).
 */
public class SafeTabuSearch<SolutionType extends Solution>
        extends TabuSearch<SolutionType> {

    public SafeTabuSearch(String name,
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

        Move<? super SolutionType> bestMove = null;
        Evaluation bestEval = null;

        for (Move<? super SolutionType> move : moves) {
            Validation val = validate(move);
            if (val == null || !val.passed()) {
                continue;
            }
            Evaluation eval = evaluate(move);
            if (!isAdmissible(move, eval)) {
                continue;
            }
            if (bestMove == null || isBetter(eval, bestEval)) {
                bestMove = move;
                bestEval = eval;
            }
        }

        if (bestMove != null) {
            accept(bestMove);
        } else {
            stop();
        }
    }
}
