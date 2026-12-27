package io.github.engelberg.mister_rogers;

import clojure.lang.Util;

/**
 * Wraps an arbitrary immutable Clojure value for JAMES.
 * Stores the pre-move value in {@code undo} so JAMES's in-place Move.apply/undo
 * protocol works cleanly with persistent Clojure data structures, and returns
 * a distinct wrapper from {@code copy()} so best-solution snapshots and
 * multi-replica searches never alias mutable wrappers.
 */
public class Solution extends org.jamesframework.core.problems.sol.Solution {
    public Object o;
    public Object undo;

    public Solution(Object obj) {
        this.o = obj;
        this.undo = null;
    }

    @Override
    public Solution copy() {
        return new Solution(o);
    }

    @Override
    public boolean equals(Object other) {
        if (this == other) return true;
        if (!(other instanceof Solution)) return false;
        Solution s = (Solution) other;
        return Util.equiv(o, s.o);
    }

    @Override
    public int hashCode() {
        return Util.hasheq(o);
    }

    @Override
    public String toString() {
        return String.valueOf(o);
    }
}
