
import kodkod.engine.satlab.SATFactory;
import kodkod.engine.satlab.SATProver;
import kodkod.engine.satlab.SATSolver;
import kodkod.engine.satlab.TargetSATSolver;

public class NativeSolverTest {
    static int failures = 0;

    static void fail(String name, String why) {
        System.out.println(String.format("  %-14s FAIL: %s", name, why));
        failures++;
    }

    static void check(String name, SATFactory factory) {
        if (!SATFactory.available(factory)) {
            fail(name, "not available (the native library did not load or failed a trivial solve)");
            return;
        }

        SATSolver sat = factory.instance();
        try {
            sat.addVariables(2);
            sat.addClause(new int[] {1, 2});
            sat.addClause(new int[] {-1, 2});
            sat.addClause(new int[] {1, -2});
            if (!sat.solve()) {
                fail(name, "a satisfiable formula was reported unsatisfiable");
                return;
            }
            if (!sat.valueOf(1) || !sat.valueOf(2)) {
                fail(name, "wrong model for a satisfiable formula");
                return;
            }
        } finally {
            sat.free();
        }

        SATSolver unsat = factory.instance();
        try {
            unsat.addVariables(2);
            unsat.addClause(new int[] {1, 2});
            unsat.addClause(new int[] {-1, 2});
            unsat.addClause(new int[] {1, -2});
            unsat.addClause(new int[] {-1, -2});
            if (unsat.solve()) {
                fail(name, "an unsatisfiable formula was reported satisfiable");
                return;
            }
            if (factory.prover()) {
                if (unsat instanceof SATProver prover) {
                    if (prover.proof().core().size() == 0) {
                        fail(name, "the proof of unsatisfiability has an empty core");
                        return;
                    }
                } else {
                    fail(name, "a prover factory did not produce a SATProver");
                    return;
                }
            }
        } finally {
            unsat.free();
        }

        System.out.println(String.format("  %-14s ok (loads; sat model correct; unsat detected%s)",
                name, factory.prover() ? "; unsat core non-empty" : ""));
    }

    /** check target-oriented runs: find an optimal solution via CaDiCaL */
    static void checkTargets() {
        final String name = "CaDiCaLTarget";
        if (!SATFactory.available(SATFactory.CaDiCaLTarget)) {
            fail(name, "not available");
            return;
        }
        TargetSATSolver t = (TargetSATSolver) SATFactory.CaDiCaLTarget.instance();
        try {
            // x1 or x2 or x3, x1 implies x2; targets: all false. Optimal: x2 or x3 alone.
            t.addVariables(3);
            t.addClause(new int[] {1, 2, 3});
            t.addClause(new int[] {-1, 2});
            for (int v = 1; v <= 3; v++) t.addTarget(-v);
            if (!t.solve()) {
                fail(name, "a satisfiable formula was reported unsatisfiable");
                return;
            }
            if (t.valueOf(1) || (t.valueOf(2) == t.valueOf(3))) {
                fail(name, "not an optimal solution");
                return;
            }
        } finally {
            t.free();
        }
        System.out.println(String.format("  %-14s ok (used for targets; optimal solution)", name));
    }

    // temp file is deleted properly even if the process is killed.
    static void holdProver() throws InterruptedException {
        SATSolver s = SATFactory.MiniSatProver.instance();
        s.addVariables(2);
        s.addClause(new int[] {1, 2});
        s.addClause(new int[] {-1, 2});
        s.solve();
        System.out.println("READY");
        System.out.flush();
        Thread.sleep(600_000);
    }

    public static void main(String[] args) throws InterruptedException {
        if (args.length > 0 && args[0].equals("--hold-prover")) {
            holdProver();
            return;
        }
        check("MiniSat", SATFactory.MiniSat);
        check("MiniSatProver", SATFactory.MiniSatProver);
        check("Glucose", SATFactory.Glucose);
        check("Lingeling", SATFactory.Lingeling);
        check("CaDiCaL", SATFactory.CaDiCaL);
        checkTargets();
        System.out.println(failures == 0 ? "all solvers passed" : failures + " solver(s) failed");
        System.exit(failures == 0 ? 0 : 1);
    }
}
