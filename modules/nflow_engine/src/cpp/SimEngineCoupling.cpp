//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "SimEngineCoupling.hpp"
#include "FmuComponent.hpp"
#include "FieldNames.hpp"
#include <algorithm>
#include <cmath>
//=============================================================================
namespace Nelson::NFlow {
//=============================================================================
// Number of output signal elements (sum of port widths) of block `nid`.
static int
outputElementCount(const SimCtx& ctx, int i)
{
    const int nid = ctx.blocks[i].nid;
    if (ctx.sigs != nullptr && ctx.portBase != nullptr) {
        int n = 0;
        for (int p = 0; p < ctx.blocks[i].outputs; ++p) {
            n += (*ctx.sigs)[(*ctx.portBase)[nid] + p].width();
        }
        return n;
    }
    return ctx.blocks[i].outputs; // all-scalar layout: one slot per port
}
//=============================================================================
// Newton iterations on F(y) = G(y) - y, where G runs one coupled macro-step
// (FMU states rolled back to t) with the FMU outputs set to y. The Jacobian is
// built column by column by finite differences; a singular Jacobian falls back
// to a fixed-point step. The FMU states end at the step taken from the last
// iterate.
static void
runNewtonCoupling(SimCtx& ctx, const std::vector<int>& fmuIdx, const std::vector<int>& outputIdx,
    const BlockRegistry& reg, bool needsAlgebraicSolve, const std::function<void()>& solveAlgebraic,
    int maxIter, double tol, std::vector<double> y)
{
    const std::vector<Block>& blocks = ctx.blocks;
    auto runPhase = [&](int i, Phase ph) {
        auto fn = reg.getHandler(blocks[i].type);
        if (fn) {
            fn(ctx, blocks[i], ph);
        }
    };
    auto fmuComp = [&](int i) -> IFmuComponent* {
        return dynamic_cast<IFmuComponent*>(ctx.blockState[blocks[i].nid].external.get());
    };
    std::vector<double>& outputs = ctx.outputs;
    SimDiagnostic sdiag;
    auto evalG = [&](const std::vector<double>& yIn, std::vector<double>& g) {
        size_t o = 0;
        for (int i : fmuIdx) {
            const int base = ctx.outputBase[blocks[i].nid];
            const int n = outputElementCount(ctx, i);
            for (int k = 0; k < n; ++k) {
                outputs[base + k] = yIn[o++];
            }
        }
        for (int i : outputIdx) {
            if (blocks[i].type != nflow::kFmu) {
                runPhase(i, Phase::OUTPUT);
            }
        }
        if (needsAlgebraicSolve && solveAlgebraic) {
            solveAlgebraic();
        }
        for (int i : fmuIdx) {
            fmuComp(i)->restoreState(sdiag);
        }
        for (int i : fmuIdx) {
            runPhase(i, Phase::UPDATE);
        }
        for (int i : fmuIdx) {
            runPhase(i, Phase::OUTPUT);
        }
        g.clear();
        for (int i : fmuIdx) {
            const int base = ctx.outputBase[blocks[i].nid];
            const int n = outputElementCount(ctx, i);
            for (int k = 0; k < n; ++k) {
                g.push_back(outputs[base + k]);
            }
        }
    };
    const size_t n = y.size();
    std::vector<double> g, gp, f(n), jac(n * n);
    bool consistent = false; // FMU states match the step taken from y
    for (int iter = 0; iter < maxIter; ++iter) {
        evalG(y, g);
        consistent = true;
        double md = 0.0;
        for (size_t k = 0; k < n; ++k) {
            f[k] = g[k] - y[k];
            md = (std::max)(md, std::abs(f[k]));
        }
        if (md <= tol || n == 0) {
            break;
        }
        // J = dG/dy - I, by forward differences.
        for (size_t j = 0; j < n; ++j) {
            std::vector<double> yp = y;
            const double h = 1e-7 * (std::max)(1.0, std::abs(y[j]));
            yp[j] += h;
            evalG(yp, gp);
            for (size_t k = 0; k < n; ++k) {
                jac[k * n + j] = (gp[k] - g[k]) / h - (k == j ? 1.0 : 0.0);
            }
        }
        consistent = false;
        // Solve J dy = -F (Gaussian elimination with partial pivoting).
        std::vector<double> a = jac, b(n);
        for (size_t k = 0; k < n; ++k) {
            b[k] = -f[k];
        }
        bool singular = false;
        for (size_t c = 0; c < n && !singular; ++c) {
            size_t piv = c;
            for (size_t r = c + 1; r < n; ++r) {
                if (std::abs(a[r * n + c]) > std::abs(a[piv * n + c])) {
                    piv = r;
                }
            }
            if (std::abs(a[piv * n + c]) < 1e-14) {
                singular = true;
                break;
            }
            if (piv != c) {
                for (size_t k = 0; k < n; ++k) {
                    std::swap(a[c * n + k], a[piv * n + k]);
                }
                std::swap(b[c], b[piv]);
            }
            for (size_t r = c + 1; r < n; ++r) {
                const double m = a[r * n + c] / a[c * n + c];
                for (size_t k = c; k < n; ++k) {
                    a[r * n + k] -= m * a[c * n + k];
                }
                b[r] -= m * b[c];
            }
        }
        if (singular) {
            y = g;
            continue;
        }
        for (size_t c = n; c-- > 0;) {
            double s = b[c];
            for (size_t k = c + 1; k < n; ++k) {
                s -= a[c * n + k] * b[k];
            }
            b[c] = s / a[c * n + c];
        }
        for (size_t k = 0; k < n; ++k) {
            y[k] += b[k];
        }
    }
    if (!consistent) {
        evalG(y, g);
    }
}
//=============================================================================
bool
runIterativeCoupledUpdate(SimCtx& ctx, const std::vector<int>& updateIdx,
    const std::vector<int>& outputIdx, const BlockRegistry& reg, bool needsAlgebraicSolve,
    const std::function<void()>& solveAlgebraic, int couplingMaxIter, double couplingTol,
    bool newton)
{
    const std::vector<Block>& blocks = ctx.blocks;
    auto runPhase = [&](int i, Phase ph) {
        auto fn = reg.getHandler(blocks[i].type);
        if (fn) {
            fn(ctx, blocks[i], ph);
        }
    };
    auto fmuComp = [&](int i) -> IFmuComponent* {
        return dynamic_cast<IFmuComponent*>(ctx.blockState[blocks[i].nid].external.get());
    };

    std::vector<int> fmuIdx, nativeUpd;
    for (int i : updateIdx) {
        IFmuComponent* c = (blocks[i].type == nflow::kFmu) ? fmuComp(i) : nullptr;
        if (c != nullptr && c->canSaveState()) {
            fmuIdx.push_back(i);
        } else {
            nativeUpd.push_back(i);
        }
    }
    if (fmuIdx.empty()) {
        return false; // nothing to iterate: caller runs the default single pass
    }

    std::vector<double>& outputs = ctx.outputs;
    auto gatherFmuOutputs = [&](std::vector<double>& y) {
        y.clear();
        for (int i : fmuIdx) {
            const int base = ctx.outputBase[blocks[i].nid];
            const int n = outputElementCount(ctx, i);
            for (int k = 0; k < n; ++k) {
                y.push_back(outputs[base + k]);
            }
        }
    };
    auto scatterFmuOutputs = [&](const std::vector<double>& y) {
        size_t o = 0;
        for (int i : fmuIdx) {
            const int base = ctx.outputBase[blocks[i].nid];
            const int n = outputElementCount(ctx, i);
            for (int k = 0; k < n; ++k) {
                outputs[base + k] = y[o++];
            }
        }
    };

    SimDiagnostic sdiag;
    for (int i : fmuIdx) {
        fmuComp(i)->saveState(sdiag); // snapshot each FMU state at t
    }
    std::vector<double> yPrev;
    gatherFmuOutputs(yPrev); // y^(0): FMU outputs already computed at t
    std::vector<double> yNew;
    if (newton) {
        runNewtonCoupling(ctx, fmuIdx, outputIdx, reg, needsAlgebraicSolve, solveAlgebraic,
            couplingMaxIter, couplingTol, yPrev);
        for (int i : nativeUpd) {
            runPhase(i, Phase::UPDATE);
        }
        return true;
    }
    for (int iter = 0; iter < couplingMaxIter; ++iter) {
        scatterFmuOutputs(yPrev);
        for (int i : outputIdx) {
            if (blocks[i].type != nflow::kFmu) {
                runPhase(i, Phase::OUTPUT);
            }
        }
        if (needsAlgebraicSolve && solveAlgebraic) {
            solveAlgebraic();
        }
        for (int i : fmuIdx) {
            fmuComp(i)->restoreState(sdiag);
        }
        for (int i : fmuIdx) {
            runPhase(i, Phase::UPDATE);
        }
        for (int i : fmuIdx) {
            runPhase(i, Phase::OUTPUT); // copy the resulting t+h outputs
        }
        gatherFmuOutputs(yNew);
        double md = 0.0;
        for (size_t k = 0; k < yNew.size(); ++k) {
            md = (std::max)(md, std::abs(yNew[k] - yPrev[k]));
        }
        yPrev.swap(yNew);
        if (md <= couplingTol) {
            break;
        }
    }
    // Advance native stateful blocks once (v1 assumes they sit outside the loop).
    for (int i : nativeUpd) {
        runPhase(i, Phase::UPDATE);
    }
    return true;
}
//=============================================================================
void
runCoordinatedFmuInitialization(SimCtx& ctx, const std::vector<int>& outputIdx,
    const BlockRegistry& reg, bool needsAlgebraicSolve,
    const std::function<void()>& solveAlgebraic, int couplingMaxIter, double couplingTol)
{
    const std::vector<Block>& blocks = ctx.blocks;
    auto fmuComp = [&](int i) -> IFmuComponent* {
        return dynamic_cast<IFmuComponent*>(ctx.blockState[blocks[i].nid].external.get());
    };
    std::vector<int> fmuIdx;
    bool anyInput = false;
    for (int i = 0; i < (int)blocks.size(); ++i) {
        IFmuComponent* c = (blocks[i].type == nflow::kFmu) ? fmuComp(i) : nullptr;
        if (c != nullptr && c->inInitialization()) {
            fmuIdx.push_back(i);
            // Wired inputs and calculated-parameter links both need the passes.
            anyInput = anyInput || (c->totalInputElements() > 0 && blocks[i].inputs > 0)
                || asJson(blocks[i].params).contains("parameterSources");
        }
    }
    if (fmuIdx.empty()) {
        return;
    }
    if (anyInput) {
        std::vector<double>& outputs = ctx.outputs;
        auto gather = [&](std::vector<double>& y) {
            y.clear();
            for (int i : fmuIdx) {
                const int base = ctx.outputBase[blocks[i].nid];
                const int n = outputElementCount(ctx, i);
                for (int k = 0; k < n; ++k) {
                    y.push_back(outputs[base + k]);
                }
            }
        };
        std::vector<double> yPrev, yNew;
        const int passes = (std::max)(2, couplingMaxIter);
        for (int iter = 0; iter < passes; ++iter) {
            for (int i : outputIdx) {
                auto fn = reg.getHandler(blocks[i].type);
                if (fn) {
                    fn(ctx, blocks[i], Phase::OUTPUT);
                }
            }
            if (needsAlgebraicSolve && solveAlgebraic) {
                solveAlgebraic();
            }
            gather(yNew);
            double md = 0.0;
            if (iter > 0) {
                for (size_t k = 0; k < yNew.size() && k < yPrev.size(); ++k) {
                    md = (std::max)(md, std::abs(yNew[k] - yPrev[k]));
                }
            }
            yPrev.swap(yNew);
            if (iter > 0 && md <= couplingTol) {
                break;
            }
            if (ctx.diag != nullptr && ctx.diag->aborted()) {
                break;
            }
        }
    }
    for (int i : fmuIdx) {
        SimDiagnostic d;
        if (!fmuComp(i)->finishInitialization(d)) {
            d.blockId = blocks[i].id;
            d.time = ctx.t;
            if (ctx.diag != nullptr) {
                ctx.diag->fail(d);
            }
        }
    }
}
//=============================================================================
} // namespace Nelson::NFlow
//=============================================================================
