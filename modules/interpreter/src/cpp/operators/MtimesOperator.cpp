//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "Evaluator.hpp"
#include "MatrixMultiplication.hpp"
#include "BinaryOperatorHelpers.hpp"
#include "BinaryOperatorsHelpers.hpp"
#include "Operators.hpp"
#include <cmath>
#include <complex>
//=============================================================================
namespace Nelson {
ArrayOf
Evaluator::mtimesOperator(const ArrayOfVector& args)
{
    const std::string functionName = MTIMES_OPERATOR_STR;
    BinaryOperatorCommonType commonType;

    ArrayOf res;
    if (tryCallBinaryOperatorOverload(this, args, functionName, commonType, res)) {
        return res;
    }
    // Keep a finite real factor real before common-type promotion. The scalar
    // bytecode path uses the same component-wise product when profiling is off.
    const bool realComplex = args[0].dataClass() == NLS_DOUBLE
        && args[1].dataClass() == NLS_DCOMPLEX;
    const bool complexReal = args[0].dataClass() == NLS_DCOMPLEX
        && args[1].dataClass() == NLS_DOUBLE;
    if ((realComplex || complexReal) && args[0].isScalar() && args[1].isScalar()
        && args[0].isDoubleType(false) && args[1].isDoubleType(false)
        && !args[0].isSparse() && !args[1].isSparse()) {
        const ArrayOf& real = realComplex ? args[0] : args[1];
        const ArrayOf& complex = realComplex ? args[1] : args[0];
        const double factor = *static_cast<const double*>(real.dataPointer());
        if (std::isfinite(factor) && factor != 0.0) {
            const double* parts = static_cast<const double*>(complex.dataPointer());
            const auto product = complexTimesRealScalar<double>(
                std::complex<double>(parts[0], parts[1]), factor);
            if (product.imag() == 0.0) {
                return ArrayOf::doubleScalar(product.real());
            }
            return ArrayOf::dsingleComplexScalar(product.real(), product.imag());
        }
    }
    if (isDenseRealDoublePair(args[0], args[1])) {
        return denseRealDoubleMtimes(args[0], args[1]);
    }

    bool needToOverload = false;
    ArrayOf A(args[0]);
    ArrayOf B(args[1]);
    prepareBinaryNumericOperands(commonType, A, B);

    res = matrixMultiplication(A, B, needToOverload);
    if (needToOverload) {
        return callBinaryOperatorOverloadOrRequire(this, args, functionName, commonType);
    }
    return res;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
