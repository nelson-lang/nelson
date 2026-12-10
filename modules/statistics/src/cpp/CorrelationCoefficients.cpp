//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "nlsBuildConfig.h"
#include "lapack_eigen_config.hpp"
#include <Eigen/Dense>
#include <algorithm>
#include <type_traits>
#include "CorrelationCoefficients.hpp"
#include "MatrixCheck.hpp"
#include "NelsonException.hpp"
#include "RealPart.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
template <class T>
ArrayOf
CorrelationCoefficients(const T* data, indexType R, indexType C, NelsonType destination)
{
    if (R == 0 && C == 0) {
        Dimensions dimsOut(1, 1);
        T* outData = (T*)ArrayOf::allocateArrayOf(destination, 1);
        outData[0] = (T)std::nan("");
        return ArrayOf(destination, dimsOut, outData);
    }
    if (R == 1 && C != 1) {
        std::swap(R, C);
    }
    // single data are centered and accumulated in double (the single sums of long columns lose
    // several digits), the correlations are rounded once to single. The data are copied: the
    // input array must not be centered in place.
    typedef typename std::conditional<std::is_same<T, single>::value, double, T>::type Wide;
    typedef Eigen::Matrix<Wide, Eigen::Dynamic, Eigen::Dynamic> WideMatrix;
    T* outData = (T*)ArrayOf::allocateArrayOf(destination, C * C);
    Dimensions dimsOut(C, C);
    ArrayOf res = ArrayOf(destination, dimsOut, outData);
    Eigen::Map<Eigen::Matrix<T, Eigen::Dynamic, Eigen::Dynamic>> RR((T*)outData, C, C);
    Eigen::Map<const Eigen::Matrix<T, Eigen::Dynamic, Eigen::Dynamic>> input(data, R, C);
    WideMatrix X2 = input.template cast<Wide>();
    WideMatrix ones(R, 1);
    X2 = X2 - ones.setOnes(R, 1) * X2.colwise().sum() / R;
    WideMatrix c = (X2.adjoint() * X2 / (R - 1)).conjugate();
    WideMatrix d = c.diagonal();
    WideMatrix dd = d * d.transpose();
    WideMatrix sq = dd.array().sqrt();
    WideMatrix correlations = c.array() / sq.array();
    RR = correlations.template cast<T>();
    return res;
}
//=============================================================================
ArrayOf
CorrelationCoefficients(const ArrayOf& A, bool& needToOverload)
{
    needToOverload = false;
    ArrayOf res;
    if (A.isSparse()) {
        needToOverload = true;
        return res;
    }
    Dimensions dimsA = A.dimensions();
    if (!dimsA.is2D()) {
        Error(L"Nelson:statistics:inputsMustBe2D", L"Inputs must be 2-D.");
    }
    if (dimsA.isVector() && A.elementCount() > 1) {
        switch (A.dataClass()) {
        case NLS_DOUBLE: {
            return ArrayOf::doubleScalar(1.);
        } break;
        case NLS_SINGLE: {
            return ArrayOf::singleScalar(1.f);
        } break;
        case NLS_SCOMPLEX:
        case NLS_DCOMPLEX: {
            return ArrayOf::doubleScalar(1.);
        } break;
        default: {
        } break;
        }
    }
    switch (A.dataClass()) {
    case NLS_DOUBLE: {
        res = CorrelationCoefficients<double>(
            (double*)A.dataPointer(), dimsA.rows(), dimsA.columns(), NLS_DOUBLE);
    } break;
    case NLS_SINGLE: {
        res = CorrelationCoefficients<single>(
            (single*)A.dataPointer(), dimsA.rows(), dimsA.columns(), NLS_SINGLE);
    } break;
    case NLS_SCOMPLEX: {
        ArrayOf realA = RealPart(A);
        res = CorrelationCoefficients<single>(
            (single*)realA.dataPointer(), dimsA.rows(), dimsA.columns(), NLS_SINGLE);
    } break;
    case NLS_DCOMPLEX: {
        ArrayOf realA = RealPart(A);
        res = CorrelationCoefficients<double>(
            (double*)realA.dataPointer(), dimsA.rows(), dimsA.columns(), NLS_DOUBLE);
    } break;
    default: {
        needToOverload = true;
    } break;
    }
    return res;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
