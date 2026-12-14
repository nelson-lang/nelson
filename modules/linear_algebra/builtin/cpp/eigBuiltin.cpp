//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cmath>
#include <complex>
#include "eigBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "OverloadRequired.hpp"
#include "EigenDecomposition.hpp"
#include "GeneralizedEigenDecomposition.hpp"
#include "IsHermitian.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "InverseMatrix.hpp"
#include "NewWithException.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// Left eigenvectors W of a standard problem: the rows of inv(V) are left
// eigenvectors, so W is inv(V) conjugate-transposed with unit-norm columns.
static ArrayOf
leftEigenvectors(const ArrayOf& V)
{
    bool needToOverload = false;
    ArrayOf M = InverseMatrix(V, needToOverload);
    indexType N = M.rows();
    Dimensions dims(N, N);
    NelsonType cls = M.dataClass();
    if (cls == NLS_DCOMPLEX) {
        auto* m = reinterpret_cast<const std::complex<double>*>(M.dataPointer());
        auto* w = static_cast<std::complex<double>*>(
            new_with_exception<std::complex<double>>(N * N, false));
        for (indexType j = 0; j < N; ++j) {
            double nrm = 0.;
            for (indexType i = 0; i < N; ++i) {
                nrm += std::norm(m[j + N * i]);
            }
            nrm = (nrm == 0.) ? 1. : std::sqrt(nrm);
            for (indexType i = 0; i < N; ++i) {
                w[i + N * j] = std::conj(m[j + N * i]) / nrm;
            }
        }
        return ArrayOf(NLS_DCOMPLEX, dims, w);
    }
    if (cls == NLS_SCOMPLEX) {
        auto* m = reinterpret_cast<const std::complex<single>*>(M.dataPointer());
        auto* w = static_cast<std::complex<single>*>(
            new_with_exception<std::complex<single>>(N * N, false));
        for (indexType j = 0; j < N; ++j) {
            single nrm = 0.f;
            for (indexType i = 0; i < N; ++i) {
                nrm += std::norm(m[j + N * i]);
            }
            nrm = (nrm == 0.f) ? 1.f : std::sqrt(nrm);
            for (indexType i = 0; i < N; ++i) {
                w[i + N * j] = std::conj(m[j + N * i]) / nrm;
            }
        }
        return ArrayOf(NLS_SCOMPLEX, dims, w);
    }
    if (cls == NLS_SINGLE) {
        auto* m = reinterpret_cast<const single*>(M.dataPointer());
        auto* w = static_cast<single*>(new_with_exception<single>(N * N, false));
        for (indexType j = 0; j < N; ++j) {
            single nrm = 0.f;
            for (indexType i = 0; i < N; ++i) {
                nrm += m[j + N * i] * m[j + N * i];
            }
            nrm = (nrm == 0.f) ? 1.f : std::sqrt(nrm);
            for (indexType i = 0; i < N; ++i) {
                w[i + N * j] = m[j + N * i] / nrm;
            }
        }
        return ArrayOf(NLS_SINGLE, dims, w);
    }
    auto* m = reinterpret_cast<const double*>(M.dataPointer());
    auto* w = static_cast<double*>(new_with_exception<double>(N * N, false));
    for (indexType j = 0; j < N; ++j) {
        double nrm = 0.;
        for (indexType i = 0; i < N; ++i) {
            nrm += m[j + N * i] * m[j + N * i];
        }
        nrm = (nrm == 0.) ? 1. : std::sqrt(nrm);
        for (indexType i = 0; i < N; ++i) {
            w[i + N * j] = m[j + N * i] / nrm;
        }
    }
    return ArrayOf(NLS_DOUBLE, dims, w);
}
//=============================================================================
// e = eig(A)
// [V, D ] = eig(A)
// e = eig(A, B)
// [V, D ] = eig(A, B)
// e = eig(A, balanceOption)
// [V, D ] = eig(A, balanceOption)
//=============================================================================
static ArrayOfVector
eigFull(int nLhs, bool balance, bool generalizedDecomposition, const ArrayOfVector& argIn,
    bool& needToOverload, bool& bSuccess, std::wstring& errorMessage);
//=============================================================================
static ArrayOfVector
eigCompact(int nLhs, bool balance, bool generalizedDecomposition, const ArrayOfVector& argIn,
    bool& needToOverload, bool& bSuccess, std::wstring& errorMessage);
//=============================================================================
ArrayOfVector
Nelson::LinearAlgebraGateway::eigBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    ArrayOfVector retval;
    bool balance = true;
    bool needToOverload = false;
    nargoutcheck(nLhs, 0, 3);
    bool generalizedDecomposition = false;
    int eigenvalueShape = 0; // 0 default, 1 'vector', 2 'matrix'

    nargincheck(argIn, 1, 3);
    for (size_t k = 1; k < argIn.size(); ++k) {
        ArrayOf arg(argIn[k]);
        if (arg.isCharacterArray() || (arg.isStringArray() && arg.isScalar())) {
            std::wstring option = arg.asWideString();
            if (option == L"balance") {
                balance = true;
            } else if (option == L"nobalance") {
                balance = false;
            } else if (option == L"vector") {
                eigenvalueShape = 1;
            } else if (option == L"matrix") {
                eigenvalueShape = 2;
            } else {
                Error(L"Nelson:eig:invalidOption",
                    L"option #%d must be 'balance', 'nobalance', 'vector' or 'matrix'.",
                    (int)(k + 1));
            }
        } else {
            if (k != 1) {
                Error(L"Nelson:eig:invalidOption", L"option #%d must be a character vector.",
                    (int)(k + 1));
            }
            generalizedDecomposition = true;
        }
    }
    if (eigenvalueShape == 1 && nLhs >= 2) {
        Error(L"Nelson:eig:vectorOptionOneOutput",
            L"The 'vector' option requires exactly one output argument.");
    }
    if (nLhs > 2 && generalizedDecomposition) {
        Error(L"Nelson:eig:leftEigenvectorsStandardOnly",
            L"Left eigenvectors are only available for a standard eigenvalue problem.");
    }
    bool wantMatrixSingle = (nLhs <= 1 && eigenvalueShape == 2);
    bool useFull = (nLhs >= 2) || wantMatrixSingle;
    bool bSuccess = false;
    std::wstring errorMessage;
    if (useFull) {
        retval = eigFull((nLhs >= 2) ? nLhs : 2, balance, generalizedDecomposition, argIn,
            needToOverload, bSuccess, errorMessage);
        if (wantMatrixSingle && bSuccess && retval.size() >= 2) {
            ArrayOfVector onlyMatrix;
            onlyMatrix << retval[1];
            retval = onlyMatrix;
        }
    } else {
        retval = eigCompact(
            nLhs, balance, generalizedDecomposition, argIn, needToOverload, bSuccess, errorMessage);
    }
    if (needToOverload) {
        OverloadRequired("eig");
    } else {
        if (!bSuccess) {
            Error(L"Nelson:eig:computationFailed", errorMessage);
        }
    }
    return retval;
}
//=============================================================================
ArrayOfVector
eigCompact(int nLhs, bool balance, bool generalizedDecomposition, const ArrayOfVector& argIn,
    bool& needToOverload, bool& bSuccess, std::wstring& errorMessage)
{
    ArrayOfVector retval;
    ArrayOf D;
    if (generalizedDecomposition) {
        ArrayOf A(argIn[0]);
        ArrayOf B(argIn[1]);
        bool isHermitianA = IsHermitianWithoutSkew(A, needToOverload);
        bool isHermitianB = IsHermitianWithoutSkew(B, needToOverload);
        if (isHermitianA && isHermitianB) {
            bSuccess = GeneralizedEigenDecompositionCompactSymmetric(
                A, B, D, needToOverload, errorMessage);
            if (!bSuccess && errorMessage.empty()) {
                bSuccess = GeneralizedEigenDecompositionCompactGeneral(
                    A, B, D, needToOverload, errorMessage);
            }
        } else {
            bSuccess = GeneralizedEigenDecompositionCompactGeneral(
                A, B, D, needToOverload, errorMessage);
        }
    } else {
        ArrayOf A(argIn[0]);
        bool isHermitianA = IsHermitianWithoutSkew(A, needToOverload);
        if (isHermitianA) {
            bSuccess = EigenDecompositionCompactSymmetric(A, D, needToOverload, errorMessage);
            if (!bSuccess && errorMessage.empty()) {
                bSuccess
                    = EigenDecompositionCompactGeneral(A, balance, D, needToOverload, errorMessage);
            }
        } else {
            bSuccess
                = EigenDecompositionCompactGeneral(A, balance, D, needToOverload, errorMessage);
        }
    }
    if (bSuccess) {
        if (D.allReal()) {
            if (D.dataClass() == NLS_DCOMPLEX) {
                D.promoteType(NLS_DOUBLE);
            }
            if (D.dataClass() == NLS_SCOMPLEX) {
                D.promoteType(NLS_SINGLE);
            }
        }
        retval << D;
    }
    return retval;
}
//=============================================================================
ArrayOfVector
eigFull(int nLhs, bool balance, bool generalizedDecomposition, const ArrayOfVector& argIn,
    bool& needToOverload, bool& bSuccess, std::wstring& errorMessage)
{
    ArrayOfVector retval;
    ArrayOf V;
    ArrayOf D;
    if (generalizedDecomposition) {
        ArrayOf A(argIn[0]);
        ArrayOf B(argIn[1]);
        bool isHermitianA = IsHermitianWithoutSkew(A, needToOverload);
        bool isHermitianB = IsHermitianWithoutSkew(B, needToOverload);
        if (isHermitianA && isHermitianB) {
            bSuccess = GeneralizedEigenDecompositionFullSymmetric(
                A, B, V, D, needToOverload, errorMessage);
            if (!bSuccess && errorMessage.empty()) {
                bSuccess = GeneralizedEigenDecompositionFullGeneral(
                    A, B, V, D, needToOverload, errorMessage);
            }
        } else {
            bSuccess = GeneralizedEigenDecompositionFullGeneral(
                A, B, V, D, needToOverload, errorMessage);
        }
    } else {
        ArrayOf A(argIn[0]);
        bool isHermitianA = IsHermitianWithoutSkew(A, needToOverload);
        if (isHermitianA) {
            bSuccess = EigenDecompositionFullSymmetric(A, V, D, needToOverload, errorMessage);
        } else {
            bSuccess
                = EigenDecompositionFullGeneral(A, balance, V, D, needToOverload, errorMessage);
        }
    }
    if (bSuccess) {
        if (V.allReal()) {
            if (V.dataClass() == NLS_DCOMPLEX) {
                V.promoteType(NLS_DOUBLE);
            }
            if (V.dataClass() == NLS_SCOMPLEX) {
                V.promoteType(NLS_SINGLE);
            }
        }
        retval << V;
        if (D.allReal()) {
            if (D.dataClass() == NLS_DCOMPLEX) {
                D.promoteType(NLS_DOUBLE);
            }
            if (D.dataClass() == NLS_SCOMPLEX) {
                D.promoteType(NLS_SINGLE);
            }
        }
        retval << D;
        if (nLhs > 2 && !generalizedDecomposition) {
            retval << leftEigenvectors(V);
        }
    }
    return retval;
}
//=============================================================================
