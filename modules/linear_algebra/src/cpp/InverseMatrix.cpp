//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#ifdef _MSC_VER
#define _SCL_SECURE_NO_WARNINGS
#endif
#include "nlsBuildConfig.h"
#include "NelsonComplexStorage.hpp"
#include "i18n.hpp"
#include "omp_for_loop.hpp"
#include "lapack_eigen_config.hpp"
#undef EIGEN_USE_MKL_VML
#undef EIGEN_USE_MKL
#include "LapackPrototypes.hpp"
#include "LuFactorization.hpp"
#include <Eigen/Dense>
#include "InverseMatrix.hpp"
#include "ClassName.hpp"
#include "ReciprocalConditionNumber.hpp"
#include "NewWithException.hpp"
#include "ErrorID.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
template <typename Derived>
static bool
isExactlyDiagonal(const Eigen::MatrixBase<Derived>& matrix)
{
    const typename Derived::Scalar zero {};
    for (Eigen::Index column = 0; column < matrix.cols(); ++column) {
        for (Eigen::Index row = 0; row < matrix.rows(); ++row) {
            if (row != column && matrix.coeff(row, column) != zero) {
                return false;
            }
        }
    }
    return true;
}
//=============================================================================
static ArrayOf
InverseDouble(const ArrayOf& A, double rcond)
{
    ArrayOf res = A;
    res.ensureSingleOwner();
    double* ptrD = (double*)res.dataPointer();
    Eigen::Map<Eigen::MatrixXd> matA(
        (double*)A.dataPointer(), (Eigen::Index)A.rows(), (Eigen::Index)A.columns());
    if (isExactlyDiagonal(matA)) {
        if (std::isnan(rcond)) {
            Eigen::Map<Eigen::MatrixXd> matR(
                ptrD, (Eigen::Index)res.rows(), (Eigen::Index)res.columns());
            matR.setConstant(std::nan(""));
            return res;
        }
        int N = (int)A.columns();
        OMP_PARALLEL_FOR_LOOP(N)
        for (ompIndexType k = 0; k < (ompIndexType)N; k++) {
            ptrD[k + (k * N)] = 1 / ptrD[k + (k * N)];
        }
    } else {
        int N = (int)A.columns();
        int* IPIV = new_with_exception<int>(N);
        int LWORK = std::max(1, 4 * N);
        int INFO = 0;

        luFactor(&N, &N, ptrD, &N, IPIV, &INFO);
        if (INFO == 0) {
            double* WORK = new_with_exception<double>(LWORK);
            luInverse(&N, ptrD, &N, IPIV, WORK, &LWORK, &INFO);
            delete[] WORK;
            delete[] IPIV;
        } else {
            delete[] IPIV;
            Eigen::Map<Eigen::MatrixXd> matR(
                ptrD, (Eigen::Index)res.rows(), (Eigen::Index)res.columns());
            if (rcond == 0) {
                matR.setConstant(std::numeric_limits<double>::infinity());
            } else {
                matR = matA.inverse();
            }
        }
    }
    return res;
}
//=============================================================================
static ArrayOf
InverseDoubleComplex(ArrayOf A, double rcond)
{
    ArrayOf res(A);
    res.ensureSingleOwner();
    auto* Az = TypeTraits::asComplex<double>((double*)A.dataPointer());
    auto* Rz = TypeTraits::asComplex<double>((double*)res.dataPointer());
    Eigen::Map<Eigen::MatrixXcd> matA(Az, (Eigen::Index)A.rows(), (Eigen::Index)A.columns());
    Eigen::Map<Eigen::MatrixXcd> matR(Rz, (Eigen::Index)res.rows(), (Eigen::Index)res.columns());
    if (isExactlyDiagonal(matA)) {
        if (std::isnan(rcond)) {
            doublecomplex cst(std::nan(""), std::nan(""));
            matR.setConstant(cst);
            return res;
        }
        int N = (int)A.columns();
        OMP_PARALLEL_FOR_LOOP(N)
        for (ompIndexType k = 0; k < (ompIndexType)N; k++) {
            Rz[k + (k * N)] = std::complex<double>(1, 0) / Rz[k + (k * N)];
        }
    } else {
        int N = (int)A.columns();
        int* IPIV = new_with_exception<int>(N);
        int LWORK = std::max(1, 4 * N);
        int INFO = 0;
        luFactor(&N, &N, Rz, &N, IPIV, &INFO);
        if (INFO == 0) {
            doublecomplex* WORK = new_with_exception<doublecomplex>(LWORK);
            luInverse(&N, Rz, &N, IPIV, WORK, &LWORK, &INFO);
            delete[] WORK;
            delete[] IPIV;
        } else {
            delete[] IPIV;
            if (rcond == 0) {
                doublecomplex cst(std::numeric_limits<double>::infinity(), 0);
                matR.setConstant(cst);
            } else {
                matR = matA.inverse();
            }
        }
        res.demoteIfReal();
    }
    return res;
}
//=============================================================================
static ArrayOf
InverseSingle(const ArrayOf& A, single rcond)
{
    ArrayOf res = A;
    res.ensureSingleOwner();
    single* ptrD = (single*)res.dataPointer();
    Eigen::Map<Eigen::MatrixXf> matA(
        (single*)A.dataPointer(), (Eigen::Index)A.rows(), (Eigen::Index)A.columns());
    if (isExactlyDiagonal(matA)) {
        if (std::isnan(rcond)) {
            Eigen::Map<Eigen::MatrixXf> matR(
                ptrD, (Eigen::Index)res.rows(), (Eigen::Index)res.columns());
            matR.setConstant(std::nanf("NaN"));
            return res;
        }
        int N = (int)A.columns();
        OMP_PARALLEL_FOR_LOOP(N)
        for (ompIndexType k = 0; k < (ompIndexType)N; k++) {
            ptrD[k + (k * N)] = 1 / ptrD[k + (k * N)];
        }
    } else {
        int N = (int)A.columns();
        int* IPIV = new_with_exception<int>(N);
        int LWORK = std::max(1, 4 * N);
        int INFO = 0;

        luFactor(&N, &N, ptrD, &N, IPIV, &INFO);
        if (INFO == 0) {
            single* WORK = new_with_exception<single>(LWORK);
            luInverse(&N, ptrD, &N, IPIV, WORK, &LWORK, &INFO);
            delete[] WORK;
            delete[] IPIV;
        } else {
            delete[] IPIV;
            Eigen::Map<Eigen::MatrixXf> matR(
                ptrD, (Eigen::Index)res.rows(), (Eigen::Index)res.columns());
            if (rcond == 0) {
                matR.setConstant(std::numeric_limits<single>::infinity());
            } else {
                matR = matA.inverse();
            }
        }
    }
    return res;
}
//=============================================================================
static ArrayOf
InverseSingleComplex(ArrayOf A, single rcond)
{
    ArrayOf res(A);
    res.ensureSingleOwner();
    auto* Az = TypeTraits::asComplex<single>((single*)A.dataPointer());
    auto* Rz = TypeTraits::asComplex<single>((single*)res.dataPointer());
    Eigen::Map<Eigen::MatrixXcf> matA(Az, (Eigen::Index)A.rows(), (Eigen::Index)A.columns());
    Eigen::Map<Eigen::MatrixXcf> matR(Rz, (Eigen::Index)res.rows(), (Eigen::Index)res.columns());
    if (isExactlyDiagonal(matA)) {
        if (std::isnan(rcond)) {
            singlecomplex cst(std::nanf("NaN"), std::nanf("NaN"));
            matR.setConstant(cst);
            return res;
        }
        int N = (int)A.columns();
        OMP_PARALLEL_FOR_LOOP(N)
        for (ompIndexType k = 0; k < (ompIndexType)N; k++) {
            Rz[k + (k * N)] = std::complex<single>(1, 0) / Rz[k + (k * N)];
        }
    } else {
        int N = (int)A.columns();
        int* IPIV = new_with_exception<int>(N);
        int LWORK = std::max(1, 4 * N);
        int INFO = 0;
        luFactor(&N, &N, Rz, &N, IPIV, &INFO);
        if (INFO == 0) {
            singlecomplex* WORK = new_with_exception<singlecomplex>(LWORK);
            luInverse(&N, Rz, &N, IPIV, WORK, &LWORK, &INFO);
            delete[] WORK;
            delete[] IPIV;
        } else {
            delete[] IPIV;
            if (rcond == 0) {
                singlecomplex cst(std::numeric_limits<single>::infinity(), 0);
                matR.setConstant(cst);
            } else {
                matR = matA.inverse();
            }
        }
        res.demoteIfReal();
    }
    return res;
}
//=============================================================================
ArrayOf
InverseMatrix(const ArrayOf& A, bool& needToOverload)
{
    needToOverload = false;
    bool isSupportedTypes = (A.dataClass() == NLS_DOUBLE || A.dataClass() == NLS_SINGLE
                                || A.dataClass() == NLS_DCOMPLEX || A.dataClass() == NLS_SCOMPLEX)
        && !A.isSparse();
    if (!isSupportedTypes) {
        needToOverload = true;
        return {};
    }
    if (!A.isSquare()) {
        Error("Nelson:linear_algebra:squareMatrixExpected", "%s expected.", "Square matrix");
    }
    if (A.isEmpty()) {
        ArrayOf RES(A);
        RES.ensureSingleOwner();
        return RES;
    }
    ArrayOf rCondArray = ReciprocalConditionNumber(A, true);
    double rcond = rCondArray.asDoubleScalar();
    ArrayOf R;
    if (A.dataClass() == NLS_DOUBLE || A.dataClass() == NLS_DCOMPLEX) {
        if (A.dataClass() == NLS_DOUBLE) {
            R = InverseDouble(A, rcond);
        } else {
            R = InverseDoubleComplex(A, rcond);
        }
    } else {
        if (A.dataClass() == NLS_SINGLE) {
            R = InverseSingle(A, static_cast<single>(rcond));
        } else {
            R = InverseSingleComplex(A, static_cast<single>(rcond));
        }
    }
    return R;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
