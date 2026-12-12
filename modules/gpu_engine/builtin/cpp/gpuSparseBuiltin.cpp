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
#include <map>
#include <set>
#include <string>
#include "gpuSparseBuiltin.hpp"
#include "gpuFallbackBuiltin.hpp"
#include "gpuOperatorsBuiltin.hpp"
#include "gpuReductionsBuiltin.hpp"
#include "GpuArrayObject.hpp"
#include "GpuSparse.hpp"
#include "GpuTransfer.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
using namespace Nelson::GpuEngineGateway;
//=============================================================================
namespace {
//=============================================================================
const std::string OVERLOAD_PREFIX = "@gpuArray/";
//=============================================================================
// element-wise functions with f(0) = 0: they work on the stored values and keep the pattern
const std::set<std::string> VALUE_FUNCTIONS = { "uminus", "abs", "conj", "real", "imag", "sqrt",
    "floor", "ceil", "round", "fix", "sign", "sin", "tan", "asin", "atan", "sinh", "tanh", "asinh",
    "atanh", "expm1", "log1p", "deg2rad", "rad2deg", "logical" };
// functions whose result can be zero where the value was not: the zeros are dropped after them
const std::set<std::string> NO_NEW_ZEROS = { "uminus", "conj" };
//=============================================================================
bool
isHostSparse(const ArrayOf& value)
{
    return !value.isHandle() && value.isSparse();
}
//=============================================================================
// a dense operand on the device: a dense gpuArray, or a host numeric array sent there
GpuArrayObject*
deviceDense(const ArrayOf& value, ArrayOf& owner)
{
    GpuArrayObject* dense = AsGpuArrayObject(value);
    if (dense != nullptr) {
        return dense;
    }
    if (!value.isHandle() && !value.isSparse() && (value.isNumeric() || value.isLogical())) {
        owner = CreateGpuArray(value);
        return AsGpuArrayObject(owner);
    }
    return nullptr;
}
//=============================================================================
// a scalar that is not sparse: host number or 1-by-1 dense gpuArray
bool
isDenseScalar(const ArrayOf& value)
{
    GpuArrayObject* dense = AsGpuArrayObject(value);
    if (dense != nullptr) {
        return dense->elementCount() == 1;
    }
    return !value.isHandle() && !value.isSparse() && (value.isNumeric() || value.isLogical())
        && value.isScalar();
}
//=============================================================================
ArrayOf
single(const ArrayOfVector& values)
{
    return values.empty() ? ArrayOf() : values[0];
}
//=============================================================================
// the pattern of S with values f(values of S)
ArrayOf
onValues(Evaluator* eval, GpuBuiltinFunction original, GpuArrayObject* sparse,
    const ArrayOfVector& otherArgs, bool sparseFirst, bool prune)
{
    ArrayOf view = ArrayOf::handle(GpuSparseValuesView(sparse));
    ArrayOfVector args;
    if (sparseFirst) {
        args << view;
    }
    for (const ArrayOf& a : otherArgs) {
        args << a;
    }
    if (!sparseFirst) {
        args << view;
    }
    ArrayOf values = single(original(eval, 1, args));
    GpuArrayObject* dense = AsGpuArrayObject(values);
    if (dense == nullptr) {
        Error(L"Nelson:gpuArray:sparseUnsupported",
            L"gpuArray: this operation does not take a sparse gpuArray.");
    }
    return GpuSparseWithValues(sparse, dense, prune);
}
//=============================================================================
ArrayOf
denseToSparse(const ArrayOf& dense)
{
    return GpuDenseToSparse(AsGpuArrayObject(dense));
}
//=============================================================================
bool
hostRealScalar(const ArrayOf& value, double& number)
{
    if (value.isHandle() || value.isSparse() || !value.isScalar() || !value.isNumeric()
        || value.isComplex()) {
        return false;
    }
    ArrayOf copy(value);
    copy.promoteType(NLS_DOUBLE);
    number = copy.asDoubleScalar();
    return true;
}
//=============================================================================
bool
nativeSparseBasic(const std::string& op, GpuBuiltinFunction original, Evaluator* eval, int nLhs,
    const ArrayOfVector& argIn, ArrayOfVector& out)
{
    size_t nargs = argIn.size();
    GpuArrayObject* first = nargs > 0 ? AsGpuSparseArray(argIn[0]) : nullptr;
    // queries and conversions
    if (op == "gpuArray" && nargs == 1) {
        out << (first != nullptr ? argIn[0] : GpuUploadSparse(argIn[0]));
        return true;
    }
    if (op == "gather") {
        for (const ArrayOf& a : argIn) {
            GpuArrayObject* s = AsGpuSparseArray(a);
            out << (s != nullptr ? GpuGatherSparse(s) : a);
        }
        return true;
    }
    if (op == "isgpuarray" && nargs == 1) {
        out << ArrayOf::logicalScalar(first != nullptr);
        return true;
    }
    if (op == "issparse" && nargs == 1) {
        out << ArrayOf::logicalScalar(true);
        return true;
    }
    GpuArrayObject* second = nargs > 1 ? AsGpuSparseArray(argIn[1]) : nullptr;
    if (first != nullptr && nargs == 1) {
        if (op == "underlyingType") {
            out << ArrayOf::characterArray(first->underlyingType());
            return true;
        }
        if (op == "nelson.gpu.internal.size") {
            double* values = (double*)ArrayOf::allocateArrayOf(NLS_DOUBLE, 2);
            values[0] = (double)first->dimensions().rows();
            values[1] = (double)first->dimensions().columns();
            out << ArrayOf(NLS_DOUBLE, Dimensions(1, 2), values);
            return true;
        }
        if (op == "isreal") {
            out << ArrayOf::logicalScalar(!first->isComplex());
            return true;
        }
        if (op == "disp") {
            Interface* io = eval->getInterface();
            if (io != nullptr) {
                io->outputMessage("  " + first->dimensions().toString() + " sparse gpuArray ("
                    + first->underlyingType() + ")\n");
            }
            return true;
        }
        if (op == "sparse" || op == "uplus" || op == "single" || op == "double") {
            out << argIn[0];
            return true;
        }
        if (op == "nelson.gpu.internal.full") {
            out << GpuSparseToDense(first);
            return true;
        }
        if (op == "nelson.gpu.internal.nnz" || op == "nzmax") {
            out << ArrayOf::doubleScalar((double)GpuSparseCount(first));
            return true;
        }
        if (op == "transpose" || op == "ctranspose") {
            out << GpuSparseTranspose(first, op == "ctranspose");
            return true;
        }
        if (op == "nonzeros") {
            out << GpuSparseNonzeros(first);
            return true;
        }
        if (op == "find" && nLhs <= 3) {
            out = GpuSparseFind(first, std::max(nLhs, 1));
            return true;
        }
        if (VALUE_FUNCTIONS.count(op) != 0) {
            out << onValues(eval, original, first, {}, true, NO_NEW_ZEROS.count(op) == 0);
            return true;
        }
    }
    // sum(S), sum(S, 1), sum(S, 2): sparse like S
    if (op == "sum" && first != nullptr && (nargs == 1 || nargs == 2)) {
        int dim = (first->dimensions().rows() == 1) ? 2 : 1;
        double requested = 0;
        if (nargs == 2) {
            if (!hostRealScalar(argIn[1], requested) || (requested != 1 && requested != 2)) {
                return false;
            }
            dim = (int)requested;
        }
        out << denseToSparse(GpuSparseSum(first, dim, false));
        return true;
    }
    // norm(S, 1), norm(S, inf), norm(S, 'fro'), and the 2-norm of a sparse vector
    if (op == "norm" && first != nullptr && (nargs == 1 || nargs == 2)) {
        Dimensions dims = first->dimensions();
        bool vector = dims.rows() == 1 || dims.columns() == 1;
        bool row = dims.rows() == 1;
        std::string kind = "2";
        if (nargs == 2) {
            double p = 0;
            if (argIn[1].isRowVectorCharacterArray()) {
                kind = argIn[1].asUtf8String();
                kind = (kind == "Inf") ? "inf" : kind;
            } else if (hostRealScalar(argIn[1], p)) {
                kind = (std::isinf(p) && p > 0) ? "inf" : (p == 1 ? "1" : (p == 2 ? "2" : "?"));
            } else {
                return false;
            }
        }
        if (vector && kind == "2") {
            kind = "fro";
        }
        ArrayOfVector args;
        if (kind == "1" || kind == "inf") {
            // absolute sums: of the columns (1) or rows (inf) of a matrix; for a vector, all its
            // absolute values summed (1) or each one apart (inf)
            int dim = 0;
            if (kind == "1") {
                dim = (vector && row) ? 2 : 1;
            } else {
                dim = (vector && row) ? 1 : 2;
            }
            args << GpuSparseSum(first, dim, true);
            out << single(gpuArrayMaxBuiltin(eval, 1, args));
            return true;
        }
        if (kind == "fro") {
            args << GpuSparseSquaredValues(first);
            ArrayOfVector total;
            total << single(gpuArraySumBuiltin(eval, 1, args));
            out << single(gpuArrayMath_sqrt(eval, 1, total));
            return true;
        }
        return false;
    }
    // diag(S, k) of a matrix: a sparse column
    if (op == "diag" && first != nullptr && (nargs == 1 || nargs == 2)) {
        Dimensions dims = first->dimensions();
        if (dims.rows() == 1 || dims.columns() == 1) {
            return false;
        }
        double k = 0;
        if (nargs == 2 && (!hostRealScalar(argIn[1], k) || k != std::floor(k))) {
            return false;
        }
        out << denseToSparse(GpuSparseDiagonal(first, (int64_t)k));
        return true;
    }
    // spfun(f, S)
    if (op == "spfun" && nargs == 2 && second != nullptr && argIn[0].isFunctionHandle()) {
        ArrayOfVector fn;
        fn << argIn[0];
        out << onValues(eval, gpuArrayArrayfunBuiltin, second, fn, false, true);
        return true;
    }
    if (nargs != 2) {
        return false;
    }
    // products and quotients by a scalar keep the pattern
    if ((op == "times" || op == "mtimes") && first != nullptr && isDenseScalar(argIn[1])) {
        out << onValues(eval, original, first, { argIn[1] }, true, true);
        return true;
    }
    if ((op == "times" || op == "mtimes") && second != nullptr && isDenseScalar(argIn[0])) {
        out << onValues(eval, original, second, { argIn[0] }, false, true);
        return true;
    }
    if (op == "rdivide" && first != nullptr && isDenseScalar(argIn[1])) {
        out << onValues(eval, original, first, { argIn[1] }, true, true);
        return true;
    }
    if (op == "ldivide" && second != nullptr && isDenseScalar(argIn[0])) {
        out << onValues(eval, original, second, { argIn[0] }, false, true);
        return true;
    }
    double exponent = 0;
    if (op == "power" && first != nullptr && hostRealScalar(argIn[1], exponent) && exponent > 0) {
        out << onValues(eval, original, first, { argIn[1] }, true, true);
        return true;
    }
    if (op == "mtimes" && first != nullptr && second == nullptr) {
        // S * X
        ArrayOf owner;
        GpuArrayObject* dense = deviceDense(argIn[1], owner);
        if (dense == nullptr) {
            return false;
        }
        out << GpuSparseTimesDense(first, dense);
        return true;
    }
    if (op == "mtimes" && second != nullptr && first == nullptr) {
        // X * S = (S.' * X.').'
        ArrayOf owner;
        GpuArrayObject* dense = deviceDense(argIn[0], owner);
        if (dense == nullptr) {
            return false;
        }
        ArrayOfVector x;
        x << (AsGpuArrayObject(argIn[0]) != nullptr ? argIn[0] : owner);
        ArrayOf xt = single(gpuArrayTransposeBuiltin(eval, 1, x));
        ArrayOf st = GpuSparseTranspose(second, false);
        ArrayOfVector product;
        product << GpuSparseTimesDense(AsGpuSparseArray(st), AsGpuArrayObject(xt));
        out << single(gpuArrayTransposeBuiltin(eval, 1, product));
        return true;
    }
    return false;
}
//=============================================================================
// element-wise functions of one argument: those with f(0) = 0 work on the stored values, the
// others on the dense form, their result made sparse again
const std::set<std::string> UNARY_ELEMENTWISE
    = { "cos", "cosh", "acos", "acosh", "exp", "log", "log2", "log10", "reallog", "realsqrt", "sec",
          "csc", "cot", "acot", "sech", "csch", "coth", "asec", "acsc", "asech", "acoth", "acsch",
          "sind", "cosd", "tand", "secd", "cscd", "cotd", "asind", "acosd", "atand", "asecd",
          "acscd", "acotd", "sinpi", "cospi", "erf", "erfc", "erfcx", "erfinv", "erfcinv", "gamma",
          "gammaln", "nextpow2", "angle", "isnan", "isinf", "isfinite", "not" };
// element-wise functions of two arguments
const std::set<std::string> BINARY_ELEMENTWISE
    = { "plus", "minus", "times", "rdivide", "ldivide", "power", "eq", "ne", "lt", "le", "gt", "ge",
          "and", "or", "xor", "max", "min", "mod", "rem", "atan2", "hypot", "realpow" };
// elements of a dense form made on the way
const uint64_t DENSE_LIMIT = (uint64_t)1 << 27;
std::map<std::string, bool> g_unaryKeepsZero;
//=============================================================================
std::wstring
wideName(const std::string& name)
{
    return std::wstring(name.begin(), name.end());
}
//=============================================================================
bool
isZeroScalar(const ArrayOf& value)
{
    if (value.isHandle() || value.isSparse() || !value.isScalar()
        || !(value.isNumeric() || value.isLogical())) {
        return false;
    }
    ArrayOf copy(value);
    if (copy.isComplex()) {
        copy.promoteType(NLS_DCOMPLEX);
        const double* parts = static_cast<const double*>(copy.dataPointer());
        return parts[0] == 0 && parts[1] == 0;
    }
    copy.promoteType(NLS_DOUBLE);
    return copy.asDoubleScalar() == 0;
}
//=============================================================================
// f(arguments) == 0, evaluated on the host
bool
keepsZero(Evaluator* eval, const std::string& op, const ArrayOfVector& hostArgs)
{
    ArrayOfVector result = gpuArrayHostFallback(eval, wideName(op), 1, hostArgs);
    return !result.empty() && isZeroScalar(result[0]);
}
//=============================================================================
// a host copy of a scalar (a dense gpuArray scalar is read back)
ArrayOf
hostScalar(const ArrayOf& value)
{
    GpuArrayObject* dense = AsGpuArrayObject(value);
    return dense != nullptr ? GatherGpuArray(dense) : value;
}
//=============================================================================
bool
denseForms(const ArrayOfVector& argIn, ArrayOfVector& dense)
{
    for (const ArrayOf& a : argIn) {
        GpuArrayObject* s = AsGpuSparseArray(a);
        ArrayOf uploaded;
        if (s == nullptr && isHostSparse(a)) {
            uploaded = GpuUploadSparse(a);
            s = AsGpuSparseArray(uploaded);
        }
        if (s == nullptr) {
            dense << a;
            continue;
        }
        Dimensions dims = s->dimensions();
        if ((uint64_t)dims.rows() * (uint64_t)dims.columns() > DENSE_LIMIT) {
            return false;
        }
        dense << GpuSparseToDense(s);
    }
    return true;
}
//=============================================================================
// the operation on the dense forms of the operands; sparseResult makes the result sparse again
bool
roundTrip(GpuBuiltinFunction original, Evaluator* eval, int nLhs, const ArrayOfVector& argIn,
    bool sparseResult, ArrayOfVector& out)
{
    ArrayOfVector dense;
    if (!denseForms(argIn, dense)) {
        return false;
    }
    ArrayOfVector result = original(eval, nLhs, dense);
    for (ArrayOf& value : result) {
        GpuArrayObject* d = AsGpuArrayObject(value);
        if (sparseResult && d != nullptr && d->dimensions().is2D() && !d->isRawIntStorage()
            && (d->underlyingType() == "single" || d->underlyingType() == "logical")) {
            value = GpuDenseToSparse(d);
        }
        out << value;
    }
    return true;
}
//=============================================================================
// an operand as a sparse gpuArray: a host sparse matrix or a dense array is sent to the device
GpuArrayObject*
asDeviceSparse(const ArrayOf& value, ArrayOf& owner)
{
    GpuArrayObject* s = AsGpuSparseArray(value);
    if (s != nullptr) {
        owner = value;
        return s;
    }
    if (isHostSparse(value)) {
        owner = GpuUploadSparse(value);
        return AsGpuSparseArray(owner);
    }
    ArrayOf denseOwner;
    GpuArrayObject* d = deviceDense(value, denseOwner);
    if (d == nullptr || d->isRawIntStorage() || !d->dimensions().is2D()
        || (d->underlyingType() != "single" && d->underlyingType() != "logical")) {
        return nullptr;
    }
    owner = GpuDenseToSparse(d);
    return AsGpuSparseArray(owner);
}
//=============================================================================
bool
hostInteger(const ArrayOf& value, double& number)
{
    ArrayOf host = hostScalar(value);
    return hostRealScalar(host, number) && number == std::floor(number);
}
//=============================================================================
bool
isSquare(GpuArrayObject* s)
{
    return s->dimensions().rows() == s->dimensions().columns();
}
//=============================================================================
bool
nativeSparseMore(const std::string& op, GpuBuiltinFunction original, Evaluator* eval, int nLhs,
    const ArrayOfVector& argIn, ArrayOfVector& out)
{
    size_t nargs = argIn.size();
    GpuArrayObject* first = nargs > 0 ? AsGpuSparseArray(argIn[0]) : nullptr;
    GpuArrayObject* second = nargs > 1 ? AsGpuSparseArray(argIn[1]) : nullptr;
    // S(r1:r2, c1:c2) from subsref
    if (op == "nelson.gpu.internal.sparseBlock" && first != nullptr && nargs == 5) {
        double r[4];
        for (int k = 0; k < 4; ++k) {
            if (!hostInteger(argIn[k + 1], r[k])) {
                return false;
            }
        }
        out << GpuSparseBlock(
            first, (indexType)(r[0] - 1), (indexType)r[1], (indexType)(r[2] - 1), (indexType)r[3]);
        return true;
    }
    // concatenation: every operand made sparse on the device
    if (op == "horzcat" || op == "vertcat" || op == "cat") {
        bool vertical = (op == "vertcat");
        size_t start = 0;
        if (op == "cat") {
            double dim = 0;
            if (nargs < 1 || !hostInteger(argIn[0], dim) || (dim != 1 && dim != 2)) {
                return false;
            }
            vertical = (dim == 1);
            start = 1;
        }
        ArrayOf accumulated;
        bool have = false;
        for (size_t k = start; k < nargs; ++k) {
            const ArrayOf& a = argIn[k];
            if (!a.isHandle() && a.isEmpty() && a.dimensions().rows() == 0
                && a.dimensions().columns() == 0) {
                continue;
            }
            ArrayOf owner;
            GpuArrayObject* s = asDeviceSparse(a, owner);
            if (s == nullptr) {
                return false;
            }
            if (!have) {
                accumulated = owner;
                have = true;
            } else {
                accumulated = GpuSparseConcat(AsGpuSparseArray(accumulated), s, vertical);
            }
        }
        if (!have) {
            return false;
        }
        out << accumulated;
        return true;
    }
    if (op == "kron" && nargs == 2 && nLhs <= 1) {
        ArrayOf ownerA, ownerB;
        GpuArrayObject* a = asDeviceSparse(argIn[0], ownerA);
        GpuArrayObject* b = asDeviceSparse(argIn[1], ownerB);
        ArrayOf result;
        if (a == nullptr || b == nullptr || !GpuSparseKron(a, b, result)) {
            return false;
        }
        out << result;
        return true;
    }
    if (first == nullptr && second == nullptr) {
        return false;
    }
    // A * B, both sparse
    if (op == "mtimes" && nargs == 2 && first != nullptr && second != nullptr) {
        ArrayOf result;
        if (!GpuSparseTimesSparse(first, second, result)) {
            return false;
        }
        out << result;
        return true;
    }
    if (first != nullptr && nLhs <= 1) {
        Dimensions dims = first->dimensions();
        // tril(S, k), triu(S, k)
        if ((op == "tril" || op == "triu") && (nargs == 1 || nargs == 2)) {
            double k = 0;
            if (nargs == 2 && !hostInteger(argIn[1], k)) {
                return false;
            }
            int64_t far = (int64_t)1 << 40;
            out << (op == "tril" ? GpuSparseBand(first, -far, (int64_t)k)
                                 : GpuSparseBand(first, (int64_t)k, far));
            return true;
        }
        if ((op == "isdiag" || op == "istril" || op == "istriu") && nargs == 1) {
            uint64_t lower = 0, upper = 0;
            GpuSparseBandwidth(first, lower, upper);
            bool answer = (op == "isdiag") ? (lower == 0 && upper == 0)
                : (op == "istril")         ? upper == 0
                                           : lower == 0;
            out << ArrayOf::logicalScalar(answer);
            return true;
        }
        if (op == "isbanded" && nargs == 3) {
            double lo = 0, up = 0;
            if (!hostInteger(argIn[1], lo) || !hostInteger(argIn[2], up) || lo < 0 || up < 0) {
                return false;
            }
            uint64_t lower = 0, upper = 0;
            GpuSparseBandwidth(first, lower, upper);
            out << ArrayOf::logicalScalar((double)lower <= lo && (double)upper <= up);
            return true;
        }
        if ((op == "issymmetric" || op == "ishermitian") && nargs == 1) {
            bool answer = false;
            if (isSquare(first)) {
                ArrayOf t = GpuSparseTranspose(first, op == "ishermitian");
                ArrayOf difference = GpuSparseAdd(first, AsGpuSparseArray(t), 1.0, -1.0);
                answer = GpuSparseCount(AsGpuSparseArray(difference)) == 0;
            }
            out << ArrayOf::logicalScalar(answer);
            return true;
        }
        if (op == "spones" && nargs == 1) {
            out << GpuSparseOnes(first);
            return true;
        }
        if (op == "trace" && nargs == 1) {
            if (!isSquare(first)) {
                return false;
            }
            ArrayOfVector diagonal;
            diagonal << GpuSparseDiagonal(first, 0);
            out << single(gpuArraySumBuiltin(eval, 1, diagonal));
            return true;
        }
        if (op == "reshape" && (nargs == 2 || nargs == 3)) {
            double m = -1, n = -1;
            uint64_t total = (uint64_t)dims.rows() * (uint64_t)dims.columns();
            if (nargs == 2) {
                ArrayOf size = hostScalar(argIn[1]);
                if (size.isHandle() || !size.isNumeric() || size.elementCount() != 2) {
                    return false;
                }
                size.promoteType(NLS_DOUBLE);
                const double* values = static_cast<const double*>(size.dataPointer());
                m = values[0];
                n = values[1];
            } else {
                if (!argIn[1].isEmpty() && !hostInteger(argIn[1], m)) {
                    return false;
                }
                if (!argIn[2].isEmpty() && !hostInteger(argIn[2], n)) {
                    return false;
                }
                if (argIn[1].isEmpty() && n > 0) {
                    m = (double)(total / (uint64_t)n);
                }
                if (argIn[2].isEmpty() && m > 0) {
                    n = (double)(total / (uint64_t)m);
                }
            }
            if (m < 0 || n < 0 || m != std::floor(m) || n != std::floor(n)) {
                return false;
            }
            out << GpuSparseReshape(first, (indexType)m, (indexType)n);
            return true;
        }
        // max(S), max(S, [], dim), max(S, [], 'all'): sparse like S; real values only
        bool reduction = (op == "max" || op == "min")
            && (nargs == 1 || (nargs == 3 && argIn[1].isEmpty() && !argIn[1].isHandle()));
        if (reduction && !first->isComplex() && dims.rows() > 0 && dims.columns() > 0) {
            bool largest = (op == "max");
            int dim = (dims.rows() == 1) ? 2 : 1;
            bool all = false;
            if (nargs == 3) {
                double requested = 0;
                if (argIn[2].isRowVectorCharacterArray() && argIn[2].asUtf8String() == "all") {
                    all = true;
                } else if (hostInteger(argIn[2], requested) && (requested == 1 || requested == 2)) {
                    dim = (int)requested;
                } else {
                    return false;
                }
            }
            if (all) {
                ArrayOfVector lanes;
                lanes << GpuSparseExtremes(first, 2, largest);
                ArrayOf value = single(largest ? gpuArrayMaxBuiltin(eval, 1, lanes)
                                               : gpuArrayMinBuiltin(eval, 1, lanes));
                out << denseToSparse(value);
            } else {
                out << denseToSparse(GpuSparseExtremes(first, dim, largest));
            }
            return true;
        }
    }
    // [smallest, largest] = bounds(S)
    if (op == "bounds" && first != nullptr && nargs == 1 && nLhs <= 2 && !first->isComplex()) {
        Dimensions dims = first->dimensions();
        if (dims.rows() > 0 && dims.columns() > 0) {
            // along the first dimension that is not 1, like min and max
            int dim = (dims.rows() == 1) ? 2 : 1;
            out << denseToSparse(GpuSparseExtremes(first, dim, false));
            out << denseToSparse(GpuSparseExtremes(first, dim, true));
            return true;
        }
    }
    // element-wise function of one argument
    if (UNARY_ELEMENTWISE.count(op) != 0 && nargs == 1 && first != nullptr && nLhs <= 1) {
        auto known = g_unaryKeepsZero.find(op);
        bool kept = false;
        if (known == g_unaryKeepsZero.end()) {
            ArrayOfVector zero;
            zero << ArrayOf::doubleScalar(0);
            kept = keepsZero(eval, op, zero);
            g_unaryKeepsZero[op] = kept;
        } else {
            kept = known->second;
        }
        if (kept) {
            out << onValues(eval, original, first, {}, true, true);
            return true;
        }
        return roundTrip(original, eval, nLhs, argIn, true, out);
    }
    // element-wise function of two arguments
    if (BINARY_ELEMENTWISE.count(op) != 0 && nargs == 2 && nLhs <= 1) {
        bool additive = (op == "plus" || op == "minus");
        if (first != nullptr && second != nullptr) {
            Dimensions da = first->dimensions();
            Dimensions db = second->dimensions();
            bool same = da.rows() == db.rows() && da.columns() == db.columns();
            bool real = !first->isComplex() && !second->isComplex();
            if (same && additive) {
                out << GpuSparseAdd(first, second, 1.0, op == "plus" ? 1.0 : -1.0);
                return true;
            }
            if (same && op == "times") {
                out << GpuSparseCombine(first, second, 1);
                return true;
            }
            if (same && real && (op == "max" || op == "min")) {
                out << GpuSparseCombine(first, second, op == "max" ? 2 : 3);
                return true;
            }
            return roundTrip(original, eval, nLhs, argIn, true, out);
        }
        GpuArrayObject* sparse = first != nullptr ? first : second;
        bool sparseFirst = first != nullptr;
        const ArrayOf& other = sparseFirst ? argIn[1] : argIn[0];
        if (!additive && isDenseScalar(other)) {
            ArrayOf c = hostScalar(other);
            NelsonType cls = c.dataClass();
            bool floating = cls == NLS_DOUBLE || cls == NLS_SINGLE || cls == NLS_DCOMPLEX
                || cls == NLS_SCOMPLEX || cls == NLS_LOGICAL;
            ArrayOfVector test;
            if (sparseFirst) {
                test << ArrayOf::doubleScalar(0) << c;
            } else {
                test << c << ArrayOf::doubleScalar(0);
            }
            if (floating && keepsZero(eval, op, test)) {
                out << onValues(eval, original, sparse, { other }, sparseFirst, true);
                return true;
            }
        }
        // a sparse matrix and a dense one: plus and minus give a dense result
        return roundTrip(original, eval, nLhs, argIn, !additive, out);
    }
    return false;
}
//=============================================================================
bool
nativeSparse(const std::string& op, GpuBuiltinFunction original, Evaluator* eval, int nLhs,
    const ArrayOfVector& argIn, ArrayOfVector& out)
{
    return nativeSparseBasic(op, original, eval, nLhs, argIn, out)
        || nativeSparseMore(op, original, eval, nLhs, argIn, out);
}
//=============================================================================
std::set<std::string> g_hostWarned;
//=============================================================================
} // namespace
//=============================================================================
bool
Nelson::GpuEngineGateway::gpuArgumentsHoldSparse(const ArrayOfVector& argIn)
{
    for (const ArrayOf& value : argIn) {
        if (value.isHandle()) {
            if (AsGpuSparseArray(value) != nullptr) {
                return true;
            }
        } else if (value.isSparse()) {
            return true;
        }
    }
    return false;
}
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::gpuSparseCall(
    void* entry, GpuBuiltinFunction original, Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    std::string name = gpuGatewayEntryName(entry);
    bool overload = name.rfind(OVERLOAD_PREFIX, 0) == 0;
    std::string op = overload ? name.substr(OVERLOAD_PREFIX.size()) : name;
    ArrayOfVector out;
    if (nativeSparse(op, original, eval, nLhs, argIn, out)) {
        return out;
    }
    bool deviceSparseArgument = false;
    for (const ArrayOf& value : argIn) {
        deviceSparseArgument = deviceSparseArgument || AsGpuSparseArray(value) != nullptr;
    }
    if (!deviceSparseArgument) {
        if (!overload) {
            // a host sparse matrix given to an internal builtin: the call as before
            return original(eval, nLhs, argIn);
        }
        // a host sparse matrix with a gpuArray: the sparse form of the operation on the device
        ArrayOfVector moved;
        for (const ArrayOf& value : argIn) {
            moved << (isHostSparse(value) ? GpuUploadSparse(value) : value);
        }
        if (nativeSparse(op, original, eval, nLhs, moved, out)) {
            return out;
        }
    } else if (!overload) {
        Error(L"Nelson:gpuArray:sparseUnsupported",
            L"gpuArray: this operation does not take a sparse gpuArray.");
    }
    std::wstring wideOp(op.begin(), op.end());
    if (g_hostWarned.insert(op).second) {
        Warning(std::wstring(L"Nelson:gpuArray:sparseOnHost"),
            std::wstring(L"gpuArray: %s of a sparse matrix runs on the host."), wideOp);
    }
    return gpuArrayHostFallback(eval, wideOp, nLhs, argIn);
}
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::gpuArrayIssparseBuiltin(
    Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    // reached for dense arguments only: a sparse one is answered by gpuSparseCall
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 1);
    ArrayOfVector retval;
    retval << ArrayOf::logicalScalar(false);
    return retval;
}
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::gpuArraySparseBuiltin(
    Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    nargoutcheck(nLhs, 0, 1);
    if (argIn.size() == 1) {
        GpuArrayObject* dense = AsGpuArrayObject(argIn[0]);
        if (dense != nullptr) {
            ArrayOfVector retval;
            retval << GpuDenseToSparse(dense);
            return retval;
        }
    }
    // sparse(i, j, v), sparse(i, j, v, m, n), sparse(i, j, v, m, n, nz): built on the device
    size_t nargs = argIn.size();
    if (nargs == 3 || nargs == 5 || nargs == 6) {
        ArrayOf owners[3];
        GpuArrayObject* parts[3] = { nullptr, nullptr, nullptr };
        bool ok = true;
        for (int k = 0; k < 3 && ok; ++k) {
            parts[k] = deviceDense(argIn[k], owners[k]);
            ok = parts[k] != nullptr && !parts[k]->isRawIntStorage() && !argIn[k].isSparse()
                && parts[k]->underlyingType() == "single";
        }
        double m = 0, n = 0;
        if (ok && nargs >= 5) {
            ok = hostInteger(argIn[3], m) && hostInteger(argIn[4], n) && m >= 0 && n >= 0;
        } else if (ok) {
            for (int k = 0; k < 2; ++k) {
                double extent = 0;
                if (parts[k]->elementCount() > 0) {
                    ArrayOfVector index;
                    index << (owners[k].isEmpty() ? argIn[k] : owners[k]);
                    ArrayOf largest = hostScalar(gpuArrayMaxBuiltin(eval, 1, index)[0]);
                    ok = ok && hostRealScalar(largest, extent);
                }
                (k == 0 ? m : n) = extent;
            }
        }
        if (ok) {
            ArrayOfVector retval;
            retval << GpuSparseFromTriplets(
                parts[0], parts[1], parts[2], (indexType)m, (indexType)n);
            return retval;
        }
    }
    // the other forms: built on the host, sent back to the device
    ArrayOfVector retval = gpuArrayHostFallback(eval, L"sparse", nLhs, argIn);
    return retval;
}
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::gpuArrayNonzerosBuiltin(
    Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    return gpuArrayHostFallback(eval, L"nonzeros", nLhs, argIn);
}
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::gpuArrayNnzBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    // reached for dense arguments only (nnz.m asks it for sparse ones)
    Error(L"Nelson:gpuArray:notSparse", L"gpuArray: sparse gpuArray expected.");
    return {};
}
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::gpuArraySparseBlockBuiltin(
    Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    // reached for dense arguments only: a sparse one is answered by gpuSparseCall (the message
    // differs from the other entries so that the linker keeps this function apart: the gateway
    // finds an entry by its address)
    Error(L"Nelson:gpuArray:notSparse:blockExtraction",
        L"gpuArray: block extraction needs a sparse gpuArray.");
    return {};
}
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::gpuArrayFullBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 1);
    ArrayOfVector retval;
    retval << argIn[0];
    return retval;
}
//=============================================================================
