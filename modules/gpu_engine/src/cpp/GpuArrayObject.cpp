//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GpuArrayObject.hpp"
#include "GpuContext.hpp"
#include "GpuFusion.hpp"
#include "GpuSparse.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
GpuArrayObject::GpuArrayObject(
    WGPUBuffer buffer, const Dimensions& dims, const std::string& underlyingType, bool complex)
    : HandleGenericObject(NLS_HANDLE_GPUARRAY_CATEGORY_STR, this, false)
    , m_value(std::make_shared<GpuValue>(
          buffer, GpuContext::getInstance()->deviceGeneration(), (uint64_t)dims.elementCount()))
    , m_dimensions(dims)
    , m_underlyingType(underlyingType)
    , m_complex(complex)
{
}
//=============================================================================
GpuArrayObject::GpuArrayObject(std::shared_ptr<GpuValue> value, const Dimensions& dims,
    const std::string& underlyingType, bool complex)
    : HandleGenericObject(NLS_HANDLE_GPUARRAY_CATEGORY_STR, this, false)
    , m_value(std::move(value))
    , m_dimensions(dims)
    , m_underlyingType(underlyingType)
    , m_complex(complex)
{
    if (m_value != nullptr && m_value->isPending()) {
        GpuFusionRegister(this);
        m_registered = true;
    }
}
//=============================================================================
GpuArrayObject::GpuArrayObject(std::shared_ptr<GpuSparseData> sparse, const Dimensions& dims,
    const std::string& underlyingType, bool complex)
    : HandleGenericObject(NLS_HANDLE_GPUARRAY_CATEGORY_STR, this, false)
    , m_sparse(std::move(sparse))
    , m_dimensions(dims)
    , m_underlyingType(underlyingType)
    , m_complex(complex)
{
}
//=============================================================================
GpuArrayObject::~GpuArrayObject() { releaseBuffer(); }
//=============================================================================
WGPUBuffer
GpuArrayObject::buffer() const
{
    if (m_value == nullptr) {
        return nullptr;
    }
    WGPUBuffer buffer = m_value->buffer();
    if (m_registered) {
        GpuFusionUnregister(const_cast<GpuArrayObject*>(this));
        m_registered = false;
    }
    return buffer;
}
//=============================================================================
bool
GpuArrayObject::isPending() const
{
    return m_value != nullptr && m_value->isPending();
}
//=============================================================================
void
GpuArrayObject::onDelete(Evaluator* eval)
{
    releaseBuffer();
}
//=============================================================================
void
GpuArrayObject::releaseBuffer()
{
    if (m_registered) {
        GpuFusionUnregister(this);
        m_registered = false;
    }
    // the buffer goes back to the pool when no other view of it is left
    m_value.reset();
    m_sparse.reset();
}
//=============================================================================
GpuArrayObject*
GpuArrayObject::view(GpuArrayObject* source, const Dimensions& dims)
{
    return new GpuArrayObject(source->m_value, dims, source->underlyingType(), source->isComplex());
}
//=============================================================================
GpuArrayObject*
AsGpuArrayObject(const ArrayOf& value)
{
    if (!value.isHandle() || !value.isScalar()) {
        return nullptr;
    }
    HandleGenericObject* genericObject = value.asHandleScalar();
    if (genericObject == nullptr
        || genericObject->categoryName() != NLS_HANDLE_GPUARRAY_CATEGORY_STR) {
        return nullptr;
    }
    GpuArrayObject* gpuObject = static_cast<GpuArrayObject*>(genericObject);
    return gpuObject->isSparse() ? nullptr : gpuObject;
}
//=============================================================================
GpuArrayObject*
AsGpuSparseArray(const ArrayOf& value)
{
    if (!value.isHandle() || !value.isScalar()) {
        return nullptr;
    }
    HandleGenericObject* genericObject = value.asHandleScalar();
    if (genericObject == nullptr
        || genericObject->categoryName() != NLS_HANDLE_GPUARRAY_CATEGORY_STR) {
        return nullptr;
    }
    GpuArrayObject* gpuObject = static_cast<GpuArrayObject*>(genericObject);
    return gpuObject->isSparse() ? gpuObject : nullptr;
}
//=============================================================================
bool
GpuIntegerUnderlyingType(const std::string& underlyingType, NelsonType& hostClass,
    std::string& wgslLo, std::string& wgslHi)
{
    if (underlyingType == "int8") {
        hostClass = NLS_INT8;
        wgslLo = "-128.0";
        wgslHi = "127.0";
        return true;
    }
    if (underlyingType == "uint8") {
        hostClass = NLS_UINT8;
        wgslLo = "0.0";
        wgslHi = "255.0";
        return true;
    }
    if (underlyingType == "int16") {
        hostClass = NLS_INT16;
        wgslLo = "-32768.0";
        wgslHi = "32767.0";
        return true;
    }
    if (underlyingType == "uint16") {
        hostClass = NLS_UINT16;
        wgslLo = "0.0";
        wgslHi = "65535.0";
        return true;
    }
    return false;
}
//=============================================================================
static bool
gpuIsIntegerType(const std::string& underlyingType)
{
    NelsonType hostClass = NLS_SINGLE;
    std::string lo, hi;
    return GpuIntegerUnderlyingType(underlyingType, hostClass, lo, hi);
}
//=============================================================================
std::string
GpuIntegerResultType(GpuArrayObject* a, GpuArrayObject* b)
{
    std::string ta = a->underlyingType();
    std::string tb = b->underlyingType();
    bool ia = gpuIsIntegerType(ta);
    bool ib = gpuIsIntegerType(tb);
    if (ia && ib) {
        if (ta != tb) {
            Error(L"Nelson:gpuArray:integerTypeMismatch", L"Integer types must match.");
        }
        return ta;
    }
    if (ia) {
        return ta;
    }
    if (ib) {
        return tb;
    }
    return "";
}
//=============================================================================
std::string
GpuSaturateExpr(const std::string& expr, const std::string& intType)
{
    NelsonType hostClass = NLS_SINGLE;
    std::string lo, hi;
    GpuIntegerUnderlyingType(intType, hostClass, lo, hi);
    std::string rounded = "(sign(" + expr + ") * floor(abs(" + expr + ") + 0.5))";
    return "clamp(" + rounded + ", " + lo + ", " + hi + ")";
}
//=============================================================================
} // namespace Nelson
//=============================================================================
