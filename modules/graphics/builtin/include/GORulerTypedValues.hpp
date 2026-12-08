//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#pragma once
//=============================================================================
#include <string>
#include "ArrayOf.hpp"
#include "Evaluator.hpp"
#include "GraphicsObject.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
// A data or limits property shown along an axis of datetime, duration or categorical
// values is stored as numbers (serial days, the unit of the axis, category codes) and
// read and written as values of that type.
//=============================================================================
// The value get returns for the stored numbers; the numbers themselves on any other axis.
ArrayOf
rulerTypedPropertyValue(
    Evaluator* eval, GraphicsObject* fp, const std::wstring& propname, const ArrayOf& value);
//=============================================================================
// The numbers stored for a value given to set; the value itself when it is already numeric
// or when the axis shows plain numbers.
ArrayOf
rulerNumericPropertyValue(
    Evaluator* eval, GraphicsObject* fp, const std::wstring& propname, const ArrayOf& value);
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
