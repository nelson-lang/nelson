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
#pragma warning(disable : 4190)
#endif
//=============================================================================
#include "NelsonGateway.hpp"
#include "nflow_sspBuiltins.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
const std::wstring gatewayName = L"nflow_ssp";
//=============================================================================
static const nlsGateway gateway[] = {
    { "__nflow_ssp_xmlread__", (ptrBuiltin)Nelson::NFlowSspGateway::nflow_ssp_xmlreadBuiltin, 1,
        1 },
    { "__nflow_ssp_xmlparse__", (ptrBuiltin)Nelson::NFlowSspGateway::nflow_ssp_xmlparseBuiltin, 1,
        1 },
    { "__nflow_ssp_xmlwrite__", (ptrBuiltin)Nelson::NFlowSspGateway::nflow_ssp_xmlwriteBuiltin, 1,
        2 },
    { "__nflow_ssp_xsdvalidate__",
        (ptrBuiltin)Nelson::NFlowSspGateway::nflow_ssp_xsdvalidateBuiltin, 2, 2 },
};
//=============================================================================
NLS_GATEWAY_FUNC(gateway)
//=============================================================================
NLS_GATEWAY_REMOVE(gateway)
//=============================================================================
