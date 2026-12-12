//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "NelsonGateway.hpp"
#include "sort_edgesBuiltin.hpp"
#include "queryBuiltin.hpp"
#include "hierarchyBuiltin.hpp"
#include "layoutBuiltin.hpp"
#include "searchBuiltin.hpp"
#include "componentsBuiltin.hpp"
#include "flowBuiltin.hpp"
#include "sparse_patternBuiltin.hpp"
#include "structureBuiltin.hpp"
#include "shortestBuiltin.hpp"
#include "minspantreeBuiltin.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
const std::wstring gatewayName = L"graph_algorithms";
//=============================================================================
static const nlsGateway gateway[] = {
    { "nelson.graph_algorithms.internal.sort_edges",
        (ptrBuiltin)Nelson::GraphAlgorithmsGateway::sort_edgesBuiltin, 3, 3 },
    { "nelson.graph_algorithms.internal.query",
        (ptrBuiltin)Nelson::GraphAlgorithmsGateway::queryBuiltin, 2, 7 },
    { "nelson.graph_algorithms.internal.hierarchy",
        (ptrBuiltin)Nelson::GraphAlgorithmsGateway::hierarchyBuiltin, 1, 4 },
    { "nelson.graph_algorithms.internal.layout",
        (ptrBuiltin)Nelson::GraphAlgorithmsGateway::layoutBuiltin, 5, -1 },
    { "nelson.graph_algorithms.internal.search",
        (ptrBuiltin)Nelson::GraphAlgorithmsGateway::searchBuiltin, 5, 8 },
    { "nelson.graph_algorithms.internal.components",
        (ptrBuiltin)Nelson::GraphAlgorithmsGateway::componentsBuiltin, 2, -1 },
    { "nelson.graph_algorithms.internal.flow",
        (ptrBuiltin)Nelson::GraphAlgorithmsGateway::flowBuiltin, 3, -1 },
    { "nelson.graph_algorithms.internal.structure",
        (ptrBuiltin)Nelson::GraphAlgorithmsGateway::structureBuiltin, 3, -1 },
    { "nelson.graph_algorithms.internal.sparse_pattern",
        (ptrBuiltin)Nelson::GraphAlgorithmsGateway::sparse_patternBuiltin, 6, -1 },
    { "nelson.graph_algorithms.internal.shortest",
        (ptrBuiltin)Nelson::GraphAlgorithmsGateway::shortestBuiltin, 3, 8 },
    { "nelson.graph_algorithms.internal.minspantree",
        (ptrBuiltin)Nelson::GraphAlgorithmsGateway::minspantreeBuiltin, 2, 7 },
};
//=============================================================================
NLS_GATEWAY_FUNC(gateway)
//=============================================================================
NLS_GATEWAY_REMOVE(gateway)
//=============================================================================
