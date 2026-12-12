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
#include "OverloadName.hpp"
#include "activecontour_kernelBuiltin.hpp"
#include "bwmorph_kernelBuiltin.hpp"
#include "imgaussfilt3_kernelBuiltin.hpp"
#include "imresize3_kernelBuiltin.hpp"
#include "ip_regional_minima_2dBuiltin.hpp"
#include "imwarp3d_kernelBuiltin.hpp"
#include "imwarp_kernelBuiltin.hpp"
#include "watershed_kernelBuiltin.hpp"
#include "bwconncompBuiltin.hpp"
#include "imfilterBuiltin.hpp"
#include "imgaussfiltBuiltin.hpp"
#include "imdilateBuiltin.hpp"
#include "imerodeBuiltin.hpp"
#include "imrotateBuiltin.hpp"
#include "imresizeBuiltin.hpp"
#include "medfilt2Builtin.hpp"
#include "regionpropsBuiltin.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
const std::wstring gatewayName = L"image_processing";
//=============================================================================
static const nlsGateway gateway[] = {
    { "nelson.image.internal.activecontourKernel",
        (ptrBuiltin)Nelson::ImageProcessingGateway::activecontour_kernelBuiltin, 1, 6,
        CPP_BUILTIN },
    { "nelson.image.internal.bwmorphKernel",
        (ptrBuiltin)Nelson::ImageProcessingGateway::bwmorph_kernelBuiltin, 1, 3, CPP_BUILTIN },
    { "nelson.image.internal.imgaussfilt3Kernel",
        (ptrBuiltin)Nelson::ImageProcessingGateway::imgaussfilt3_kernelBuiltin, 1, 4, CPP_BUILTIN },
    { "nelson.image.internal.imresize3Kernel",
        (ptrBuiltin)Nelson::ImageProcessingGateway::imresize3_kernelBuiltin, 1, 3, CPP_BUILTIN },
    { "nelson.image.internal.imwarpKernel",
        (ptrBuiltin)Nelson::ImageProcessingGateway::imwarp_kernelBuiltin, 1, 9, CPP_BUILTIN },
    { "nelson.image.internal.imwarp3dKernel",
        (ptrBuiltin)Nelson::ImageProcessingGateway::imwarp3d_kernelBuiltin, 1, 9, CPP_BUILTIN },
    { "nelson.image.internal.regionalMinima2d",
        (ptrBuiltin)Nelson::ImageProcessingGateway::ip_regional_minima_2dBuiltin, 1, 2,
        CPP_BUILTIN },
    { "nelson.image.internal.watershedKernel",
        (ptrBuiltin)Nelson::ImageProcessingGateway::watershed_kernelBuiltin, 1, 2, CPP_BUILTIN },
    { "bwconncomp", (ptrBuiltin)Nelson::ImageProcessingGateway::bwconncompBuiltin, 1, -1,
        CPP_BUILTIN },
    { "imdilate", (ptrBuiltin)Nelson::ImageProcessingGateway::imdilateBuiltin, 1, -1, CPP_BUILTIN },
    { "imerode", (ptrBuiltin)Nelson::ImageProcessingGateway::imerodeBuiltin, 1, -1, CPP_BUILTIN },
    { "imfilter", (ptrBuiltin)Nelson::ImageProcessingGateway::imfilterBuiltin, 1, -1, CPP_BUILTIN },
    { "imgaussfilt", (ptrBuiltin)Nelson::ImageProcessingGateway::imgaussfiltBuiltin, 1, -1,
        CPP_BUILTIN },
    { "imrotate", (ptrBuiltin)Nelson::ImageProcessingGateway::imrotateBuiltin, 1, 2, CPP_BUILTIN },
    { "imresize", (ptrBuiltin)Nelson::ImageProcessingGateway::imresizeBuiltin, 1, 2, CPP_BUILTIN },
    { "medfilt2", (ptrBuiltin)Nelson::ImageProcessingGateway::medfilt2Builtin, 1, -1, CPP_BUILTIN },
    { "regionprops", (ptrBuiltin)Nelson::ImageProcessingGateway::regionpropsBuiltin, 1, -1,
        CPP_BUILTIN },
};
//=============================================================================
NLS_GATEWAY_FUNC(gateway)
//=============================================================================
NLS_GATEWAY_REMOVE(gateway)
//=============================================================================
