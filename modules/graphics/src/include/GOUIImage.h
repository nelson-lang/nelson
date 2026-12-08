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
#include "GOUIComponent.h"
//=============================================================================
namespace Nelson {
//=============================================================================
class NLSGRAPHICS_IMPEXP GOUIImage : public GOUIComponent
{
public:
    //=============================================================================
    GOUIImage();
    ~GOUIImage() override = default;
    //=============================================================================
    std::wstring
    getType() override;
    //=============================================================================
    std::string
    getClassName() override;
    //=============================================================================
    // ImageSource as a browser image address: a data URL for a file, the address
    // itself for a web image, empty for a pixel matrix or a missing file.
    std::string
    imageSourceUrl();
    //=============================================================================
private:
    //=============================================================================
    void
    constructProperties();
    void
    setupDefaults();
    //=============================================================================
    std::wstring cachedSource;
    long long cachedStamp = -1;
    std::string cachedUrl;
    //=============================================================================
};
//=============================================================================
// An image file as a data URL; empty when it cannot be read.
NLSGRAPHICS_IMPEXP std::string
imageFileDataUrl(const std::wstring& path);
//=============================================================================
} // namespace Nelson
//=============================================================================
