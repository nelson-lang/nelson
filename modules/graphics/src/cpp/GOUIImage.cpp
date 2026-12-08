//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOUIImage.h"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOAlignHorizProperty.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOCallbackProperty.hpp"
#include "GOColorProperty.hpp"
#include "GORestrictedStringProperty.hpp"
#include "GOStringProperty.hpp"
#include "WebFigureBinary.hpp"
#include "characters_encoding.hpp"
#include <algorithm>
#include <cwctype>
#include <filesystem>
#include <fstream>
#include <iterator>
#include <vector>
//=============================================================================
namespace Nelson {
//=============================================================================
static void
setNoneBackground(GraphicsObject* go);
static std::string
imageMimeType(const std::filesystem::path& filePath);
//=============================================================================
GOUIImage::GOUIImage()
{
    constructProperties();
    setupDefaults();
}
//=============================================================================
std::wstring
GOUIImage::getType()
{
    return GO_PROPERTY_VALUE_UIIMAGE_STR;
}
//=============================================================================
std::string
GOUIImage::getClassName()
{
    return GO_CLASS_NAME_UI_IMAGE_STR;
}
//=============================================================================
void
GOUIImage::constructProperties()
{
    registerUIComponentCommonProperties(false, true);
    registerProperty(new GOArrayOfProperty, GO_IMAGE_SOURCE_PROPERTY_NAME_STR);
    registerProperty(new GORestrictedStringProperty({ L"fit", L"fill", GO_PROPERTY_VALUE_NONE_STR,
                         L"scaledown", L"scaleup", L"stretch" }),
        GO_SCALE_METHOD_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_IMAGE_CLICKED_FCN_PROPERTY_NAME_STR);
    registerProperty(new GOAlignHorizProperty, GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR);
    registerProperty(new GORestrictedStringProperty({ GO_PROPERTY_VALUE_CENTER_STR,
                         GO_PROPERTY_VALUE_TOP_STR, GO_PROPERTY_VALUE_BOTTOM_STR }),
        GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_URL_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_ALT_TEXT_PROPERTY_NAME_STR);
    sortProperties();
}
//=============================================================================
void
GOUIImage::setupDefaults()
{
    setupUIComponentCommonDefaults(100, 100, 100, 100, false, true);
    GOArrayOfProperty* source
        = static_cast<GOArrayOfProperty*>(findProperty(GO_IMAGE_SOURCE_PROPERTY_NAME_STR));
    source->data(ArrayOf::characterArray(L""));
    setRestrictedStringDefault(GO_SCALE_METHOD_PROPERTY_NAME_STR, L"fit");
    setRestrictedStringDefault(
        GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_CENTER_STR);
    setRestrictedStringDefault(
        GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_CENTER_STR);
    setStringDefault(GO_URL_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_ALT_TEXT_PROPERTY_NAME_STR, L"");
    setNoneBackground(this);
}
//=============================================================================
std::string
GOUIImage::imageSourceUrl()
{
    ArrayOf source = findArrayOfProperty(GO_IMAGE_SOURCE_PROPERTY_NAME_STR);
    if (!(source.isRowVectorCharacterArray() || source.isScalarStringArray())) {
        return std::string();
    }
    const std::wstring path = source.asWideString();
    if (path.empty()) {
        return std::string();
    }
    if (path.rfind(L"http://", 0) == 0 || path.rfind(L"https://", 0) == 0
        || path.rfind(L"data:", 0) == 0) {
        return wstring_to_utf8(path);
    }
    std::error_code ec;
    const std::filesystem::path filePath(path);
    const auto writeTime = std::filesystem::last_write_time(filePath, ec);
    if (ec) {
        return std::string();
    }
    const long long stamp = static_cast<long long>(writeTime.time_since_epoch().count());
    if (path == cachedSource && stamp == cachedStamp) {
        return cachedUrl;
    }
    cachedSource = path;
    cachedStamp = stamp;
    cachedUrl = imageFileDataUrl(path);
    return cachedUrl;
}
//=============================================================================
std::string
imageFileDataUrl(const std::wstring& path)
{
    const std::filesystem::path filePath(path);
    std::ifstream stream(filePath, std::ios::binary);
    if (!stream) {
        return std::string();
    }
    std::vector<char> bytes(
        (std::istreambuf_iterator<char>(stream)), std::istreambuf_iterator<char>());
    return "data:" + imageMimeType(filePath) + ";base64,"
        + webFigureBase64Encode(bytes.data(), bytes.size());
}
//=============================================================================
static void
setNoneBackground(GraphicsObject* go)
{
    auto* background
        = static_cast<GOColorProperty*>(go->findProperty(GO_BACKGROUND_COLOR_PROPERTY_NAME_STR));
    background->set(ArrayOf::characterArray(GO_PROPERTY_VALUE_NONE_STR));
    background->clearModified();
}
//=============================================================================
static std::string
imageMimeType(const std::filesystem::path& filePath)
{
    std::wstring extension = filePath.extension().wstring();
    std::transform(extension.begin(), extension.end(), extension.begin(), ::towlower);
    if (extension == L".jpg" || extension == L".jpeg") {
        return "image/jpeg";
    }
    if (extension == L".gif") {
        return "image/gif";
    }
    if (extension == L".svg") {
        return "image/svg+xml";
    }
    if (extension == L".bmp") {
        return "image/bmp";
    }
    if (extension == L".webp") {
        return "image/webp";
    }
    return "image/png";
}
//=============================================================================
} // namespace Nelson
//=============================================================================
