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
// Qt <-> Qt-free render types. The render interface
// carries FontSpec / RGBAImageView; Qt-side painters and backends convert at
// the boundary with these helpers. Header-only on purpose: usable from any
// Qt-linked TU without build wiring.
//=============================================================================
#include "nlsQtWarnings.h"
#include <algorithm>
#include <cmath>
#include <string>
#include <QtGui/QFont>
#include <QtGui/QFontMetrics>
#include <QtGui/QGuiApplication>
#include <QtGui/QImage>
#include <QtGui/QScreen>
#include "RenderInterface.hpp"
#include "QStringConverter.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
inline FontSpec
fontSpecFromQFont(const QFont& font)
{
    FontSpec spec;
    spec.family = QStringTowstring(font.family());
    spec.pointSizeF = font.pointSizeF();
    spec.pixelSize = font.pixelSize() > 0 ? font.pixelSize() : 0.0;
    spec.setWeight(static_cast<int>(font.weight())); // Qt6 weights are CSS-scaled
    spec.italic = font.italic();
    spec.underline = font.underline();
    spec.antialias = font.styleStrategy() != QFont::NoAntialias;
    if (font.stretch() > 0) {
        spec.stretch = font.stretch() / 100.0;
    }
    return spec;
}
//=============================================================================
// Points to the logical pixels of the drawing model: 1/96 inch whatever the screen dpi.
inline double
qtLogicalPointsToPixels(double points)
{
    return points * (96.0 / 72.0);
}
//=============================================================================
// Qt sizes a point with the screen dpi (72 on macOS): the point size returned here
// draws the font at the logical pixel size of the model on any screen.
inline double
qtPointSizeForLogicalPixels(double points)
{
    const QScreen* screen = QGuiApplication::primaryScreen();
    const int screenDpi = screen ? qRound(screen->logicalDotsPerInchY()) : 96;
    return screenDpi > 0 ? points * 96.0 / screenDpi : points;
}
//=============================================================================
inline QFont
qFontFromSpec(const FontSpec& spec)
{
    QFont font(wstringToQString(spec.family));
    if (spec.pixelSize > 0) {
        font.setPixelSize(static_cast<int>(spec.pixelSize));
    } else if (spec.pointSizeF > 0) {
        font.setPointSizeF(qtPointSizeForLogicalPixels(spec.pointSizeF));
    }
    if (spec.weight != 400) {
        font.setWeight(static_cast<QFont::Weight>(spec.weight));
    } else {
        font.setBold(spec.bold);
    }
    font.setItalic(spec.italic);
    font.setUnderline(spec.underline);
    font.setStyleStrategy(spec.antialias ? QFont::PreferAntialias : QFont::NoAntialias);
    if (spec.stretch > 0 && spec.stretch != 1.0) {
        font.setStretch(static_cast<int>(spec.stretch * 100.0));
    }
    return font;
}
//=============================================================================
// Width a text moves the pen by (its widest line): what an alignment refers to. The
// bounding rectangle of the text only covers its ink, without the side bearings.
inline int
textAdvanceWidth(const std::wstring& text, const QFont& font)
{
    QFontMetrics metrics(font);
    int widest = 0;
    size_t start = 0;
    while (start <= text.size()) {
        size_t end = text.find(L'\n', start);
        if (end == std::wstring::npos) {
            end = text.size();
        }
        widest = std::max(
            widest, metrics.horizontalAdvance(wstringToQString(text.substr(start, end - start))));
        start = end + 1;
    }
    return widest;
}
//=============================================================================
// Each line of a block of text is aligned like the block on its anchor: its shift from
// the block origin is none, half or all of the width the block has to spare
// (fraction 0, 0.5 or 1).
inline int
textLineShift(const std::wstring& line, const QFont& font, int blockWidth, double fraction)
{
    QFontMetrics metrics(font);
    const int spare = blockWidth - metrics.horizontalAdvance(wstringToQString(line));
    return static_cast<int>(std::lround(spare * fraction));
}
//=============================================================================
// Owning RGBA conversion of a QImage: keeps the converted pixels alive while
// the view is in use (the view is only valid for this object's lifetime).
class QImageRgba
{
public:
    explicit QImageRgba(const QImage& image)
        : m_image(image.convertToFormat(QImage::Format_RGBA8888))
    {
    }
    RGBAImageView
    view() const
    {
        RGBAImageView v;
        v.width = m_image.width();
        v.height = m_image.height();
        v.bytesPerLine = static_cast<int>(m_image.bytesPerLine());
        v.pixels = m_image.constBits();
        return v;
    }

private:
    QImage m_image;
};
//=============================================================================
// Backend-side: wrap an incoming view into a QImage WITHOUT copying. The view
// points at storage the caller keeps alive for the whole (synchronous) draw,
// so a read-only QImage that references it directly is safe and avoids a full
// per-frame deep copy of the pixel buffer. Callers that need to keep the image
// past the draw, or to mutate it, must copy() it themselves.
inline QImage
qImageFromView(const RGBAImageView& view)
{
    if (view.pixels == nullptr || view.width <= 0 || view.height <= 0) {
        return {};
    }
    const int stride = view.bytesPerLine > 0 ? view.bytesPerLine : view.width * 4;
    return QImage(view.pixels, view.width, view.height, stride, QImage::Format_RGBA8888);
}
//=============================================================================
// QImage::flipped() was introduced in Qt 6.9. Fall back to the (now deprecated)
// QImage::mirrored() on older Qt (e.g. 6.4, shipped by Ubuntu 24.04).
inline QImage
flipImage(const QImage& image, Qt::Orientations orientations)
{
#if QT_VERSION >= QT_VERSION_CHECK(6, 9, 0)
    return image.flipped(orientations);
#else
    return image.mirrored(
        orientations.testFlag(Qt::Horizontal), orientations.testFlag(Qt::Vertical));
#endif
}
//=============================================================================
} // namespace Nelson
//=============================================================================
