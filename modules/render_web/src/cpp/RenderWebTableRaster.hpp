//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
static void
skipJsonSpaces(const std::string& s, size_t& pos)
{
    while (pos < s.size() && std::isspace(static_cast<unsigned char>(s[pos]))) {
        ++pos;
    }
}
//=============================================================================
static bool
parseJsonString(const std::string& s, size_t& pos, std::string& out)
{
    if (pos >= s.size() || s[pos] != '"') {
        return false;
    }
    out.clear();
    for (++pos; pos < s.size(); ++pos) {
        const char ch = s[pos];
        if (ch == '"') {
            ++pos;
            return true;
        }
        if (ch != '\\') {
            out.push_back(ch);
            continue;
        }
        if (++pos >= s.size()) {
            return false;
        }
        const char esc = s[pos];
        if (esc == '"' || esc == '\\' || esc == '/') {
            out.push_back(esc);
        } else if (esc == 'n') {
            out.push_back('\n');
        } else if (esc == 't') {
            out.push_back('\t');
        } else if (esc == 'u') {
            if (pos + 4 >= s.size()) {
                return false;
            }
            out.push_back('?');
            pos += 4;
        }
    }
    return false;
}
//=============================================================================
static size_t
findJsonArrayMember(const std::string& json, const char* name)
{
    const std::string key = std::string("\"") + name + "\"";
    size_t pos = json.find(key);
    if (pos == std::string::npos) {
        return pos;
    }
    pos = json.find(':', pos + key.size());
    if (pos == std::string::npos) {
        return pos;
    }
    ++pos;
    skipJsonSpaces(json, pos);
    return pos < json.size() && json[pos] == '[' ? pos : std::string::npos;
}
//=============================================================================
static std::vector<std::string>
parseJsonStringArray(const std::string& json, size_t& pos)
{
    std::vector<std::string> result;
    if (pos >= json.size() || json[pos] != '[') {
        return result;
    }
    for (++pos;;) {
        skipJsonSpaces(json, pos);
        if (pos >= json.size()) {
            return result;
        }
        if (json[pos] == ']') {
            ++pos;
            return result;
        }
        std::string text;
        if (!parseJsonString(json, pos, text)) {
            return result;
        }
        result.push_back(text);
        skipJsonSpaces(json, pos);
        if (pos < json.size() && json[pos] == ',') {
            ++pos;
        }
    }
}
//=============================================================================
static std::vector<std::vector<std::string>>
parseTableRows(const std::string& json)
{
    std::vector<std::vector<std::string>> rows;
    size_t pos = findJsonArrayMember(json, "rows");
    if (pos == std::string::npos) {
        return rows;
    }
    for (++pos;;) {
        skipJsonSpaces(json, pos);
        if (pos >= json.size() || json[pos] == ']') {
            return rows;
        }
        const size_t beforeRow = pos;
        std::vector<std::string> row = parseJsonStringArray(json, pos);
        if (pos == beforeRow) {
            return rows;
        }
        rows.push_back(std::move(row));
        skipJsonSpaces(json, pos);
        if (pos < json.size() && json[pos] == ',') {
            ++pos;
        }
    }
}
//=============================================================================
static std::vector<std::string>
parseTableColumns(const std::string& json)
{
    size_t pos = findJsonArrayMember(json, "columns");
    return pos == std::string::npos ? std::vector<std::string>() : parseJsonStringArray(json, pos);
}
//=============================================================================
static std::vector<double>
parseJsonNumberOrNullArray(const std::string& json, const char* name)
{
    std::vector<double> result;
    size_t pos = findJsonArrayMember(json, name);
    if (pos == std::string::npos) {
        return result;
    }
    for (++pos;;) {
        skipJsonSpaces(json, pos);
        if (pos >= json.size()) {
            return result;
        }
        if (json[pos] == ']') {
            ++pos;
            return result;
        }
        if (json.compare(pos, 4, "null") == 0) {
            result.push_back(0.0);
            pos += 4;
        } else {
            char* end = nullptr;
            double value = std::strtod(json.c_str() + pos, &end);
            if (end == json.c_str() + pos) {
                return result;
            }
            result.push_back(std::isfinite(value) && value > 0.0 ? value : 0.0);
            pos = static_cast<size_t>(end - json.c_str());
        }
        skipJsonSpaces(json, pos);
        if (pos < json.size() && json[pos] == ',') {
            ++pos;
        }
    }
}
//=============================================================================
static double
parseJsonNumberMember(const std::string& json, const char* name, double fallback)
{
    const std::string key = std::string("\"") + name + "\"";
    size_t pos = json.find(key);
    if (pos == std::string::npos) {
        return fallback;
    }
    pos = json.find(':', pos + key.size());
    if (pos == std::string::npos) {
        return fallback;
    }
    ++pos;
    skipJsonSpaces(json, pos);
    if (json.compare(pos, 4, "true") == 0) {
        return 1.0;
    }
    char* end = nullptr;
    const double value = std::strtod(json.c_str() + pos, &end);
    return (end == json.c_str() + pos || !std::isfinite(value)) ? fallback : value;
}
//=============================================================================
static std::vector<std::string>
parseJsonStringArrayMember(const std::string& json, const char* name)
{
    size_t pos = findJsonArrayMember(json, name);
    return pos == std::string::npos ? std::vector<std::string>() : parseJsonStringArray(json, pos);
}
//=============================================================================
static std::string
parseJsonStringMember(const std::string& json, const char* name)
{
    const std::string key = std::string("\"") + name + "\"";
    size_t pos = json.find(key);
    std::string text;
    if (pos == std::string::npos) {
        return text;
    }
    pos = json.find(':', pos + key.size());
    if (pos == std::string::npos) {
        return text;
    }
    ++pos;
    skipJsonSpaces(json, pos);
    parseJsonString(json, pos, text);
    return text;
}
//=============================================================================
// The objects of an array member, each as its own JSON text.
static std::vector<std::string>
parseJsonObjectArrayMember(const std::string& json, const char* name)
{
    std::vector<std::string> objects;
    size_t pos = findJsonArrayMember(json, name);
    if (pos == std::string::npos) {
        return objects;
    }
    std::string skipped;
    for (++pos;;) {
        skipJsonSpaces(json, pos);
        if (pos >= json.size() || json[pos] != '{') {
            return objects;
        }
        const size_t start = pos;
        int depth = 0;
        while (pos < json.size()) {
            if (json[pos] == '"') {
                if (!parseJsonString(json, pos, skipped)) {
                    return objects;
                }
                continue;
            }
            if (json[pos] == '{') {
                ++depth;
            } else if (json[pos] == '}' && --depth == 0) {
                ++pos;
                break;
            }
            ++pos;
        }
        objects.push_back(json.substr(start, pos - start));
        skipJsonSpaces(json, pos);
        if (pos < json.size() && json[pos] == ',') {
            ++pos;
        }
    }
}
//=============================================================================
// cellStyles: one array of palette indices per row.
static std::vector<std::vector<size_t>>
parseTableCellStyles(const std::string& json)
{
    std::vector<std::vector<size_t>> rows;
    size_t pos = findJsonArrayMember(json, "cellStyles");
    if (pos == std::string::npos) {
        return rows;
    }
    for (++pos;;) {
        skipJsonSpaces(json, pos);
        if (pos >= json.size() || json[pos] != '[') {
            return rows;
        }
        std::vector<size_t> row;
        for (++pos;;) {
            skipJsonSpaces(json, pos);
            if (pos >= json.size()) {
                return rows;
            }
            if (json[pos] == ']') {
                ++pos;
                break;
            }
            char* end = nullptr;
            const double value = std::strtod(json.c_str() + pos, &end);
            if (end == json.c_str() + pos) {
                return rows;
            }
            row.push_back(value >= 0 ? static_cast<size_t>(value) : 0);
            pos = static_cast<size_t>(end - json.c_str());
            skipJsonSpaces(json, pos);
            if (pos < json.size() && json[pos] == ',') {
                ++pos;
            }
        }
        rows.push_back(std::move(row));
        skipJsonSpaces(json, pos);
        if (pos < json.size() && json[pos] == ',') {
            ++pos;
        }
    }
}
//=============================================================================
// Resolved look of a cell, from the palette the engine sends.
struct TableCellLook
{
    std::string background;
    std::string color;
    std::string fontFamily;
    std::string align;
    bool bold = false;
    bool italic = false;
};
//=============================================================================
static std::vector<TableCellLook>
parseTableStyles(const std::string& json)
{
    std::vector<TableCellLook> looks;
    for (const std::string& object : parseJsonObjectArrayMember(json, "styles")) {
        TableCellLook look;
        look.background = parseJsonStringMember(object, "background");
        look.color = parseJsonStringMember(object, "color");
        look.fontFamily = parseJsonStringMember(object, "fontFamily");
        look.align = parseJsonStringMember(object, "align");
        look.bold = parseJsonNumberMember(object, "bold", 0.0) != 0.0;
        look.italic = parseJsonNumberMember(object, "italic", 0.0) != 0.0;
        looks.push_back(look);
    }
    return looks;
}
//=============================================================================
// The text keeps 4 pixels from the grid line on the side it is aligned to.
static void
rasterizeTableCellText(RasterCanvas& canvas, const WebUIControl& font, double left, double top,
    double cellWidth, double cellHeight, const std::string& text, const RasterColor& color,
    const std::string& align = "left")
{
    if (cellWidth <= 7.0 || cellHeight <= 7.0 || text.empty()) {
        return;
    }
    const double baseline = top + cellHeight / 2.0 + font.fontSize * 0.35;
    double x = left + 4.0;
    if (align == "right") {
        x = left + cellWidth - 1.0 - 4.0;
    } else if (align == "center") {
        x = left + (cellWidth - 1.0) / 2.0;
    }
    rasterizeControlLabel(canvas, font, x, baseline, align.empty() ? "left" : align, text, color);
}
//=============================================================================
// Same layout as the live table: the engine resolves every size, a cell owns
// its right and bottom grid lines, and both headers keep a fixed font.
static void
rasterizeTableControl(RasterCanvas& canvas, const WebUIControl& control, int supersample)
{
    const std::string& json = control.extraJson;
    const std::vector<std::string> columns = parseTableColumns(json);
    const std::vector<std::vector<std::string>> rows = parseTableRows(json);
    std::vector<double> columnWidths = parseJsonNumberOrNullArray(json, "columnWidths");
    const std::vector<std::string> rowLabels = parseJsonStringArrayMember(json, "rowLabels");
    const std::vector<TableCellLook> looks = parseTableStyles(json);
    const std::vector<std::vector<size_t>> cellLooks = parseTableCellStyles(json);
    std::vector<std::string> rowColorsCss = parseJsonStringArrayMember(json, "rowColors");
    if (rowColorsCss.empty()) {
        rowColorsCss.push_back("rgb(255,255,255)");
    }
    const double logicalWidth = parseJsonNumberMember(json, "width", control.w);
    const double scale = logicalWidth > 0 ? control.w / logicalWidth : 1.0;
    const double headerHeight
        = columns.empty() ? 0.0 : parseJsonNumberMember(json, "headerHeight", 27.0) * scale;
    const double rowHeight = parseJsonNumberMember(json, "rowHeight", 22.0) * scale;
    const double rowHeaderWidth = parseJsonNumberMember(json, "rowHeaderWidth", 0.0) * scale;
    const bool numberedRows = parseJsonNumberMember(json, "numberedRows", 0.0) != 0.0;
    size_t columnCount = std::max(columns.size(), columnWidths.size());
    for (const auto& row : rows) {
        columnCount = std::max(columnCount, row.size());
    }
    columnWidths.resize(columnCount, 76.0);
    for (double& width : columnWidths) {
        width = (width > 0 ? width : 76.0) * scale;
    }

    const double s = static_cast<double>(supersample);
    const RasterColor grid = parseCssColor("rgb(125,125,125)");
    // headers follow the figure theme, the empty area takes the first row color
    const RasterColor headerFill
        = controlColor(parseJsonStringMember(json, "headerColor"), "rgb(245,245,245)");
    const RasterColor headerText
        = controlColor(parseJsonStringMember(json, "headerTextColor"), "rgb(33,33,33)");
    const RasterColor numberText
        = controlColor(parseJsonStringMember(json, "rowNumberColor"), "rgb(114,114,114)");
    const RasterColor emptyFill
        = controlColor(parseJsonStringMember(json, "emptyColor"), "rgb(255,255,255)");
    const RasterColor textColor = controlColor(control.foreground, "rgb(33,33,33)");
    WebUIControl headerFont = control;
    headerFont.fontSize = 12.0 * scale;
    headerFont.fontFamily = "sans-serif";
    headerFont.bold = true;
    headerFont.italic = false;
    WebUIControl numberFont = headerFont;
    numberFont.bold = false;

    const double x0 = control.x;
    const double y0 = control.y;
    const double right = control.x + control.w;
    const double bottom = control.y + control.h;
    canvas.fillRect(x0 * s, y0 * s, control.w * s, control.h * s, emptyFill);
    auto clipRight = [&](double x) { return std::min(x, right); };
    // grid lines are whole pixels: a filled rectangle, not an antialiased stroke
    auto hline = [&](double y, double from, double to) {
        if (y < bottom) {
            canvas.fillRect(from * s, y * s, (clipRight(to) - from) * s, s, grid);
        }
    };
    auto vline = [&](double x, double from, double to) {
        if (x < right) {
            canvas.fillRect(x * s, from * s, s, (std::min(to, bottom) - from) * s, grid);
        }
    };
    // The cells start inside the frame. A column ends with its right grid line;
    // the frame draws the last one.
    const double cx = x0 + 1.0;
    const double cy = y0 + 1.0;
    const double dataX = cx + rowHeaderWidth;
    double tableRight = dataX;
    for (double width : columnWidths) {
        tableRight += width;
    }
    const size_t visibleRows = rowHeight > 0
        ? static_cast<size_t>(std::max(0.0, std::ceil((control.h - headerHeight) / rowHeight)))
        : 0;
    const size_t drawnRows = std::min(rows.size(), visibleRows);
    const double rowsBottom
        = std::round(cy + headerHeight + rowHeight * static_cast<double>(drawnRows));

    if (headerHeight > 0) {
        canvas.fillRect(
            cx * s, cy * s, (clipRight(tableRight) - cx) * s, headerHeight * s, headerFill);
    }
    for (size_t r = 0; r < drawnRows; ++r) {
        const double top = std::round(cy + headerHeight + rowHeight * static_cast<double>(r));
        const double next = std::round(cy + headerHeight + rowHeight * static_cast<double>(r + 1));
        const double height = std::max(0.0, std::min(next, bottom) - top);
        const RasterColor fill = parseCssColor(rowColorsCss[r % rowColorsCss.size()]);
        canvas.fillRect(dataX * s, top * s, (clipRight(tableRight) - dataX) * s, height * s, fill);
        if (rowHeaderWidth > 0) {
            canvas.fillRect(cx * s, top * s, rowHeaderWidth * s, height * s, headerFill);
            const std::string label = r < rowLabels.size() ? rowLabels[r] : std::string();
            if (numberedRows) {
                rasterizeControlLabel(canvas, numberFont, cx + rowHeaderWidth / 2.0,
                    top + 4.0 * scale + numberFont.fontSize * 0.85, "center", label, numberText);
            } else {
                rasterizeTableCellText(
                    canvas, headerFont, cx, top, rowHeaderWidth, next - top, label, headerText);
            }
        }
        double cellLeft = dataX;
        for (size_t c = 0; c < columnCount; ++c) {
            const TableCellLook* look = nullptr;
            if (r < cellLooks.size() && c < cellLooks[r].size() && cellLooks[r][c] < looks.size()) {
                look = &looks[cellLooks[r][c]];
            }
            if (look != nullptr && !look->background.empty()) {
                const double cellRight = clipRight(cellLeft + columnWidths[c]);
                if (cellRight > cellLeft) {
                    canvas.fillRect(cellLeft * s, top * s, (cellRight - cellLeft) * s, height * s,
                        parseCssColor(look->background));
                }
            }
            if (c < rows[r].size()) {
                WebUIControl font = control;
                RasterColor color = textColor;
                std::string align = "left";
                if (look != nullptr) {
                    if (!look->fontFamily.empty()) {
                        font.fontFamily = look->fontFamily;
                    }
                    font.bold = look->bold;
                    font.italic = look->italic;
                    color = controlColor(look->color, "rgb(33,33,33)");
                    align = look->align;
                }
                rasterizeTableCellText(canvas, font, cellLeft, top, columnWidths[c], next - top,
                    rows[r][c], color, align);
            }
            cellLeft += columnWidths[c];
        }
        hline(next - 1.0, cx, tableRight);
    }
    if (headerHeight > 0) {
        double left = dataX;
        for (size_t c = 0; c < columns.size() && c < columnCount; ++c) {
            rasterizeTableCellText(canvas, headerFont, left, cy, columnWidths[c], headerHeight,
                columns[c], headerText);
            left += columnWidths[c];
        }
        hline(cy + headerHeight - 1.0, cx, tableRight);
    }
    if (rowHeaderWidth > 0) {
        vline(dataX - 1.0, cy, rowsBottom);
    }
    double lineX = dataX;
    // the last column keeps its line when it stops before the frame
    for (size_t c = 0; c < columnCount; ++c) {
        lineX += columnWidths[c];
        if (c + 1 < columnCount || lineX < right) {
            vline(lineX - 1.0, cy, rowsBottom);
        }
    }
    // the frame
    hline(y0, x0, right);
    hline(bottom - 1.0, x0, right);
    vline(x0, y0, bottom);
    vline(right - 1.0, y0, bottom);
}
//=============================================================================
