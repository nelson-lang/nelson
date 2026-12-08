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
#include <algorithm>
#include <string>
#include <utility>
#include <vector>
#include "GOUIComponent.h"
//=============================================================================
namespace Nelson {
//=============================================================================
// Look of one data cell. In a rule, empty or negative members leave the value unset.
struct UITableCellStyle
{
    std::vector<double> background;
    std::vector<double> foreground;
    int bold = -1;
    int italic = -1;
    std::wstring fontName;
    // L"left", L"center" or L"right"
    std::wstring alignment;
};
//=============================================================================
// One row of StyleConfigurations, with 0-based indices sorted for lookup.
struct UITableStyleRule
{
    enum class Target
    {
        Cell,
        Row,
        Column,
        Table
    };
    Target target = Target::Table;
    std::vector<std::pair<indexType, indexType>> cells;
    std::vector<indexType> indices;
    UITableCellStyle style;

    bool
    covers(indexType row, indexType column) const
    {
        switch (target) {
        case Target::Table:
            return true;
        case Target::Row:
            return std::binary_search(indices.begin(), indices.end(), row);
        case Target::Column:
            return std::binary_search(indices.begin(), indices.end(), column);
        case Target::Cell:
            return std::binary_search(cells.begin(), cells.end(), std::make_pair(row, column));
        }
        return false;
    }
};
//=============================================================================
// Geometry and colors shared by every uitable renderer, in pixels. The column
// header and the row header use a fixed font: the table font properties only
// change the cells.
struct UITableLayout
{
    static constexpr double headerFontPixels = 12.0;
    static constexpr double headerHeight = 27.0;
    static constexpr double numberedRowHeaderWidth = 40.0;
    // the text starts this far from the left grid line of its cell
    static constexpr double cellTextInset = 5.0;
    // empty when the column header is hidden
    std::vector<std::wstring> columnLabels;
    bool showColumnHeader = false;
    // one label per data row; the row header is hidden when rowHeaderWidth is 0
    std::vector<std::wstring> rowLabels;
    bool numberedRows = false;
    double rowHeaderWidth = 0.0;
    double rowHeight = 0.0;
    std::vector<double> columnWidths;
    // row k uses rowColors[k % rowColors.size()]
    std::vector<std::vector<double>> rowColors;
    std::vector<double> textColor;
    double fontPixels = 0.0;
    std::wstring fontName;
    bool bold = false;
    bool italic = false;
    // data cells holding a number, column-major; they align right by default
    std::vector<bool> numericCells;
    indexType dataRows = 0;
    // addStyle rules, oldest first
    std::vector<UITableStyleRule> styleRules;

    // The table look of the cell, then each rule covering it in the order the rules
    // were added: a later rule wins for every property it sets.
    UITableCellStyle
    cellStyle(indexType row, indexType column, indexType stripeRow = -1) const
    {
        UITableCellStyle style;
        if (!rowColors.empty()) {
            // stripes follow the drawn rows; styles follow the Data rows
            const indexType stripe = stripeRow >= 0 ? stripeRow : row;
            style.background = rowColors[static_cast<size_t>(stripe) % rowColors.size()];
        }
        style.foreground = textColor;
        style.bold = bold ? 1 : 0;
        style.italic = italic ? 1 : 0;
        style.fontName = fontName;
        const size_t index = static_cast<size_t>(row + column * dataRows);
        style.alignment = (row < dataRows && index < numericCells.size() && numericCells[index])
            ? L"right"
            : L"left";
        for (const UITableStyleRule& rule : styleRules) {
            if (!rule.covers(row, column)) {
                continue;
            }
            const UITableCellStyle& set = rule.style;
            if (!set.background.empty()) {
                style.background = set.background;
            }
            if (!set.foreground.empty()) {
                style.foreground = set.foreground;
            }
            if (set.bold >= 0) {
                style.bold = set.bold;
            }
            if (set.italic >= 0) {
                style.italic = set.italic;
            }
            if (!set.fontName.empty()) {
                style.fontName = set.fontName;
            }
            if (!set.alignment.empty()) {
                style.alignment = set.alignment;
            }
        }
        return style;
    }
};
//=============================================================================
class NLSGRAPHICS_IMPEXP GOUITable : public GOUIComponent
{
public:
    //=============================================================================
    GOUITable();
    ~GOUITable() override = default;
    //=============================================================================
    std::wstring
    getType() override;
    //=============================================================================
    std::string
    getClassName() override;
    //=============================================================================
    void
    updateState() override;
    //=============================================================================
    // apply a user cell edit onto Data and fire CellEditCallback (shared by
    // the widget binding and the web path). Returns false when the edited
    // text was rejected: the caller must then refresh its display from Data.
    bool
    onUserCellEdited(int row, int column, const std::wstring& newText, int displayColumn = -1,
        int displayRow = -1);
    //=============================================================================
    // Data column shown at each display position (0-based): DisplayColumnOrder when it
    // is a permutation of the Data columns, the identity otherwise.
    std::vector<indexType>
    displayColumnOrder(indexType columns);
    //=============================================================================
    // the user dragged the column header at display position from (0-based) to to:
    // updates DisplayColumnOrder and DisplayData, then fires DisplayDataChangedFcn.
    void
    onUserColumnRearranged(int from, int to);
    //=============================================================================
    // Data row drawn at each row of the table (0-based): the order of the last sort by
    // the user, the Data order otherwise.
    std::vector<indexType>
    viewRowOrder(indexType rows);
    //=============================================================================
    // the user clicked the header at display position displayColumn (0-based) of a
    // sortable column: sorts the rows by it, ascending then descending, updates
    // DisplayRowOrder and DisplayData, then fires DisplayDataChangedFcn.
    void
    onUserColumnSorted(int displayColumn);
    // the column at display position displayColumn, and its sort state for the drawing
    bool
    isColumnSortable(indexType dataColumn);
    int
    sortedDataColumn(bool& ascending) const
    {
        ascending = m_sortAscending;
        return m_sortColumn;
    }
    //=============================================================================
    // Layout of the table drawn in a box of this size in pixels (the height only
    // matters for normalized FontUnits).
    UITableLayout
    computeLayout(double tableWidth, double tableHeight);
    //=============================================================================
    static std::wstring
    cellText(const ArrayOf& data, indexType row, indexType column);
    // 1 or 0 for a logical value, drawn as a check box; -1 for any other cell.
    static int
    cellCheckState(const ArrayOf& data, indexType row, indexType column);
    // A table object as a rows x variables cell array of its scalar values;
    // any other Data is returned as is.
    static ArrayOf
    cellView(const ArrayOf& data);
    //=============================================================================
private:
    // ColumnName and RowName hold the names of the last table given as Data until set
    bool m_columnNameFromTable = false;
    bool m_rowNameFromTable = false;
    // rows in the order of the last sort by the user (empty: Data order)
    std::vector<indexType> m_viewRowOrder;
    int m_sortColumn = -1;
    // column count of the last Data: new Data as wide keeps DisplayColumnOrder
    indexType m_dataColumns = 0;
    bool m_sortAscending = true;
    std::vector<indexType>
    displayRowIndices(indexType rows);
    void
    nameTableHeaders(const std::wstring& propertyName, const stringVector& names, bool& fromTable);
    //=============================================================================
    void
    constructProperties();
    void
    setupDefaults();
    void
    refreshDisplayData();
    void
    emitDisplayDataChanged(
        const std::wstring& interaction, indexType dataColumn, indexType displayColumn);
    //=============================================================================
};
//=============================================================================
} // namespace Nelson
//=============================================================================
