//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "nlsQtWarnings.h"
#include <QtWidgets/QApplication>
#include <QtWidgets/QTableWidget>
#include <QtWidgets/QHeaderView>
#include <algorithm>
#include <cmath>
#include <vector>
#include "UIComponentBindings.hpp"
#include "UIComponentBindingBase.hpp"
#include "GOUITable.h"
#include "GOThemeColors.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOArrayOfProperty.hpp"
#include "QStringConverter.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    //=============================================================================
    static QColor
    toQColor(const std::vector<double>& rgb)
    {
        if (rgb.size() < 3) {
            return QColor(33, 33, 33);
        }
        return QColor::fromRgb((int)std::lround(rgb[0] * 255.0), (int)std::lround(rgb[1] * 255.0),
            (int)std::lround(rgb[2] * 255.0));
    }
    //=============================================================================
    // Both headers keep this font whatever the table font is.
    static QFont
    headerFont(bool bold)
    {
        QFont font = QApplication::font();
        font.setPixelSize((int)UITableLayout::headerFontPixels);
        font.setWeight(bold ? QFont::DemiBold : QFont::Normal);
        font.setItalic(false);
        return font;
    }
    //=============================================================================
    // Pixel extent of item k of a run of sizes, rounded so that the sum keeps
    // the fractional total.
    static int
    roundedExtent(double size, size_t k)
    {
        return (int)(std::lround(size * (double)(k + 1)) - std::lround(size * (double)k));
    }
    //=============================================================================
    class UITableBinding : public QtUIComponentBinding
    {
    public:
        using QtUIComponentBinding::QtUIComponentBinding;
        //=============================================================================
    protected:
        //=============================================================================
        void
        createWidget() override
        {
            QWidget* parent = getParentQWidget();
            if (!parent) {
                return;
            }
            QTableWidget* table = new QTableWidget(parent);
            table->setHorizontalScrollBarPolicy(Qt::ScrollBarAsNeeded);
            table->setVerticalScrollBarPolicy(Qt::ScrollBarAsNeeded);
            table->setShowGrid(true);
            table->setFrameShape(QFrame::Box);
            table->setLineWidth(1);
            table->setAlternatingRowColors(false);
            // the reference clips long texts
            table->setTextElideMode(Qt::ElideNone);
            table->horizontalHeader()->setSectionResizeMode(QHeaderView::Fixed);
            table->verticalHeader()->setSectionResizeMode(QHeaderView::Fixed);
            // named so the style sheet can fill its empty part like the cells area
            table->verticalHeader()->setObjectName(QStringLiteral("rowHeader"));
            table->horizontalHeader()->setMinimumSectionSize(1);
            table->verticalHeader()->setMinimumSectionSize(1);
            table->horizontalHeader()->setDefaultAlignment(Qt::AlignLeft | Qt::AlignVCenter);
            QObject::connect(
                table, &QTableWidget::cellChanged, table, [this, table](int row, int column) {
                    QTableWidgetItem* item = table->item(row, column);
                    if (item) {
                        onCellChanged(row, column, QStringTowstring(item->text()));
                    }
                });
            QObject::connect(table, &QTableWidget::itemSelectionChanged, table,
                [this]() { onSelectionChanged(); });
            QObject::connect(table, &QTableWidget::cellDoubleClicked, table,
                [this](int row, int column) { onCellDoubleClicked(row, column); });
            QObject::connect(table, &QTableWidget::cellClicked, table,
                [this](int row, int column) { onCellClicked(row, column); });
            widget = table;
        }
        //=============================================================================
        QString
        additionalStyleSheet() override
        {
            QString family = QApplication::font().family();
            family.replace(QLatin1Char('"'), QStringLiteral("\\\""));
            // Headers follow the figure theme; the area left empty below the rows and right
            // of the last column takes the first row color.
            const ThemeChromeColors chrome = themeChromeColorsOf(model);
            UITableLayout layout = currentLayout();
            const QString empty
                = toQColor(layout.rowColors.empty() ? chrome.input : layout.rowColors[0]).name();
            const QString header = toQColor(chrome.surface).name();
            const QString headerText = toQColor(chrome.foreground).name();
            const QString scrollTrack
                = chrome.dark ? QStringLiteral("#2b2b2b") : QStringLiteral("#eeeeee");
            const QString scrollEdge
                = chrome.dark ? QStringLiteral("#3c3c3c") : QStringLiteral("#c6c6c6");
            const QString scrollHandle
                = chrome.dark ? QStringLiteral("#5a5a5a") : QStringLiteral("#c2c2c2");
            return QStringLiteral("QTableWidget {"
                                  " border: 1px solid #7d7d7d;"
                                  " gridline-color: #7d7d7d;"
                                  " background: %3;"
                                  " outline: 0;"
                                  "}"
                                  "QHeaderView {"
                                  " font-family: \"%1\";"
                                  " font-size: %2px;"
                                  " font-weight: 600;"
                                  " font-style: normal;"
                                  " color: %5;"
                                  " background: %4;"
                                  "}"
                                  // below the last row the row header shows the empty area
                                  "QHeaderView#rowHeader {"
                                  " background: %3;"
                                  "}"
                                  "QHeaderView::section {"
                                  " background: %4;"
                                  " border: none;"
                                  " border-right: 1px solid #7d7d7d;"
                                  " border-bottom: 1px solid #7d7d7d;"
                                  " padding-left: 4px;"
                                  " padding-right: 4px;"
                                  "}"
                                  "QTableCornerButton::section {"
                                  " background: %4;"
                                  " border: none;"
                                  " border-right: 1px solid #7d7d7d;"
                                  " border-bottom: 1px solid #7d7d7d;"
                                  "}"
                                  "QHeaderView::section:vertical {"
                                  " padding-top: 2px;"
                                  "}"
                                  // the item view adds its own text margin
                                  "QTableWidget::item {"
                                  " padding-left: 0px;"
                                  " padding-right: 0px;"
                                  "}"
                                  "QScrollBar:horizontal {"
                                  " height: 16px;"
                                  " background: %6;"
                                  " border-top: 1px solid %7;"
                                  "}"
                                  "QScrollBar::handle:horizontal {"
                                  " background: %8;"
                                  " margin: 2px;"
                                  "}"
                                  "QScrollBar::add-line,"
                                  "QScrollBar::sub-line {"
                                  " background: %6;"
                                  " border: none;"
                                  "}")
                .arg(family)
                .arg((int)UITableLayout::headerFontPixels)
                .arg(empty, header, headerText, scrollTrack, scrollEdge, scrollHandle);
        }
        //=============================================================================
        // FontSize follows FontUnits (points by default), not pixels.
        QFont
        modelFont() override
        {
            QFont font = QtUIComponentBinding::modelFont();
            UITableLayout layout = currentLayout();
            font.setPixelSize(std::max(1, (int)std::lround(layout.fontPixels)));
            return font;
        }
        //=============================================================================
        void
        applyPositionToWidget() override
        {
            QtUIComponentBinding::applyPositionToWidget();
            // shared column widths depend on the table width
            refreshTableFromData();
        }
        //=============================================================================
        void
        applyStateToWidget(bool isNewWidget) override
        {
            QTableWidget* table = qobject_cast<QTableWidget*>(widget.data());
            if (!table) {
                return;
            }
            static const std::vector<std::wstring> layoutProperties
                = { GO_DATA_PROPERTY_NAME_STR, GO_COLUMN_NAME_PROPERTY_NAME_STR,
                      GO_ROW_NAME_PROPERTY_NAME_STR, GO_COLUMN_WIDTH_PROPERTY_NAME_STR,
                      GO_COLUMN_EDITABLE_PROPERTY_NAME_STR, GO_ROW_STRIPING_PROPERTY_NAME_STR,
                      GO_BACKGROUND_COLOR_PROPERTY_NAME_STR, GO_FOREGROUND_COLOR_PROPERTY_NAME_STR,
                      GO_FONT_SIZE_PROPERTY_NAME_STR, GO_FONT_UNITS_PROPERTY_NAME_STR,
                      GO_FONT_NAME_PROPERTY_NAME_STR, GO_FONT_WEIGHT_PROPERTY_NAME_STR,
                      GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_STYLE_CONFIGURATIONS_PROPERTY_NAME_STR };
            bool layoutChanged = isNewWidget;
            for (const std::wstring& name : layoutProperties) {
                layoutChanged = layoutChanged || model->hasChanged(name);
            }
            // headers and empty area follow the figure theme and the first row color
            const int theme = isDarkThemed(model) ? 1 : 0;
            if (!isNewWidget
                && (theme != appliedTheme
                    || model->hasChanged(GO_BACKGROUND_COLOR_PROPERTY_NAME_STR))) {
                applyColorsToWidget();
                layoutChanged = true;
            }
            appliedTheme = theme;
            if (layoutChanged) {
                refreshTableFromData();
            }
            if (isNewWidget || model->hasChanged(GO_SELECTION_TYPE_PROPERTY_NAME_STR)
                || model->hasChanged(GO_MULTISELECT_PROPERTY_NAME_STR)) {
                std::wstring selectionType
                    = model->findStringProperty(GO_SELECTION_TYPE_PROPERTY_NAME_STR);
                if (selectionType == GO_PROPERTY_VALUE_ROW_STR) {
                    table->setSelectionBehavior(QAbstractItemView::SelectRows);
                } else if (selectionType == GO_PROPERTY_VALUE_COLUMN_STR) {
                    table->setSelectionBehavior(QAbstractItemView::SelectColumns);
                } else {
                    table->setSelectionBehavior(QAbstractItemView::SelectItems);
                }
                table->setSelectionMode(
                    model->stringCheck(GO_MULTISELECT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)
                        ? QAbstractItemView::ExtendedSelection
                        : QAbstractItemView::SingleSelection);
            }
        }
        //=============================================================================
    private:
        // theme of the last header colors: 0 light, 1 dark
        int appliedTheme = -1;
        //=============================================================================
        UITableLayout
        currentLayout()
        {
            double width = 0;
            double height = 0;
            if (widget) {
                // the frame draws the right edge of the last column
                width = widget->width() - 1;
                height = widget->height();
            }
            return static_cast<GOUITable*>(model)->computeLayout(width, height);
        }
        //=============================================================================
        void
        refreshTableFromData()
        {
            QTableWidget* table = qobject_cast<QTableWidget*>(widget.data());
            if (!table) {
                return;
            }
            const QSignalBlocker blocker(table);
            UITableLayout layout = currentLayout();
            const ThemeChromeColors chrome = themeChromeColorsOf(model);
            ArrayOf data = model->findArrayOfProperty(GO_DATA_PROPERTY_NAME_STR);
            const indexType rows = data.isEmpty() ? 0 : data.rows();
            const indexType dataColumns = data.isEmpty() ? 0 : data.columns();
            const size_t columns = layout.columnWidths.size();
            table->setRowCount((int)rows);
            table->setColumnCount((int)columns);

            QHeaderView* horizontal = table->horizontalHeader();
            horizontal->setVisible(layout.showColumnHeader);
            horizontal->setFixedHeight((int)UITableLayout::headerHeight);
            for (size_t c = 0; c < columns; ++c) {
                table->setColumnWidth(
                    (int)c, std::max(1, (int)std::lround(layout.columnWidths[c])));
                QTableWidgetItem* header = new QTableWidgetItem(
                    layout.showColumnHeader ? wstringToQString(layout.columnLabels[c]) : QString());
                header->setFont(headerFont(true));
                header->setForeground(toQColor(chrome.foreground));
                header->setTextAlignment(Qt::AlignLeft | Qt::AlignVCenter);
                table->setHorizontalHeaderItem((int)c, header);
            }

            QHeaderView* vertical = table->verticalHeader();
            vertical->setVisible(layout.rowHeaderWidth > 0);
            if (layout.rowHeaderWidth > 0) {
                vertical->setFixedWidth((int)std::lround(layout.rowHeaderWidth));
            }
            const QFont cellFont = modelFont();
            ArrayOf columnEditable
                = model->findArrayOfProperty(GO_COLUMN_EDITABLE_PROPERTY_NAME_STR);
            auto isColumnEditable = [&columnEditable](indexType column) -> bool {
                if (columnEditable.isEmpty() || !columnEditable.isLogical()) {
                    return false;
                }
                const logical* values = (const logical*)columnEditable.dataPointer();
                if (columnEditable.isScalar()) {
                    return values[0] != 0;
                }
                if (column < columnEditable.elementCount()) {
                    return values[column] != 0;
                }
                return false;
            };
            for (indexType row = 0; row < rows; ++row) {
                table->setRowHeight((int)row, roundedExtent(layout.rowHeight, (size_t)row));
                QTableWidgetItem* rowHeader
                    = new QTableWidgetItem((size_t)row < layout.rowLabels.size()
                            ? wstringToQString(layout.rowLabels[(size_t)row])
                            : QString());
                rowHeader->setFont(headerFont(!layout.numberedRows));
                rowHeader->setForeground(
                    toQColor(layout.numberedRows ? chrome.rowNumber : chrome.foreground));
                rowHeader->setTextAlignment(layout.numberedRows
                        ? (Qt::AlignHCenter | Qt::AlignTop)
                        : (Qt::AlignLeft | Qt::AlignVCenter));
                table->setVerticalHeaderItem((int)row, rowHeader);
                for (size_t column = 0; column < columns; ++column) {
                    const bool inData = (indexType)column < dataColumns;
                    QTableWidgetItem* item = new QTableWidgetItem(inData
                            ? wstringToQString(GOUITable::cellText(data, row, (indexType)column))
                            : QString());
                    const UITableCellStyle style = layout.cellStyle(row, (indexType)column);
                    Qt::Alignment alignment = Qt::AlignLeft;
                    if (style.alignment == L"right") {
                        alignment = Qt::AlignRight;
                    } else if (style.alignment == L"center") {
                        alignment = Qt::AlignHCenter;
                    }
                    item->setTextAlignment(alignment | Qt::AlignVCenter);
                    QFont font = cellFont;
                    if (style.fontName != layout.fontName) {
                        font.setFamily(wstringToQString(style.fontName));
                    }
                    font.setBold(style.bold == 1);
                    font.setItalic(style.italic == 1);
                    item->setFont(font);
                    item->setForeground(toQColor(style.foreground));
                    item->setBackground(toQColor(style.background));
                    if (!inData || !isColumnEditable((indexType)column)) {
                        item->setFlags(item->flags() & ~Qt::ItemIsEditable);
                    }
                    table->setItem((int)row, (int)column, item);
                }
            }
            // DisplayData mirrors Data (no sorting support yet)
            static_cast<GOArrayOfProperty*>(model->findProperty(GO_DISPLAY_DATA_PROPERTY_NAME_STR))
                ->data(data);
        }
        //=============================================================================
        void
        onCellChanged(int row, int column, const std::wstring& newText)
        {
            GOUITable* goTable = static_cast<GOUITable*>(model);
            if (!goTable->onUserCellEdited(row, column, newText)) {
                GOUIComponent::ProgrammaticGuard guard(model);
                refreshTableFromData();
            }
        }
        //=============================================================================
        void
        onSelectionChanged()
        {
            if (model->isProgrammaticChange()) {
                return;
            }
            QTableWidget* table = qobject_cast<QTableWidget*>(widget.data());
            if (!table) {
                return;
            }
            GOArrayOfProperty* selectionProperty = static_cast<GOArrayOfProperty*>(
                model->findProperty(GO_SELECTION_PROPERTY_NAME_STR));
            ArrayOf previousSelection = selectionProperty->data();

            QList<QTableWidgetItem*> selectedItems = table->selectedItems();
            std::wstring selectionType
                = model->findStringProperty(GO_SELECTION_TYPE_PROPERTY_NAME_STR);
            ArrayOf newSelection;
            if (selectionType == L"cell") {
                size_t count = (size_t)selectedItems.size();
                ArrayOf matrix = ArrayOf::doubleMatrix2d(count, 2);
                double* values = (double*)matrix.dataPointer();
                for (size_t k = 0; k < count; ++k) {
                    values[k] = (double)(selectedItems[(int)k]->row() + 1);
                    values[k + count] = (double)(selectedItems[(int)k]->column() + 1);
                }
                newSelection = matrix;
            } else {
                std::vector<double> indices;
                QSet<int> seen;
                for (QTableWidgetItem* item : selectedItems) {
                    int index = (selectionType == GO_PROPERTY_VALUE_ROW_STR) ? item->row()
                                                                             : item->column();
                    if (!seen.contains(index)) {
                        seen.insert(index);
                        indices.push_back((double)(index + 1));
                    }
                }
                newSelection = ArrayOf::doubleRowVector(indices);
            }
            selectionProperty->data(newSelection);

            wstringVector fieldNames = { L"Selection", L"PreviousSelection", L"SelectionType" };
            ArrayOfVector fieldValues;
            fieldValues << newSelection;
            fieldValues << previousSelection;
            fieldValues << ArrayOf::characterArray(selectionType);
            model->emitCallbackEvent(GO_SELECTION_CHANGED_FCN_PROPERTY_NAME_STR,
                L"TableSelectionChangedData", L"SelectionChanged", fieldNames, fieldValues);
        }
        //=============================================================================
        // Fires ClickedFcn / DoubleClickedFcn with the 1-based cell that was hit.
        void
        fireCellCallback(int row, int column, const std::wstring& callbackName,
            const std::wstring& eventDataClassName, const std::wstring& eventName)
        {
            if (model->isProgrammaticChange()) {
                return;
            }
            wstringVector fieldNames = { L"Row", L"Column" };
            ArrayOfVector fieldValues;
            fieldValues << ArrayOf::doubleScalar(row + 1);
            fieldValues << ArrayOf::doubleScalar(column + 1);
            model->emitCallbackEvent(
                callbackName, eventDataClassName, eventName, fieldNames, fieldValues);
        }
        //=============================================================================
        void
        onCellClicked(int row, int column)
        {
            fireCellCallback(
                row, column, GO_CLICKED_FCN_PROPERTY_NAME_STR, L"ClickedData", L"Clicked");
        }
        //=============================================================================
        void
        onCellDoubleClicked(int row, int column)
        {
            fireCellCallback(row, column, GO_DOUBLE_CLICKED_FCN_PROPERTY_NAME_STR,
                L"DoubleClickedData", L"DoubleClicked");
        }
        //=============================================================================
    };
    //=============================================================================
} // namespace
//=============================================================================
UIComponentBinding*
createUITableBinding(GOUIComponent* component)
{
    return new UITableBinding(component);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
