//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <unordered_map>
#include <vector>
#include "GOReferenceHiddenProperties.hpp"
#include "GraphicsObject.hpp"
#include "GOColorBar.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOColorProperty.hpp"
#include "GOStringAutoManualProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GORestrictedStringProperty.hpp"
#include "GOStringProperty.hpp"
#include "GOVectorTwoDoubleProperty.hpp"
#include "GORoot.hpp"
#include "GOHelpers.hpp"
#include "StringHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    //=============================================================================
    enum class Kind
    {
        AUTO_MANUAL, // text: default value
        ON_OFF, // text: default value
        CHOICE, // text: allowed words separated by '|', the default first
        TEXT, // text: default value
        COLOR, // values: default RGB
        INCREASING_PAIR, // values: default pair
        READ_ONLY_VECTOR, // values: the value
        SCREEN_PIXELS_PER_INCH, // read from the root object
        ALIAS, // text: name of the property it stands for
        COLORBAR_RULER_SIDE, // side of the colorbar ruler, from Location and AxisLocation
        COLORBAR_ORIENTATION, // from Location
        COLORBAR_COLORMAP, // the colormap of the peer axes until one is given
        WAIT_STATUS, // text: allowed words; empty until one is given
    };
    //=============================================================================
    struct HiddenEntry
    {
        const wchar_t* name;
        Kind kind;
        const wchar_t* text;
        std::vector<double> values;
    };
    //=============================================================================
    const std::vector<double> textColor
        = { 0.129411764705882, 0.129411764705882, 0.129411764705882 };
    //=============================================================================
    // Hidden properties of the reference that Nelson objects did not have, with the
    // values the reference reports for a new object.
    const std::unordered_map<std::wstring, std::vector<HiddenEntry>>&
    hiddenEntries()
    {
        static const std::vector<HiddenEntry> uiContainerEntries = {
            { L"FontSizeMode", Kind::AUTO_MANUAL, L"auto", {} },
            { L"HitTest", Kind::ON_OFF, L"on", {} },
            { L"PositionMode", Kind::AUTO_MANUAL, L"auto", {} },
            { L"Selected", Kind::ON_OFF, L"off", {} },
            { L"SelectionHighlight", Kind::ON_OFF, L"on", {} },
        };
        static const std::vector<HiddenEntry> axesEntries = {
            { L"ColorMode", Kind::AUTO_MANUAL, L"auto", {} },
            { L"InteractionsMode", Kind::AUTO_MANUAL, L"auto", {} },
            { L"Padding", Kind::CHOICE, L"normalized|loose|compact|tight", {} },
        };
        static const std::unordered_map<std::wstring, std::vector<HiddenEntry>> table = {
            { GO_PROPERTY_VALUE_FIGURE_STR,
                {
                    { L"ColorMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"HitTest", Kind::ON_OFF, L"on", {} },
                    { L"PositionMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"ScreenPixelsPerInch", Kind::SCREEN_PIXELS_PER_INCH, L"", {} },
                    { L"Selected", Kind::ON_OFF, L"off", {} },
                    { L"WaitStatus", Kind::WAIT_STATUS, L"waiting|inactive", {} },
                } },
            { GO_PROPERTY_VALUE_AXES_STR, axesEntries },
            { GO_PROPERTY_VALUE_POLAR_AXES_STR, axesEntries },
            { GO_PROPERTY_VALUE_TEXT_STR,
                {
                    { L"DisplayName", Kind::TEXT, L"", {} },
                    { L"Layer", Kind::CHOICE, L"middle|back|front", {} },
                    { L"LineStyleMode", Kind::AUTO_MANUAL, L"auto", {} },
                } },
            { GO_PROPERTY_VALUE_SURFACE_STR,
                {
                    { L"AlphaDataMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"FaceColorMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"LineStyleMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"MarkerMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"ZDataMode", Kind::AUTO_MANUAL, L"manual", {} },
                } },
            { GO_PROPERTY_VALUE_PATCH_STR,
                {
                    { L"FaceColorMode", Kind::AUTO_MANUAL, L"manual", {} },
                    { L"LineStyleMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"MarkerMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"ZDataMode", Kind::AUTO_MANUAL, L"auto", {} },
                } },
            { GO_PROPERTY_VALUE_IMAGE_STR,
                {
                    { L"AlphaDataMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"CDataMode", Kind::AUTO_MANUAL, L"manual", {} },
                    { L"XDataMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"YDataMode", Kind::AUTO_MANUAL, L"auto", {} },
                } },
            { GO_PROPERTY_VALUE_HGGROUP_STR, { { L"Clipping", Kind::ON_OFF, L"on", {} } } },
            { GO_PROPERTY_VALUE_LIGHT_STR,
                {
                    { L"Clipping", Kind::ON_OFF, L"on", {} },
                    { L"ColorMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"PositionMode", Kind::AUTO_MANUAL, L"auto", {} },
                } },
            { GO_PROPERTY_VALUE_PARALLEL_PLOT_STR,
                { { L"LegendVisibleMode", Kind::AUTO_MANUAL, L"auto", {} } } },
            { GO_PROPERTY_VALUE_SCATTER_STR,
                { { L"MarkerMode", Kind::AUTO_MANUAL, L"auto", {} } } },
            { GO_PROPERTY_VALUE_BAR_STR,
                {
                    { L"CDataMapping", Kind::CHOICE, L"scaled|direct", {} },
                    { L"FontSizeMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"LineStyleMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"YDataMode", Kind::AUTO_MANUAL, L"manual", {} },
                } },
            { GO_PROPERTY_VALUE_LEGEND_STR,
                {
                    { L"CLim", Kind::INCREASING_PAIR, L"", { 0, 1 } },
                    { L"CLimMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"ColorMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"FontUnits", Kind::CHOICE, L"points|inches|centimeters|normalized|pixels",
                        {} },
                    { L"PositionMode", Kind::AUTO_MANUAL, L"auto", {} },
                } },
            { GO_PROPERTY_VALUE_COLORBAR_STR,
                {
                    { L"CDataMapping", Kind::CHOICE, L"scaled|direct", {} },
                    { L"ColorMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"Colormap", Kind::COLORBAR_COLORMAP, L"", {} },
                    { L"DirectionMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"EdgeColor", Kind::ALIAS, L"Color", {} },
                    { L"Editing", Kind::ON_OFF, L"off", {} },
                    { L"Orientation", Kind::COLORBAR_ORIENTATION, L"", {} },
                    { L"PositionMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"YAxisLocation", Kind::COLORBAR_RULER_SIDE, L"", {} },
                    { L"XAxisLocation", Kind::ALIAS, L"YAxisLocation", {} },
                    { L"XColor", Kind::ALIAS, L"Color", {} },
                    { L"XDir", Kind::ALIAS, L"Direction", {} },
                    { L"XLabel", Kind::ALIAS, L"Label", {} },
                    { L"XLim", Kind::ALIAS, L"Limits", {} },
                    { L"XLimMode", Kind::ALIAS, L"LimitsMode", {} },
                    { L"XTick", Kind::ALIAS, L"Ticks", {} },
                    { L"XTickLabel", Kind::ALIAS, L"TickLabels", {} },
                    { L"XTickLabelMode", Kind::ALIAS, L"TickLabelsMode", {} },
                    { L"XTickMode", Kind::ALIAS, L"TicksMode", {} },
                    { L"YColor", Kind::ALIAS, L"Color", {} },
                    { L"YDir", Kind::ALIAS, L"Direction", {} },
                    { L"YLabel", Kind::ALIAS, L"Label", {} },
                    { L"YLim", Kind::ALIAS, L"Limits", {} },
                    { L"YLimMode", Kind::ALIAS, L"LimitsMode", {} },
                    { L"YTick", Kind::ALIAS, L"Ticks", {} },
                    { L"YTickLabel", Kind::ALIAS, L"TickLabels", {} },
                    { L"YTickLabelMode", Kind::ALIAS, L"TickLabelsMode", {} },
                    { L"YTickMode", Kind::ALIAS, L"TicksMode", {} },
                } },
            { GO_PROPERTY_VALUE_UICONTROL_STR,
                {
                    { L"CDataMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"FontSizeMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"HitTest", Kind::ON_OFF, L"on", {} },
                    { L"PositionMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"Selected", Kind::ON_OFF, L"off", {} },
                    { L"SelectionHighlight", Kind::ON_OFF, L"on", {} },
                } },
            { GO_PROPERTY_VALUE_UIPANEL_STR, uiContainerEntries },
            { GO_PROPERTY_VALUE_UITABLE_STR,
                {
                    { L"Extent", Kind::READ_ONLY_VECTOR, L"", { 0, 0, 340, 340 } },
                    { L"FontSizeMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"HitTest", Kind::ON_OFF, L"on", {} },
                    { L"PositionMode", Kind::AUTO_MANUAL, L"auto", {} },
                    { L"Selected", Kind::ON_OFF, L"off", {} },
                    { L"SelectionHighlight", Kind::ON_OFF, L"on", {} },
                } },
            // the older name of ContextMenuOpeningFcn
            { GO_PROPERTY_VALUE_UICONTEXTMENU_STR,
                { { L"Callback", Kind::ALIAS, L"ContextMenuOpeningFcn", {} } } },
            // the older names of Text and MenuSelectedFcn
            { GO_PROPERTY_VALUE_UIMENU_STR,
                {
                    { L"Callback", Kind::ALIAS, L"MenuSelectedFcn", {} },
                    { L"Label", Kind::ALIAS, L"Text", {} },
                } },
            { GO_PROPERTY_VALUE_UITAB_STR,
                {
                    { L"FontAngle", Kind::CHOICE, L"normal|italic", {} },
                    { L"FontColor", Kind::COLOR, L"", textColor },
                    { L"FontName", Kind::TEXT, L"Helvetica", {} },
                    { L"FontWeight", Kind::CHOICE, L"normal|bold", {} },
                } },
        };
        return table;
    }
    //=============================================================================
    // Hidden properties of every object type that has their target: the older names of
    // SizeChangedFcn on the figure and the containers, and of ContextMenu.
    const std::vector<HiddenEntry>&
    sharedEntries()
    {
        static const std::vector<HiddenEntry> entries = {
            { L"ResizeFcn", Kind::ALIAS, L"SizeChangedFcn", {} },
            { L"UIContextMenu", Kind::ALIAS, L"ContextMenu", {} },
        };
        return entries;
    }
    //=============================================================================
    const HiddenEntry*
    findEntry(const std::wstring& type, const std::wstring& name)
    {
        const auto& table = hiddenEntries();
        auto found = table.find(type);
        if (found != table.end()) {
            for (const auto& entry : found->second) {
                if (StringHelpers::iequals(entry.name, name)) {
                    return &entry;
                }
            }
        }
        for (const auto& entry : sharedEntries()) {
            if (StringHelpers::iequals(entry.name, name)) {
                return &entry;
            }
        }
        return nullptr;
    }
    //=============================================================================
    // Stands for another property of the same object.
    class GOAliasProperty : public GOGenericProperty
    {
        GraphicsObject* _owner;
        std::wstring _target;

        GOGenericProperty*
        target()
        {
            return _owner->findProperty(_target);
        }

    public:
        GOAliasProperty(GraphicsObject* owner, const std::wstring& target)
            : _owner(owner), _target(target)
        {
        }
        ArrayOf
        get() override
        {
            return target()->get();
        }
        std::wstring
        toWideString() override
        {
            return target()->toWideString();
        }
        void
        set(ArrayOf value) override
        {
            target()->set(value);
            GOGenericProperty::set(value);
        }
        std::vector<std::wstring>
        getDictionary() override
        {
            return target()->getDictionary();
        }
    };
    //=============================================================================
    class GOReadOnlyValueProperty : public GOGenericProperty
    {
        std::vector<double> _value;

    public:
        explicit GOReadOnlyValueProperty(const std::vector<double>& value) : _value(value) { }
        ArrayOf
        get() override
        {
            return ArrayOf::doubleRowVector(_value);
        }
        std::wstring
        toWideString() override
        {
            return L"";
        }
    };
    //=============================================================================
    class GOScreenPixelsPerInchProperty : public GOGenericProperty
    {
    public:
        ArrayOf
        get() override
        {
            GraphicsObject* root = getGraphicsRootObject();
            double value = 96.0;
            if (root && root->haveProperty(GO_SCREEN_PIXELS_PER_INCH_PROPERTY_NAME_STR)) {
                value = root->findScalarDoubleProperty(GO_SCREEN_PIXELS_PER_INCH_PROPERTY_NAME_STR);
            }
            return ArrayOf::doubleScalar(value);
        }
        std::wstring
        toWideString() override
        {
            return L"";
        }
    };
    //=============================================================================
    class GOIncreasingPairProperty : public GOTwoVectorProperty
    {
    public:
        void
        set(ArrayOf value) override
        {
            bool valid = value.isNumeric() && !value.isComplex() && value.elementCount() == 2;
            if (valid) {
                ArrayOf values(value);
                values.promoteType(NLS_DOUBLE);
                const double* data = static_cast<const double*>(values.dataPointer());
                valid = data[0] < data[1];
            }
            if (!valid) {
                Error(L"Nelson:graphics:expectedIncreasingLimits",
                    L"Limits must be two increasing numeric values.");
            }
            GOTwoVectorProperty::set(value);
        }
    };
    //=============================================================================
    std::wstring
    lowerLocation(GraphicsObject* colorBar)
    {
        std::wstring location = colorBar->findStringProperty(GO_LOCATION_PROPERTY_NAME_STR);
        StringHelpers::to_lower(location);
        return location;
    }
    //=============================================================================
    bool
    colorBarIsVertical(GraphicsObject* colorBar)
    {
        // as the colorbar draws itself: horizontal only at a north or south location
        std::wstring location = lowerLocation(colorBar);
        return !StringHelpers::starts_with(location, L"north")
            && !StringHelpers::starts_with(location, L"south");
    }
    //=============================================================================
    // Side the ruler is drawn on when AxisLocation is 'out'.
    std::wstring
    colorBarOuterSide(GraphicsObject* colorBar)
    {
        std::wstring location = lowerLocation(colorBar);
        if (StringHelpers::starts_with(location, L"west")) {
            return L"left";
        }
        if (StringHelpers::starts_with(location, L"north")) {
            return L"top";
        }
        if (StringHelpers::starts_with(location, L"south")) {
            return L"bottom";
        }
        return L"right";
    }
    //=============================================================================
    std::wstring
    oppositeSide(const std::wstring& side)
    {
        if (side == L"left") {
            return L"right";
        }
        if (side == L"right") {
            return L"left";
        }
        if (side == L"top") {
            return L"bottom";
        }
        return L"top";
    }
    //=============================================================================
    // Word given to a derived property, checked like an enumerated property.
    std::wstring
    chosenWord(const ArrayOf& value, const std::vector<std::wstring>& words)
    {
        GORestrictedStringProperty checker(words);
        checker.set(value);
        return checker.data();
    }
    //=============================================================================
    // X/YAxisLocation of a colorbar: the outer side of its Location, the other side
    // when AxisLocation is 'in'. A side given is read until Location or AxisLocation
    // changes; giving one while AxisLocation is automatic sets AxisLocation to 'in'.
    class GOColorBarRulerSideProperty : public GOGenericProperty
    {
        GraphicsObject* _owner;
        const std::vector<std::wstring> _words { L"left", L"right", L"top", L"bottom" };
        std::wstring _given;
        std::wstring _givenAtLocation;
        std::wstring _givenAtAxisLocation;

        std::wstring
        axisLocation()
        {
            return _owner->findStringProperty(GO_AXIS_LOCATION_PROPERTY_NAME_STR);
        }

    public:
        explicit GOColorBarRulerSideProperty(GraphicsObject* owner) : _owner(owner) { }
        ArrayOf
        get() override
        {
            return ArrayOf::characterArray(toWideString());
        }
        std::wstring
        toWideString() override
        {
            if (!_given.empty()) {
                if (_givenAtLocation == lowerLocation(_owner)
                    && _givenAtAxisLocation == axisLocation()) {
                    return _given;
                }
                // a new Location or AxisLocation drops the side given before
                _given.clear();
            }
            std::wstring side = colorBarOuterSide(_owner);
            return axisLocation() == GO_PROPERTY_VALUE_IN_STR ? oppositeSide(side) : side;
        }
        void
        set(ArrayOf value) override
        {
            std::wstring side = chosenWord(value, _words);
            if (_owner->isAuto(GO_AXIS_LOCATION_MODE_PROPERTY_NAME_STR)) {
                _owner->findProperty(GO_AXIS_LOCATION_PROPERTY_NAME_STR)
                    ->set(ArrayOf::characterArray(GO_PROPERTY_VALUE_IN_STR));
                _owner->findProperty(GO_AXIS_LOCATION_MODE_PROPERTY_NAME_STR)
                    ->set(ArrayOf::characterArray(GO_PROPERTY_VALUE_MANUAL_STR));
            }
            _given = side;
            _givenAtLocation = lowerLocation(_owner);
            _givenAtAxisLocation = axisLocation();
            GOGenericProperty::set(value);
        }
        std::vector<std::wstring>
        getDictionary() override
        {
            return _words;
        }
    };
    //=============================================================================
    // Orientation of a colorbar follows its Location; a value given keeps being read
    // until the Location changes.
    class GOColorBarOrientationProperty : public GOGenericProperty
    {
        GraphicsObject* _owner;
        const std::vector<std::wstring> _words { L"vertical", L"horizontal" };
        std::wstring _given;
        std::wstring _givenAtLocation;

    public:
        explicit GOColorBarOrientationProperty(GraphicsObject* owner) : _owner(owner) { }
        ArrayOf
        get() override
        {
            return ArrayOf::characterArray(toWideString());
        }
        std::wstring
        toWideString() override
        {
            if (!_given.empty() && _givenAtLocation == lowerLocation(_owner)) {
                return _given;
            }
            return colorBarIsVertical(_owner) ? L"vertical" : L"horizontal";
        }
        void
        set(ArrayOf value) override
        {
            _given = chosenWord(value, _words);
            _givenAtLocation = lowerLocation(_owner);
            GOGenericProperty::set(value);
        }
        std::vector<std::wstring>
        getDictionary() override
        {
            return _words;
        }
    };
    //=============================================================================
    // Colormap of a colorbar: the colormap of its axes until one is given to it.
    class GOColorBarColormapProperty : public GOArrayOfProperty
    {
        GraphicsObject* _owner;

    public:
        explicit GOColorBarColormapProperty(GraphicsObject* owner) : _owner(owner) { }
        ArrayOf
        get() override
        {
            if (!data().isEmpty()) {
                return data();
            }
            GOColorBar* colorBar = dynamic_cast<GOColorBar*>(_owner);
            int64 peerHandle = colorBar ? colorBar->getPeerAxesHandle() : 0;
            GraphicsObject* source = nullptr;
            if (peerHandle >= HANDLE_OFFSET_OBJECT && !isDeletedGraphicsObject(peerHandle)) {
                source = findGraphicsObject(peerHandle, false);
            }
            if (!source || !source->haveProperty(GO_COLOR_MAP_PROPERTY_NAME_STR)) {
                source = _owner->getParentFigure();
            }
            if (source && source->haveProperty(GO_COLOR_MAP_PROPERTY_NAME_STR)) {
                return source->findProperty(GO_COLOR_MAP_PROPERTY_NAME_STR)->get();
            }
            return ArrayOf::empty(0, 3);
        }
        void
        set(ArrayOf value) override
        {
            bool validType = value.isNumeric() && !value.isComplex() && !value.isSparse();
            bool validSize = value.nDims() == 2 && value.columns() == 3 && value.rows() > 0;
            bool validRange = validType && validSize;
            if (validRange && value.dataClass() != NLS_UINT8) {
                validRange = value.dataClass() == NLS_DOUBLE || value.dataClass() == NLS_SINGLE;
                ArrayOf values(value);
                values.promoteType(NLS_DOUBLE);
                const double* entries = static_cast<const double*>(values.dataPointer());
                for (indexType k = 0; k < values.elementCount() && validRange; ++k) {
                    validRange = entries[k] >= 0 && entries[k] <= 1;
                }
            }
            if (!validRange) {
                Error(L"Nelson:graphics:invalidColormap",
                    L"Colormap must be an Mx3 array of type single or double in the range [0 1], "
                    L"or an Mx3 array of type uint8.");
            }
            GOArrayOfProperty::set(value);
        }
    };
    //=============================================================================
    // A word of a list, empty until one is given (WaitStatus of a figure: 'waiting' while
    // uiwait waits, 'inactive' after).
    class GOEmptyUntilSetChoiceProperty : public GORestrictedStringProperty
    {
        bool _given = false;

    public:
        explicit GOEmptyUntilSetChoiceProperty(const std::vector<std::wstring>& words)
            : GORestrictedStringProperty(words)
        {
            // no word stored: setting the first word is a change
            GOStringProperty::set(ArrayOf::characterArray(L""));
        }
        ArrayOf
        get() override
        {
            return _given ? GORestrictedStringProperty::get() : ArrayOf::empty();
        }
        std::wstring
        toWideString() override
        {
            return _given ? GORestrictedStringProperty::toWideString() : L"";
        }
        void
        set(ArrayOf value) override
        {
            GORestrictedStringProperty::set(value);
            _given = true;
        }
    };
    //=============================================================================
    GOGenericProperty*
    makeProperty(GraphicsObject* go, const HiddenEntry& entry)
    {
        switch (entry.kind) {
        case Kind::AUTO_MANUAL: {
            GOGenericProperty* property = new GOAutoManualProperty;
            property->set(ArrayOf::characterArray(entry.text));
            return property;
        }
        case Kind::ON_OFF: {
            GOGenericProperty* property = new GOOnOffProperty;
            property->set(ArrayOf::characterArray(entry.text));
            return property;
        }
        case Kind::CHOICE: {
            std::vector<std::wstring> words;
            StringHelpers::split(words, entry.text, L'|');
            return new GORestrictedStringProperty(words);
        }
        case Kind::TEXT: {
            GOGenericProperty* property = new GOStringProperty;
            property->set(ArrayOf::characterArray(entry.text));
            return property;
        }
        case Kind::COLOR: {
            GOGenericProperty* property = new GOColorProperty;
            property->set(ArrayOf::doubleRowVector(entry.values));
            return property;
        }
        case Kind::INCREASING_PAIR: {
            GOGenericProperty* property = new GOIncreasingPairProperty;
            property->set(ArrayOf::doubleRowVector(entry.values));
            return property;
        }
        case Kind::READ_ONLY_VECTOR:
            return new GOReadOnlyValueProperty(entry.values);
        case Kind::SCREEN_PIXELS_PER_INCH:
            return new GOScreenPixelsPerInchProperty;
        case Kind::ALIAS:
            return new GOAliasProperty(go, entry.text);
        case Kind::COLORBAR_RULER_SIDE:
            return new GOColorBarRulerSideProperty(go);
        case Kind::COLORBAR_ORIENTATION:
            return new GOColorBarOrientationProperty(go);
        case Kind::COLORBAR_COLORMAP:
            return new GOColorBarColormapProperty(go);
        case Kind::WAIT_STATUS: {
            std::vector<std::wstring> words;
            StringHelpers::split(words, entry.text, L'|');
            return new GOEmptyUntilSetChoiceProperty(words);
        }
        }
        return nullptr;
    }
    //=============================================================================
    bool
    isReadOnly(Kind kind)
    {
        return kind == Kind::READ_ONLY_VECTOR || kind == Kind::SCREEN_PIXELS_PER_INCH;
    }
    //=============================================================================
} // namespace
//=============================================================================
void
registerReferenceHiddenProperties(GraphicsObject* go, wstringVector& added)
{
    auto add = [go, &added](const std::vector<HiddenEntry>& entries) {
        for (const auto& entry : entries) {
            if (go->findProperty(entry.name, false)) {
                continue;
            }
            if (entry.kind == Kind::ALIAS && !go->findProperty(entry.text, false)) {
                continue;
            }
            bool writable
                = entry.kind == Kind::ALIAS ? go->isWritable(entry.text) : !isReadOnly(entry.kind);
            go->registerProperty(makeProperty(go, entry), entry.name, writable, false);
            added.push_back(entry.name);
        }
    };
    const auto& table = hiddenEntries();
    auto found = table.find(go->getType());
    if (found != table.end()) {
        add(found->second);
    }
    add(sharedEntries());
}
//=============================================================================
bool
isReferenceHiddenExtraProperty(const std::wstring& type, const std::wstring& name)
{
    return findEntry(type, name) != nullptr;
}
//=============================================================================
bool
isReferenceHiddenDerivedProperty(const std::wstring& type, const std::wstring& name)
{
    const HiddenEntry* entry = findEntry(type, name);
    return entry
        && (entry->kind == Kind::ALIAS || entry->kind == Kind::COLORBAR_RULER_SIDE
            || entry->kind == Kind::COLORBAR_ORIENTATION || entry->kind == Kind::COLORBAR_COLORMAP);
}
//=============================================================================
std::wstring
referenceHiddenAliasTarget(const std::wstring& type, const std::wstring& name)
{
    const HiddenEntry* entry = findEntry(type, name);
    if (entry && entry->kind == Kind::ALIAS) {
        return entry->text;
    }
    return name;
}
//=============================================================================
void
markReferenceHiddenModeManual(GraphicsObject* go, const std::wstring& name)
{
    std::wstring modeName = name + L"Mode";
    const HiddenEntry* entry = findEntry(go->getType(), modeName);
    if (!entry || entry->kind != Kind::AUTO_MANUAL) {
        return;
    }
    GOGenericProperty* mode = go->findProperty(entry->name, false);
    if (mode) {
        mode->set(ArrayOf::characterArray(GO_PROPERTY_VALUE_MANUAL_STR));
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
