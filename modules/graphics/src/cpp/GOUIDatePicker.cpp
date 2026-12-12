//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cmath>
#include "GOUIDatePicker.h"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOCallbackProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOStringProperty.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// serial values of 01-Jan-0000 and 31-Dec-9999, the widest Limits
static const double FIRST_DAY = 1;
static const double LAST_DAY = 3652425;
//=============================================================================
static ArrayOf
makeDatetime(const std::vector<double>& serialValues, const Dimensions& dims)
{
    double* data = static_cast<double*>(ArrayOf::allocateArrayOf(NLS_DOUBLE, serialValues.size()));
    std::copy(serialValues.begin(), serialValues.end(), data);
    wstringVector fieldnames = { L"SerialValue", L"FormatValue", L"TimeZoneValue" };
    ArrayOfVector fieldvalues;
    fieldvalues << ArrayOf(NLS_DOUBLE, dims, data);
    fieldvalues << ArrayOf::characterArray(L"dd-MMM-uuuu");
    fieldvalues << ArrayOf::characterArray(L"");
    return ArrayOf::classArray(L"datetime", fieldnames, fieldvalues);
}
//=============================================================================
static ArrayOf
makeDatetime(double serialValue)
{
    return makeDatetime({ serialValue }, Dimensions(1, 1));
}
//=============================================================================
static bool
isDatetime(const ArrayOf& value)
{
    return value.isClassType() && value.classType() == "datetime";
}
//=============================================================================
static std::vector<double>
serialValues(const ArrayOf& value)
{
    ArrayOf serial = ArrayOf(value).field("SerialValue");
    if (!serial.isNumeric()) {
        return {};
    }
    serial.promoteType(NLS_DOUBLE);
    return serial.asDoubleVector();
}
//=============================================================================
namespace {
    //=========================================================================
    // Limits: an increasing pair of dates within the years 0000 to 9999
    class DatePickerLimitsProperty : public GOArrayOfProperty
    {
    public:
        void
        set(ArrayOf value) override
        {
            std::vector<double> limits
                = isDatetime(value) ? serialValues(value) : std::vector<double> {};
            if (limits.size() != 2 || !(limits[0] < limits[1]) || limits[0] < FIRST_DAY
                || limits[1] >= LAST_DAY + 1) {
                Error(L"Nelson:uidatepicker:invalidLimits",
                    L"Limits expected as an increasing 1-by-2 datetime array within the "
                    L"years 0000 to 9999.");
            }
            GOArrayOfProperty::set(value);
        }
    };
    //=========================================================================
    // Value: NaT, or a date within the Limits of the picker
    class DatePickerValueProperty : public GOArrayOfProperty
    {
        GraphicsObject* _picker;

    public:
        explicit DatePickerValueProperty(GraphicsObject* picker) : _picker(picker) { }
        void
        set(ArrayOf value) override
        {
            std::vector<double> date
                = isDatetime(value) ? serialValues(value) : std::vector<double> {};
            bool valid = date.size() == 1;
            if (valid && !std::isnan(date[0])) {
                std::vector<double> limits
                    = serialValues(_picker->findProperty(GO_LIMITS_PROPERTY_NAME_STR)->get());
                valid = std::isfinite(date[0])
                    && (limits.size() != 2
                        || (date[0] >= limits[0] && date[0] < std::floor(limits[1]) + 1));
            }
            if (!valid) {
                Error(L"Nelson:uidatepicker:invalidValue",
                    L"Value expected as NaT or a finite datetime within Limits.");
            }
            GOArrayOfProperty::set(value);
        }
    };
    //=========================================================================
    // DisabledDates: a datetime array; [] gives no date
    class DatePickerDisabledDatesProperty : public GOArrayOfProperty
    {
    public:
        void
        set(ArrayOf value) override
        {
            if (!isDatetime(value)) {
                if (!value.isEmpty() || value.isClassType()) {
                    Error(L"Nelson:uidatepicker:invalidDisabledDates",
                        L"DisabledDates expected as a datetime array.");
                }
                value = makeDatetime({}, Dimensions(0, 0));
            }
            GOArrayOfProperty::set(value);
        }
    };
    //=========================================================================
} // namespace
//=============================================================================
GOUIDatePicker::GOUIDatePicker()
{
    constructProperties();
    setupDefaults();
}
//=============================================================================
std::wstring
GOUIDatePicker::getType()
{
    return GO_PROPERTY_VALUE_UIDATEPICKER_STR;
}
//=============================================================================
std::string
GOUIDatePicker::getClassName()
{
    return GO_CLASS_NAME_UI_DATEPICKER_STR;
}
//=============================================================================
void
GOUIDatePicker::constructProperties()
{
    registerUIComponentCommonProperties();
    registerProperty(new DatePickerValueProperty(this), GO_VALUE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_DISPLAY_FORMAT_PROPERTY_NAME_STR);
    registerProperty(new DatePickerLimitsProperty, GO_LIMITS_PROPERTY_NAME_STR);
    registerProperty(new DatePickerDisabledDatesProperty, GO_DISABLED_DATES_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_DISABLED_DAYS_OF_WEEK_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_EDITABLE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_PLACEHOLDER_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_VALUE_CHANGED_FCN_PROPERTY_NAME_STR);
    sortProperties();
}
//=============================================================================
void
GOUIDatePicker::setupDefaults()
{
    setupUIComponentCommonDefaults(100, 100, 150, 22);
    setThreeVectorDefault(GO_BACKGROUND_COLOR_PROPERTY_NAME_STR, 1, 1, 1);
    GOArrayOfProperty* value
        = static_cast<GOArrayOfProperty*>(findProperty(GO_VALUE_PROPERTY_NAME_STR));
    value->data(makeDatetime(std::nan(""))); // NaT
    setStringDefault(GO_DISPLAY_FORMAT_PROPERTY_NAME_STR, L"dd-MMM-uuuu");
    GOArrayOfProperty* disabledDates
        = static_cast<GOArrayOfProperty*>(findProperty(GO_DISABLED_DATES_PROPERTY_NAME_STR));
    disabledDates->data(makeDatetime({}, Dimensions(0, 0)));
    GOArrayOfProperty* limits
        = static_cast<GOArrayOfProperty*>(findProperty(GO_LIMITS_PROPERTY_NAME_STR));
    limits->data(makeDatetime({ FIRST_DAY, LAST_DAY }, Dimensions(1, 2)));
    GOArrayOfProperty* disabledDays
        = static_cast<GOArrayOfProperty*>(findProperty(GO_DISABLED_DAYS_OF_WEEK_PROPERTY_NAME_STR));
    disabledDays->data(ArrayOf::empty(0, 0));
    setRestrictedStringDefault(GO_EDITABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setStringDefault(GO_PLACEHOLDER_PROPERTY_NAME_STR, L"");
}
//=============================================================================
void
GOUIDatePicker::onUserDateChanged(double serialDate)
{
    if (isProgrammaticChange()) {
        return;
    }
    GOArrayOfProperty* valueProperty
        = static_cast<GOArrayOfProperty*>(findProperty(GO_VALUE_PROPERTY_NAME_STR));
    ArrayOf previousValue = valueProperty->data();
    ArrayOf newValue = makeDatetime(serialDate);
    valueProperty->data(newValue);
    wstringVector fieldNames = { L"Value", L"PreviousValue" };
    ArrayOfVector fieldValues;
    fieldValues << newValue;
    fieldValues << previousValue;
    emitCallbackEvent(GO_VALUE_CHANGED_FCN_PROPERTY_NAME_STR, L"ValueChangedData", L"ValueChanged",
        fieldNames, fieldValues);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
