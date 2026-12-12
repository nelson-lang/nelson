//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <utility>
#include <vector>
#include "GOReferenceSurfaceMask.hpp"
#include "GOBrushData.hpp"
#include "GraphicsObject.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "StringHelpers.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
const wstringVector*
referenceSurfaceHiddenProperties(const std::wstring& type)
{
    if (type == GO_PROPERTY_VALUE_AREA_STR) {
        static const wstringVector hidden = { GO_ALPHA_DATA_MAPPING_PROPERTY_NAME_STR,
            GO_AMBIENT_STRENGTH_PROPERTY_NAME_STR, GO_BACK_FACE_LIGHTING_PROPERTY_NAME_STR,
            GO_C_DATA_PROPERTY_NAME_STR, GO_C_DATA_MAPPING_PROPERTY_NAME_STR,
            GO_C_DATA_MODE_PROPERTY_NAME_STR, GO_DIFFUSE_STRENGTH_PROPERTY_NAME_STR,
            GO_EDGE_LIGHTING_PROPERTY_NAME_STR, GO_FACE_LIGHTING_PROPERTY_NAME_STR,
            GO_FACE_NORMALS_PROPERTY_NAME_STR, GO_FACE_NORMALS_MODE_PROPERTY_NAME_STR,
            GO_FACE_VERTEX_ALPHA_DATA_PROPERTY_NAME_STR, GO_FACE_VERTEX_C_DATA_PROPERTY_NAME_STR,
            GO_FACE_VERTEX_C_DATA_MODE_PROPERTY_NAME_STR, GO_FACES_PROPERTY_NAME_STR,
            GO_LINE_JOIN_PROPERTY_NAME_STR, GO_MARKER_PROPERTY_NAME_STR,
            GO_MARKER_EDGE_COLOR_PROPERTY_NAME_STR, GO_MARKER_FACE_COLOR_PROPERTY_NAME_STR,
            GO_MARKER_SIZE_PROPERTY_NAME_STR, GO_SPECULAR_COLOR_REFLECTANCE_PROPERTY_NAME_STR,
            GO_SPECULAR_EXPONENT_PROPERTY_NAME_STR, GO_SPECULAR_STRENGTH_PROPERTY_NAME_STR,
            GO_VERTEX_NORMALS_PROPERTY_NAME_STR, GO_VERTEX_NORMALS_MODE_PROPERTY_NAME_STR,
            GO_VERTICES_PROPERTY_NAME_STR, GO_Y_DATA_MODE_PROPERTY_NAME_STR,
            GO_Z_DATA_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_PATCH_STR) {
        static const wstringVector hidden
            = { GO_X_DATA_MODE_PROPERTY_NAME_STR, GO_Y_DATA_MODE_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_HISTOGRAM_STR) {
        static const wstringVector hidden
            = { GO_BAR_WIDTH_PROPERTY_NAME_STR, GO_CATEGORIES_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_SURFACE_STR) {
        static const wstringVector hidden
            = { GO_INTERPOLATION_PROPERTY_NAME_STR, GO_MAX_RENDERED_RESOLUTION_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_IMAGE_STR || type == GO_PROPERTY_VALUE_LIGHT_STR
        || type == GO_PROPERTY_VALUE_RECTANGLE_STR) {
        static const wstringVector hidden = { GO_ANNOTATION_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_IMPLICIT_FUNCTION_LINE_STR) {
        static const wstringVector hidden
            = { GO_CONTOUR_MATRIX_PROPERTY_NAME_STR, GO_EDGE_ALPHA_PROPERTY_NAME_STR,
                  GO_EDGE_COLOR_PROPERTY_NAME_STR, GO_FACE_ALPHA_PROPERTY_NAME_STR,
                  GO_FACE_COLOR_PROPERTY_NAME_STR, GO_FILL_PROPERTY_NAME_STR,
                  GO_FLOATING_PROPERTY_NAME_STR, GO_LABEL_COLOR_PROPERTY_NAME_STR,
                  GO_LABEL_FORMAT_PROPERTY_NAME_STR, GO_LABEL_SPACING_PROPERTY_NAME_STR,
                  GO_LEVEL_LIST_PROPERTY_NAME_STR, GO_LEVEL_LIST_MODE_PROPERTY_NAME_STR,
                  GO_LEVEL_STEP_PROPERTY_NAME_STR, GO_LEVEL_STEP_MODE_PROPERTY_NAME_STR,
                  GO_LINE_COLOR_PROPERTY_NAME_STR, GO_SHOW_TEXT_PROPERTY_NAME_STR,
                  GO_TEXT_LIST_PROPERTY_NAME_STR, GO_TEXT_LIST_MODE_PROPERTY_NAME_STR,
                  GO_TEXT_STEP_PROPERTY_NAME_STR, GO_TEXT_STEP_MODE_PROPERTY_NAME_STR,
                  GO_X_DATA_MODE_PROPERTY_NAME_STR, GO_X_DATA_SOURCE_PROPERTY_NAME_STR,
                  GO_Y_DATA_MODE_PROPERTY_NAME_STR, GO_Y_DATA_SOURCE_PROPERTY_NAME_STR,
                  GO_Z_DATA_SOURCE_PROPERTY_NAME_STR, GO_Z_LOCATION_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_FUNCTION_SURFACE_STR
        || type == GO_PROPERTY_VALUE_PARAMETERIZED_FUNCTION_SURFACE_STR) {
        static const wstringVector hidden
            = { GO_ALIGN_VERTEX_CENTERS_PROPERTY_NAME_STR, GO_ALPHA_DATA_PROPERTY_NAME_STR,
                  GO_ALPHA_DATA_MAPPING_PROPERTY_NAME_STR, GO_BACK_FACE_LIGHTING_PROPERTY_NAME_STR,
                  GO_C_DATA_PROPERTY_NAME_STR, GO_C_DATA_MAPPING_PROPERTY_NAME_STR,
                  GO_C_DATA_MODE_PROPERTY_NAME_STR, GO_C_DATA_SOURCE_PROPERTY_NAME_STR,
                  GO_CLIPPING_PROPERTY_NAME_STR, GO_EDGE_ALPHA_PROPERTY_NAME_STR,
                  GO_EDGE_LIGHTING_PROPERTY_NAME_STR, GO_FACE_LIGHTING_PROPERTY_NAME_STR,
                  GO_FACE_NORMALS_PROPERTY_NAME_STR, GO_FACE_NORMALS_MODE_PROPERTY_NAME_STR,
                  GO_INTERPOLATION_PROPERTY_NAME_STR, GO_MAX_RENDERED_RESOLUTION_PROPERTY_NAME_STR,
                  GO_MESH_STYLE_PROPERTY_NAME_STR, GO_VERTEX_NORMALS_PROPERTY_NAME_STR,
                  GO_VERTEX_NORMALS_MODE_PROPERTY_NAME_STR, GO_X_DATA_MODE_PROPERTY_NAME_STR,
                  GO_X_DATA_SOURCE_PROPERTY_NAME_STR, GO_Y_DATA_MODE_PROPERTY_NAME_STR,
                  GO_Y_DATA_SOURCE_PROPERTY_NAME_STR, GO_Z_DATA_SOURCE_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_FUNCTION_CONTOUR_STR) {
        static const wstringVector hidden
            = { GO_CLIPPING_PROPERTY_NAME_STR, GO_EDGE_ALPHA_PROPERTY_NAME_STR,
                  GO_EDGE_COLOR_PROPERTY_NAME_STR, GO_FACE_ALPHA_PROPERTY_NAME_STR,
                  GO_FACE_COLOR_PROPERTY_NAME_STR, GO_FLOATING_PROPERTY_NAME_STR,
                  GO_LABEL_COLOR_PROPERTY_NAME_STR, GO_LABEL_FORMAT_PROPERTY_NAME_STR,
                  GO_LABEL_SPACING_PROPERTY_NAME_STR, GO_SHOW_TEXT_PROPERTY_NAME_STR,
                  GO_TEXT_LIST_PROPERTY_NAME_STR, GO_TEXT_LIST_MODE_PROPERTY_NAME_STR,
                  GO_TEXT_STEP_PROPERTY_NAME_STR, GO_TEXT_STEP_MODE_PROPERTY_NAME_STR,
                  GO_X_DATA_MODE_PROPERTY_NAME_STR, GO_X_DATA_SOURCE_PROPERTY_NAME_STR,
                  GO_Y_DATA_MODE_PROPERTY_NAME_STR, GO_Y_DATA_SOURCE_PROPERTY_NAME_STR,
                  GO_Z_DATA_SOURCE_PROPERTY_NAME_STR, GO_Z_LOCATION_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_FUNCTION_LINE_STR
        || type == GO_PROPERTY_VALUE_PARAMETERIZED_FUNCTION_LINE_STR) {
        static const wstringVector hidden
            = { GO_AFFECT_AUTO_LIMITS_PROPERTY_NAME_STR, GO_ALIGN_VERTEX_CENTERS_PROPERTY_NAME_STR,
                  GO_LINE_JOIN_PROPERTY_NAME_STR, GO_MARKER_INDICES_PROPERTY_NAME_STR,
                  GO_R_DATA_PROPERTY_NAME_STR, GO_R_DATA_MODE_PROPERTY_NAME_STR,
                  GO_R_DATA_SOURCE_PROPERTY_NAME_STR, GO_R_VARIABLE_PROPERTY_NAME_STR,
                  GO_SOURCE_TABLE_PROPERTY_NAME_STR, GO_THETA_DATA_PROPERTY_NAME_STR,
                  GO_THETA_DATA_MODE_PROPERTY_NAME_STR, GO_THETA_DATA_SOURCE_PROPERTY_NAME_STR,
                  GO_THETA_VARIABLE_PROPERTY_NAME_STR, GO_X_DATA_MODE_PROPERTY_NAME_STR,
                  GO_X_DATA_SOURCE_PROPERTY_NAME_STR, GO_X_VARIABLE_PROPERTY_NAME_STR,
                  GO_Y_DATA_MODE_PROPERTY_NAME_STR, GO_Y_DATA_SOURCE_PROPERTY_NAME_STR,
                  GO_Y_VARIABLE_PROPERTY_NAME_STR, GO_Z_DATA_MODE_PROPERTY_NAME_STR,
                  GO_Z_DATA_SOURCE_PROPERTY_NAME_STR, GO_Z_VARIABLE_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_COMPASS_PLOT_STR) {
        static const wstringVector hidden = { GO_AFFECT_AUTO_LIMITS_PROPERTY_NAME_STR,
            GO_ALIGN_VERTEX_CENTERS_PROPERTY_NAME_STR, GO_LINE_JOIN_PROPERTY_NAME_STR,
            GO_MARKER_PROPERTY_NAME_STR, GO_MARKER_EDGE_COLOR_PROPERTY_NAME_STR,
            GO_MARKER_FACE_COLOR_PROPERTY_NAME_STR, GO_MARKER_INDICES_PROPERTY_NAME_STR,
            GO_MARKER_MODE_PROPERTY_NAME_STR, GO_MARKER_SIZE_PROPERTY_NAME_STR,
            GO_R_DATA_SOURCE_PROPERTY_NAME_STR, GO_THETA_DATA_SOURCE_PROPERTY_NAME_STR,
            GO_X_DATA_PROPERTY_NAME_STR, GO_X_DATA_MODE_PROPERTY_NAME_STR,
            GO_X_DATA_SOURCE_PROPERTY_NAME_STR, GO_X_VARIABLE_PROPERTY_NAME_STR,
            GO_Y_DATA_PROPERTY_NAME_STR, GO_Y_DATA_MODE_PROPERTY_NAME_STR,
            GO_Y_DATA_SOURCE_PROPERTY_NAME_STR, GO_Y_VARIABLE_PROPERTY_NAME_STR,
            GO_Z_DATA_PROPERTY_NAME_STR, GO_Z_DATA_MODE_PROPERTY_NAME_STR,
            GO_Z_DATA_SOURCE_PROPERTY_NAME_STR, GO_Z_VARIABLE_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_CONTOUR_STR) {
        static const wstringVector hidden = { GO_FILL_PROPERTY_NAME_STR,
            GO_FLOATING_PROPERTY_NAME_STR, GO_LINE_COLOR_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_HEATMAP_STR || type == GO_PROPERTY_VALUE_PARALLEL_PLOT_STR
        || type == GO_PROPERTY_VALUE_WORD_CLOUD_STR) {
        static const wstringVector hidden = { GO_ANNOTATION_PROPERTY_NAME_STR,
            GO_BEING_DELETED_PROPERTY_NAME_STR, GO_BUSY_ACTION_PROPERTY_NAME_STR,
            GO_BUTTON_DOWN_FCN_PROPERTY_NAME_STR, GO_CHILDREN_PROPERTY_NAME_STR,
            GO_CONTEXT_MENU_PROPERTY_NAME_STR, GO_CREATE_FCN_PROPERTY_NAME_STR,
            GO_DELETE_FCN_PROPERTY_NAME_STR, GO_DISPLAY_NAME_PROPERTY_NAME_STR,
            GO_HIT_TEST_PROPERTY_NAME_STR, GO_INTERRUPTIBLE_PROPERTY_NAME_STR,
            GO_PICKABLE_PARTS_PROPERTY_NAME_STR, GO_SELECTED_PROPERTY_NAME_STR,
            GO_SELECTION_HIGHLIGHT_PROPERTY_NAME_STR, GO_TAG_PROPERTY_NAME_STR,
            GO_TYPE_PROPERTY_NAME_STR, GO_USER_DATA_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_STACKED_LINE_CHART_STR) {
        static const wstringVector hidden = { GO_BEING_DELETED_PROPERTY_NAME_STR,
            GO_BUSY_ACTION_PROPERTY_NAME_STR, GO_CHILDREN_PROPERTY_NAME_STR,
            GO_CREATE_FCN_PROPERTY_NAME_STR, GO_DELETE_FCN_PROPERTY_NAME_STR,
            GO_INTERRUPTIBLE_PROPERTY_NAME_STR, GO_TAG_PROPERTY_NAME_STR, GO_TYPE_PROPERTY_NAME_STR,
            GO_USER_DATA_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_STAIR_STR) {
        static const wstringVector hidden
            = { GO_AFFECT_AUTO_LIMITS_PROPERTY_NAME_STR, GO_ALIGN_VERTEX_CENTERS_PROPERTY_NAME_STR,
                  GO_LINE_JOIN_PROPERTY_NAME_STR, GO_MARKER_INDICES_PROPERTY_NAME_STR,
                  GO_R_DATA_PROPERTY_NAME_STR, GO_R_DATA_MODE_PROPERTY_NAME_STR,
                  GO_R_DATA_SOURCE_PROPERTY_NAME_STR, GO_R_VARIABLE_PROPERTY_NAME_STR,
                  GO_THETA_DATA_PROPERTY_NAME_STR, GO_THETA_DATA_MODE_PROPERTY_NAME_STR,
                  GO_THETA_DATA_SOURCE_PROPERTY_NAME_STR, GO_THETA_VARIABLE_PROPERTY_NAME_STR,
                  GO_Z_DATA_PROPERTY_NAME_STR, GO_Z_DATA_MODE_PROPERTY_NAME_STR,
                  GO_Z_DATA_SOURCE_PROPERTY_NAME_STR, GO_Z_VARIABLE_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_BUBBLE_CHART_STR) {
        static const wstringVector hidden = { GO_R_DATA_PROPERTY_NAME_STR,
            GO_R_DATA_MODE_PROPERTY_NAME_STR, GO_R_DATA_SOURCE_PROPERTY_NAME_STR,
            GO_R_JITTER_PROPERTY_NAME_STR, GO_R_JITTER_DIRECTION_PROPERTY_NAME_STR,
            GO_R_JITTER_WIDTH_PROPERTY_NAME_STR, GO_R_VARIABLE_PROPERTY_NAME_STR,
            GO_THETA_DATA_PROPERTY_NAME_STR, GO_THETA_DATA_MODE_PROPERTY_NAME_STR,
            GO_THETA_DATA_SOURCE_PROPERTY_NAME_STR, GO_THETA_JITTER_PROPERTY_NAME_STR,
            GO_THETA_JITTER_DIRECTION_PROPERTY_NAME_STR, GO_THETA_JITTER_WIDTH_PROPERTY_NAME_STR,
            GO_THETA_VARIABLE_PROPERTY_NAME_STR, GO_X_JITTER_WIDTH_MODE_PROPERTY_NAME_STR,
            GO_Y_JITTER_WIDTH_MODE_PROPERTY_NAME_STR, GO_Z_JITTER_WIDTH_MODE_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_UIBUTTON_STR || type == GO_PROPERTY_VALUE_UISTATEBUTTON_STR
        || type == GO_PROPERTY_VALUE_UICHECKBOX_STR || type == GO_PROPERTY_VALUE_UIDATEPICKER_STR
        || type == GO_PROPERTY_VALUE_UIDROPDOWN_STR || type == GO_PROPERTY_VALUE_UIEDITFIELD_STR
        || type == GO_PROPERTY_VALUE_UINUMERICEDITFIELD_STR || type == GO_PROPERTY_VALUE_UIGAUGE_STR
        || type == GO_PROPERTY_VALUE_UILINEARGAUGE_STR || type == GO_PROPERTY_VALUE_UIKNOB_STR
        || type == GO_PROPERTY_VALUE_UIDISCRETEKNOB_STR || type == GO_PROPERTY_VALUE_UILABEL_STR
        || type == GO_PROPERTY_VALUE_UILAMP_STR || type == GO_PROPERTY_VALUE_UILISTBOX_STR
        || type == GO_PROPERTY_VALUE_UISLIDER_STR || type == GO_PROPERTY_VALUE_UIRANGESLIDER_STR
        || type == GO_PROPERTY_VALUE_UISPINNER_STR || type == GO_PROPERTY_VALUE_UISWITCH_STR
        || type == GO_PROPERTY_VALUE_UIROCKERSWITCH_STR
        || type == GO_PROPERTY_VALUE_UITOGGLESWITCH_STR || type == GO_PROPERTY_VALUE_UITEXTAREA_STR
        || type == GO_PROPERTY_VALUE_UITREE_STR || type == GO_PROPERTY_VALUE_UIIMAGE_STR
        || type == GO_PROPERTY_VALUE_UIHYPERLINK_STR
        || type == GO_PROPERTY_VALUE_UICOLORPICKER_STR) {
        static const wstringVector hidden = { GO_UNITS_PROPERTY_NAME_STR };
        return &hidden;
    }
    // Radio and toggle buttons live in a button group, not a grid: they expose neither
    // Units nor Layout.
    if (type == GO_PROPERTY_VALUE_UIRADIOBUTTON_STR
        || type == GO_PROPERTY_VALUE_UITOGGLEBUTTON_STR) {
        static const wstringVector hidden
            = { GO_UNITS_PROPERTY_NAME_STR, GO_LAYOUT_PROPERTY_NAME_STR };
        return &hidden;
    }
    // A grid layout is a passive layout manager: it exposes neither Units nor Enable on it.
    if (type == GO_PROPERTY_VALUE_UIGRIDLAYOUT_STR) {
        static const wstringVector hidden
            = { GO_UNITS_PROPERTY_NAME_STR, GO_ENABLE_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_UIBUTTONGROUP_STR || type == GO_PROPERTY_VALUE_UIPANEL_STR) {
        static const wstringVector hidden
            = { GO_FONT_COLOR_PROPERTY_NAME_STR, GO_SHADOW_COLOR_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_UITABLE_STR) {
        static const wstringVector hidden = { GO_FONT_COLOR_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_FIGURE_STR) {
        static const wstringVector hidden = { GO_SELECTION_HIGHLIGHT_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_BUBBLE_LEGEND_STR) {
        static const wstringVector hidden = { GO_FONT_SIZE_MODE_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_UITAB_STR) {
        static const wstringVector hidden = { GO_ENABLE_PROPERTY_NAME_STR,
            GO_LAYOUT_PROPERTY_NAME_STR, GO_VISIBLE_PROPERTY_NAME_STR };
        return &hidden;
    }
    if (type == GO_PROPERTY_VALUE_UITABGROUP_STR) {
        static const wstringVector hidden = { GO_ENABLE_PROPERTY_NAME_STR };
        return &hidden;
    }
    return nullptr;
}
//=============================================================================
bool
isInternalHiddenProperty(const std::wstring& name)
{
    static const wstringVector internal = { GO_BAR_BASE_DATA_PROPERTY_NAME_STR,
        GO_CALLBACK_PROPERTY_NAME_STR, GO_CHART_PANEL_PROPERTY_NAME_STR,
        GO_CHILDREN_PROPERTY_NAME_STR, GO_COMMAND_WINDOW_SIZE_PROPERTY_NAME_STR,
        GO_COORDINATE_RULER_LENGTH_PROPERTY_NAME_STR, GO_DEFAULT_FIGURE_ALPHAMAP_PROPERTY_NAME_STR,
        GO_DEFAULT_FIGURE_COLORMAP_PROPERTY_NAME_STR, GO_DEVICE_PIXEL_RATIO_PROPERTY_NAME_STR,
        GO_DRAW_LATER_PROPERTY_NAME_STR, GO_FORMAT_PROPERTY_NAME_STR,
        GO_LEGEND_ROOM_PROPERTY_NAME_STR, GO_FORMAT_SPACING_PROPERTY_NAME_STR,
        GO_PEER_INDEX_PROPERTY_NAME_STR, GO_POLAR_AXES_PROPERTY_NAME_STR,
        GO_PRIMITIVE_PROPERTY_NAME_STR, GO_SCROLLABLE_VIEWPORT_LOCATION_MODE_PROPERTY_NAME_STR,
        GO_X_AXIS_DATETIME_FORMAT_PROPERTY_NAME_STR, GO_Y_AXIS_DATETIME_FORMAT_PROPERTY_NAME_STR,
        GO_Z_AXIS_DATETIME_FORMAT_PROPERTY_NAME_STR, GO_X_AXIS_DURATION_UNIT_PROPERTY_NAME_STR,
        GO_X_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_Y_AXIS_DURATION_UNIT_PROPERTY_NAME_STR,
        GO_Y_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_YY_AXIS_PROPERTY_NAME_STR,
        GO_Z_AXIS_DURATION_UNIT_PROPERTY_NAME_STR, GO_Z_AXIS_SCALE_KIND_PROPERTY_NAME_STR };
    return std::any_of(internal.begin(), internal.end(),
        [&name](const std::wstring& element) { return StringHelpers::iequals(element, name); });
}
//=============================================================================
bool
isPrimitiveGraphicsObject(GraphicsObject* go)
{
    return go != nullptr && go->haveProperty(GO_PRIMITIVE_PROPERTY_NAME_STR)
        && go->stringCheck(GO_PRIMITIVE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
}
//=============================================================================
bool
isPrimitiveMissingProperty(GraphicsObject* go, const std::wstring& name)
{
    if (!isPrimitiveGraphicsObject(go)) {
        return false;
    }
    // nor can they be brushed
    static const wstringVector lineMissing
        = { GO_BRUSH_DATA_PROPERTY_NAME_STR, GO_BRUSH_COLOR_PROPERTY_NAME_STR,
              GO_DATA_TIP_TEMPLATE_PROPERTY_NAME_STR, GO_SOURCE_TABLE_PROPERTY_NAME_STR,
              GO_X_DATA_SOURCE_PROPERTY_NAME_STR, GO_Y_DATA_SOURCE_PROPERTY_NAME_STR,
              GO_Z_DATA_SOURCE_PROPERTY_NAME_STR, GO_X_VARIABLE_PROPERTY_NAME_STR,
              GO_Y_VARIABLE_PROPERTY_NAME_STR, GO_Z_VARIABLE_PROPERTY_NAME_STR };
    static const wstringVector surfaceMissing = { GO_BRUSH_DATA_PROPERTY_NAME_STR,
        GO_BRUSH_COLOR_PROPERTY_NAME_STR, GO_C_DATA_SOURCE_PROPERTY_NAME_STR,
        GO_DATA_TIP_TEMPLATE_PROPERTY_NAME_STR, GO_X_DATA_SOURCE_PROPERTY_NAME_STR,
        GO_Y_DATA_SOURCE_PROPERTY_NAME_STR, GO_Z_DATA_SOURCE_PROPERTY_NAME_STR };
    const wstringVector* missing = nullptr;
    if (go->isType(GO_PROPERTY_VALUE_LINE_STR)) {
        missing = &lineMissing;
    } else if (go->isType(GO_PROPERTY_VALUE_SURFACE_STR)) {
        missing = &surfaceMissing;
    } else {
        return false;
    }
    return std::any_of(missing->begin(), missing->end(),
        [&name](const std::wstring& element) { return StringHelpers::iequals(element, name); });
}
//=============================================================================
bool
isReferenceHiddenProperty(const std::wstring& type, const std::wstring& name)
{
    static const std::vector<std::pair<std::wstring, wstringVector>> hidden = {
        { GO_PROPERTY_VALUE_FIGURE_STR, { GO_SELECTION_HIGHLIGHT_PROPERTY_NAME_STR } },
        { GO_PROPERTY_VALUE_AXES_STR, { GO_POSITION_MODE_PROPERTY_NAME_STR } },
        { GO_PROPERTY_VALUE_POLAR_AXES_STR,
            { GO_AMBIENT_LIGHT_COLOR_PROPERTY_NAME_STR, GO_CLIPPING_STYLE_PROPERTY_NAME_STR,
                GO_POSITION_MODE_PROPERTY_NAME_STR, GO_VIEW_PROPERTY_NAME_STR } },
        { GO_PROPERTY_VALUE_LINE_STR,
            { GO_X_DATA_MODE_PROPERTY_NAME_STR, GO_Y_DATA_MODE_PROPERTY_NAME_STR,
                GO_Z_DATA_MODE_PROPERTY_NAME_STR } },
        { GO_PROPERTY_VALUE_PATCH_STR,
            { GO_X_DATA_MODE_PROPERTY_NAME_STR, GO_Y_DATA_MODE_PROPERTY_NAME_STR } },
        { GO_PROPERTY_VALUE_SCATTER_STR,
            { GO_X_JITTER_WIDTH_MODE_PROPERTY_NAME_STR, GO_Y_JITTER_WIDTH_MODE_PROPERTY_NAME_STR,
                GO_Z_JITTER_WIDTH_MODE_PROPERTY_NAME_STR } },
        { GO_PROPERTY_VALUE_AREA_STR,
            { GO_C_DATA_PROPERTY_NAME_STR, GO_C_DATA_MAPPING_PROPERTY_NAME_STR,
                GO_C_DATA_MODE_PROPERTY_NAME_STR, GO_Y_DATA_MODE_PROPERTY_NAME_STR } },
        { GO_PROPERTY_VALUE_LEGEND_STR,
            { GO_FONT_SIZE_MODE_PROPERTY_NAME_STR, GO_ITEM_TOKEN_SIZE_PROPERTY_NAME_STR } },
        { GO_PROPERTY_VALUE_COLORBAR_STR, { GO_FONT_SIZE_MODE_PROPERTY_NAME_STR } },
        { GO_PROPERTY_VALUE_UIBUTTONGROUP_STR,
            { GO_SELECTED_PROPERTY_NAME_STR, GO_SHADOW_COLOR_PROPERTY_NAME_STR } },
        { GO_PROPERTY_VALUE_UIPANEL_STR, { GO_SHADOW_COLOR_PROPERTY_NAME_STR } },
        { GO_PROPERTY_VALUE_BUBBLE_LEGEND_STR, { GO_FONT_SIZE_MODE_PROPERTY_NAME_STR } },
        { GO_PROPERTY_VALUE_CONTOUR_STR,
            { GO_FILL_PROPERTY_NAME_STR, GO_LINE_COLOR_PROPERTY_NAME_STR } },
        { GO_PROPERTY_VALUE_BUBBLE_CHART_STR,
            { GO_X_JITTER_WIDTH_MODE_PROPERTY_NAME_STR, GO_Y_JITTER_WIDTH_MODE_PROPERTY_NAME_STR,
                GO_Z_JITTER_WIDTH_MODE_PROPERTY_NAME_STR } },
        { GO_PROPERTY_VALUE_HEATMAP_STR, { GO_TYPE_PROPERTY_NAME_STR } },
    };
    for (const auto& entry : hidden) {
        if (entry.first == type) {
            return std::any_of(
                entry.second.begin(), entry.second.end(), [&name](const std::wstring& element) {
                    return StringHelpers::iequals(element, name);
                });
        }
    }
    return false;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
