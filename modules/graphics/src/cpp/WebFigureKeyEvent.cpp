//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOCallbackProperty.hpp"
#include "GOFigure.hpp"
#include "GOFigureHost.hpp"
#include "GOFiguresManager.hpp"
#include "GOHelpers.hpp"
#include "GOUIControl.h"
#include "GOPropertyNames.hpp"
#include "GOStringVectorProperty.hpp"
#include "Types.hpp"
#include "WebFigureBridgeExports.hpp"
#include "characters_encoding.hpp"
//=============================================================================
extern "C"
{
    //=============================================================================
    NLSGRAPHICS_IMPEXP bool
    nlsWebGuiFigureKeyEvent(int64_t handle, bool pressed, const char* character, const char* key,
        bool shift, bool control, bool alt, bool meta)
    {
        using Nelson::int64;
        // `handle` is the figure, or the control that holds the focus in it.
        Nelson::GOFigure* figure = nullptr;
        Nelson::GraphicsObject* focused = nullptr;
        Nelson::GOFigureHost* window = Nelson::getFigure(static_cast<Nelson::int64>(handle));
        if (window != nullptr) {
            figure = window->hostFigure();
        } else if (static_cast<int64>(handle) >= HANDLE_OFFSET_OBJECT) {
            focused = Nelson::findGraphicsObject(static_cast<Nelson::int64>(handle), false);
            figure = focused != nullptr ? focused->getParentFigure() : nullptr;
        }
        if (figure == nullptr) {
            return false;
        }
        // The figure CurrentCharacter reflects the last character typed, whether
        // or not a callback is set. Non-character keys carry no text and leave
        // it unchanged.
        if (pressed && character != nullptr && character[0] != '\0') {
            Nelson::GOGenericProperty* currentCharacter
                = figure->findProperty(GO_CURRENT_CHARACTER_PROPERTY_NAME_STR, false);
            if (currentCharacter != nullptr) {
                currentCharacter->set(
                    Nelson::ArrayOf::characterArray(Nelson::utf8_to_wstring(character)));
                currentCharacter->clearModified();
            }
        }
        Nelson::wstringVector modifiers;
        if (shift) {
            modifiers.push_back(L"shift");
        }
        if (control) {
            modifiers.push_back(L"control");
        }
        if (alt) {
            modifiers.push_back(L"alt");
        }
        if (meta) {
            modifiers.push_back(L"command");
        }
        const std::wstring text = Nelson::utf8_to_wstring(character != nullptr ? character : "");
        const std::wstring name = Nelson::utf8_to_wstring(key != nullptr ? key : "");
        // CurrentKey and CurrentModifier follow every key pressed in the figure.
        if (pressed && !name.empty()) {
            Nelson::GOGenericProperty* currentKey
                = figure->findProperty(GO_CURRENT_KEY_PROPERTY_NAME_STR, false);
            if (currentKey != nullptr) {
                currentKey->set(Nelson::ArrayOf::characterArray(name));
                currentKey->clearModified();
            }
            auto* currentModifier = dynamic_cast<Nelson::GOStringVectorProperty*>(
                figure->findProperty(GO_CURRENT_MODIFIER_PROPERTY_NAME_STR, false));
            if (currentModifier != nullptr) {
                currentModifier->data(modifiers);
                currentModifier->clearModified();
            }
        }
        // WindowKeyPressFcn of the figure runs first, then the KeyPressFcn of the object that
        // holds the focus: the focused control, else the figure. An inactive control runs none.
        auto* uicontrol = dynamic_cast<Nelson::GOUIControl*>(focused);
        Nelson::GraphicsObject* owner = focused != nullptr ? focused : figure;
        if (uicontrol != nullptr && uicontrol->isEnableInactive()) {
            owner = nullptr;
        }
        const std::pair<Nelson::GraphicsObject*, const wchar_t*> callbacks[] = {
            { figure,
                pressed ? GO_WINDOW_KEY_PRESS_FCN_PROPERTY_NAME_STR
                        : GO_WINDOW_KEY_RELEASE_FCN_PROPERTY_NAME_STR },
            { owner,
                pressed ? GO_KEY_PRESS_FCN_PROPERTY_NAME_STR
                        : GO_KEY_RELEASE_FCN_PROPERTY_NAME_STR },
        };
        bool delivered = false;
        // a key press ends a waitforbuttonpress pending on the figure
        if (pressed && figure->pressWait() == Nelson::GOFigurePressWait::WAITING) {
            figure->pressWait() = Nelson::GOFigurePressWait::KEY;
            delivered = true;
        }
        for (const auto& [object, propertyName] : callbacks) {
            auto* callback = object != nullptr ? dynamic_cast<Nelson::GOCallbackProperty*>(
                                                     object->findProperty(propertyName, false))
                                               : nullptr;
            if (callback == nullptr || callback->get().isEmpty()) {
                continue;
            }
            callback->pushKeyEvent(
                object, L"KeyData", pressed ? L"KeyPress" : L"KeyRelease", text, name, modifiers);
            delivered = true;
        }
        return delivered;
    }
    //=============================================================================
}
//=============================================================================
