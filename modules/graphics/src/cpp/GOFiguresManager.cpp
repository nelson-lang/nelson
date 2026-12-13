//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <atomic>
#include <memory>
#include "GOFiguresManager.hpp"
#include "GOFigure.hpp"
#include "HeadlessFigureHost.hpp"
#include "GraphicsEnvironment.hpp"
#include "GraphicsRendererInfo.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOCallbackProperty.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOHelpers.hpp"
#include "GOStringOnOffProperty.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "characters_encoding.hpp"
#include "NelsonConfiguration.hpp"
#include "WebDesktopBridge.hpp"
#include "WebFigureAnimation.hpp"
#include "NelSon_engine_mode.h"
#include "DynamicLibrary.hpp"
#include "RuntimeDispatch.hpp"
#include "GODefaultFigureMenus.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// The Qt windowing module has its own cleanup object, which can run after this manager is
// destroyed (static destruction order across libraries). The trivially destructible flag
// keeps shutdownGraphic() from touching the manager outside its lifetime.
static bool figuresManagerAlive = false;
//=============================================================================
// Defaults to Normal when the figure has no host yet.
static FigureWindowStyle
figureWindowStyle(int64 figNum);
//=============================================================================
class GOFiguresManagerSingleton
{
private:
    std::map<int64, GOFigureHost*> hFigures;
    int64 GOCurrentFig = NO_FIGURE;

    GOFiguresManagerSingleton() { figuresManagerAlive = true; }
    ~GOFiguresManagerSingleton() { figuresManagerAlive = false; }

public:
    GOFiguresManagerSingleton(const GOFiguresManagerSingleton&) = delete;
    GOFiguresManagerSingleton&
    operator=(const GOFiguresManagerSingleton&)
        = delete;

    static GOFiguresManagerSingleton&
    getInstance()
    {
        static GOFiguresManagerSingleton instance;
        return instance;
    }

    std::map<int64, GOFigureHost*>&
    getFigures()
    {
        return hFigures;
    }
    const std::map<int64, GOFigureHost*>&
    getFigures() const
    {
        return hFigures;
    }

    int64
    getCurrentFig() const
    {
        return GOCurrentFig;
    }
    void
    setCurrentFig(int64 fig)
    {
        GOCurrentFig = fig;
    }

    void
    clear()
    {
        hFigures.clear();
        GOCurrentFig = NO_FIGURE;
    }
};
//=============================================================================
void
saveFocus()
{
    GraphicsEnvironment::saveGuiFocus();
}
//=============================================================================
void
restoreFocus()
{
    GraphicsEnvironment::restoreGuiFocus();
}
//=============================================================================
std::map<int64, GOFigureHost*>
getFigureList()
{
    return GOFiguresManagerSingleton::getInstance().getFigures();
}
//=============================================================================
int64
findAvailableFigureId()
{
    auto& hFigures = GOFiguresManagerSingleton::getInstance().getFigures();
    int64 figureNumber = 0;
    bool figureAvailable = false;
    while ((figureNumber < MAX_FIGS) && !figureAvailable) {
        figureAvailable = (hFigures[figureNumber] == nullptr);
        if (!figureAvailable) {
            figureNumber++;
        } else {
            return figureNumber;
        }
    }
    Error("Nelson:figure:tooManyFigures", "Please close some graphical windows.");
    return NO_FIGURE;
}
//=============================================================================
// No Qt window in the desktop: the figure is rendered offscreen and streamed to the
// browser, so show() is never called.
static inline bool
isWebGuiMode()
{
    const auto mode = NelsonConfiguration::getInstance()->getNelsonEngineMode();
    return mode == GUI || mode == WASM_TERMINAL;
}
//=============================================================================
// True when figures use the headless RenderWeb host instead of Qt: desktop, WebAssembly
// terminal, or the advanced terminal. Server-side figure window
// notifications stay gated on GUI alone.
static inline bool
useWebGraphics()
{
    return isWebGuiMode() || NelsonConfiguration::getInstance()->isWebGraphicsMode();
}
//=============================================================================
// For the interpreter's statement-boundary pump an interactive web figure counts as an open
// window: the event loop and key/mouse queue must be serviced at every statement
// boundary, or input lags behind a running script. The native desktop backend bumps the
// count for its windows; this does it for web figures.
static inline void
noteWebFigureOpened()
{
    if (useWebGraphics()) {
        NelsonConfiguration::getInstance()->incrementOpenFigureWindowCount();
    }
}
//=============================================================================
static inline void
noteWebFigureClosed()
{
    if (useWebGraphics()) {
        NelsonConfiguration::getInstance()->decrementOpenFigureWindowCount();
    }
}
//=============================================================================
//=============================================================================
GraphicsRendererInfo
getSessionRendererInfo()
{
    if (useWebGraphics()) {
        return getWebClientRendererInfo();
    }
    if (!hasGuiServices()) {
        // no windowing layer: figures are headless, drawn by a web page if one reported
        return getWebClientRendererInfo();
    }
    GraphicsRendererInfo info;
    if (GraphicsEnvironment::openGLRendererInfo(info)) {
        return info;
    }
    return GraphicsRendererInfo();
}
//=============================================================================
// Nesting depth of the headless figure scope.
static std::atomic<int> headlessFigureScopeDepth { 0 };
//=============================================================================
void
beginHeadlessFigureScope()
{
    headlessFigureScopeDepth.fetch_add(1);
}
//=============================================================================
void
endHeadlessFigureScope()
{
    if (headlessFigureScopeDepth.load() > 0) {
        headlessFigureScopeDepth.fetch_sub(1);
    }
}
//=============================================================================
bool
isHeadlessFigureScopeActive()
{
    return headlessFigureScopeDepth.load() > 0;
}
//=============================================================================
static GOFigureHost*
createFigureHost(int64 figNum)
{
    // Qt was removed: every figure uses the RenderWeb host. Whether its scene is streamed to
    // the browser is decided per-mode by useWebGraphics(), not by the host type.
    return createHeadlessFigureHost(figNum);
}
//=============================================================================
int64
createNewFigure(bool show, bool deferLifecycleNotify)
{
    auto& manager = GOFiguresManagerSingleton::getInstance();
    auto& hFigures = manager.getFigures();

    int64 figNum = findAvailableFigureId();
    checkIdValidity(figNum);
    hFigures[figNum] = createFigureHost(figNum);
    // The constructor sized the figure from the screen-scaled default; adopt the
    // Position that groot defaults just applied so a headless layout uses it.
    if (GOFigure* fig = hFigures[figNum]->hostFigure(); fig != nullptr) {
        fig->adoptPositionAsRenderingSize();
        syncDefaultFigureMenus(fig);
    }
    if (show && !useWebGraphics() && !hFigures[figNum]->isHeadlessHost()) {
        saveFocus();
        hFigures[figNum]->presentHost();
        restoreFocus();
    }
    manager.setCurrentFig(figNum);
    if (!deferLifecycleNotify) {
        pushNewFigureLifecycle(figNum);
    }
    return manager.getCurrentFig();
}
//=============================================================================
void
pushNewFigureLifecycle(int64 figNum)
{
    WebDesktopBridge::getInstance()->pushWebFigureLifecycle(
        figNum, true, figureWindowStyle(figNum));
    noteWebFigureOpened();
}
//=============================================================================
int64
selectFigure(int64 fignum, bool show, bool deferLifecycleNotify, bool* outCreated)
{
    auto& manager = GOFiguresManagerSingleton::getInstance();
    auto& hFigures = manager.getFigures();

    checkIdValidity(fignum);
    bool created = false;
    if (hFigures.count(fignum) == 0
        || ((hFigures.count(fignum) == 1) && getFigure(fignum) == nullptr)) {
        hFigures[fignum] = createFigureHost(fignum);
        created = true;
        // Adopt the Position applied by groot defaults as the headless rendering size.
        if (GOFigure* fig = hFigures[fignum]->hostFigure(); fig != nullptr) {
            fig->adoptPositionAsRenderingSize();
        }
    }
    manager.setCurrentFig(fignum);
    if (outCreated != nullptr) {
        *outCreated = created;
    }
    if (created && !deferLifecycleNotify) {
        pushNewFigureLifecycle(fignum);
    }
    if (show && !useWebGraphics() && !hFigures[fignum]->isHeadlessHost()) {
        saveFocus();
        hFigures[fignum]->presentHost();
        restoreFocus();
    }
    return manager.getCurrentFig();
}
//=============================================================================
GOFigure*
getCurrentGOFigure()
{
    auto& manager = GOFiguresManagerSingleton::getInstance();
    auto& hFigures = manager.getFigures();

    if (manager.getCurrentFig() == NO_FIGURE) {
        createNewFigure();
    }
    return hFigures[manager.getCurrentFig()]->hostFigure();
}
//=============================================================================
GOFigureHost*
getFigure(int64 id)
{
    const auto& hFigures = GOFiguresManagerSingleton::getInstance().getFigures();
    if (hFigures.count(id) == 1 && hFigures.at(id) != nullptr) {
        return hFigures.at(id);
    }
    return nullptr;
}
//=============================================================================
std::vector<int64>
getFigureGraphicsObjects()
{
    const auto& hFigures = GOFiguresManagerSingleton::getInstance().getFigures();
    std::vector<int64> gos;
    for (const auto& it : hFigures) {
        if (it.second) {
            gos.push_back(it.first);
        }
    }
    return gos;
}
//=============================================================================
int64
getCurrentFigure()
{
    return GOFiguresManagerSingleton::getInstance().getCurrentFig();
}
//=============================================================================
int64
getOrCreateVisibleCurrentFigure()
{
    int64 currentFigureID = getCurrentFigure();
    if (currentFigureID != NO_FIGURE && !isVisibleGraphicsHandle(currentFigureID)) {
        currentFigureID = NO_FIGURE;
    }
    if (currentFigureID == NO_FIGURE) {
        std::vector<int64> figs = getFigureGraphicsObjects();
        for (auto it = figs.rbegin(); it != figs.rend(); ++it) {
            if (isVisibleGraphicsHandle(*it)) {
                currentFigureID = *it;
                notifyCurrentFigureChanged(currentFigureID);
                break;
            }
        }
        if (currentFigureID == NO_FIGURE) {
            currentFigureID = createNewFigure();
        }
    }
    return currentFigureID;
}
//=============================================================================
void
notifyCurrentFigureChanged(int64 figNum)
{
    GOFiguresManagerSingleton::getInstance().setCurrentFig(figNum);
}
//=============================================================================
GOFigureHost*
getHandleWindow(int64 fignum)
{
    const auto& hFigures = GOFiguresManagerSingleton::getInstance().getFigures();
    if (hFigures.count(fignum) == 1) {
        return hFigures.at(fignum);
    }
    return nullptr;
}
//=============================================================================
void
initializeGraphic()
{
    GOFiguresManagerSingleton::getInstance().clear();
}
//=============================================================================
void
shutdownGraphic()
{
    if (!figuresManagerAlive) {
        return;
    }
    const auto& hFigures = GOFiguresManagerSingleton::getInstance().getFigures();
    std::vector<int64> figureIds;
    figureIds.reserve(hFigures.size());
    for (const auto& it : hFigures) {
        if (it.second) {
            figureIds.push_back(it.first);
        }
    }
    for (int64 figureId : figureIds) {
        if (getFigure(figureId)) {
            deleteFigure(figureId);
            GraphicsEnvironment::flushGuiEvents(50);
        }
    }
}
//=============================================================================
static bool
isDefaultCloseRequest(GOCallbackProperty* property)
{
    if (property == nullptr) {
        return true;
    }
    ArrayOf callback = property->data();
    if (!callback.isRowVectorCharacterArray() && !callback.isScalarStringArray()) {
        return false;
    }
    std::unique_ptr<wchar_t[]> buffer(callback.toAllocatedWideCString());
    return std::wstring(buffer.get()) == GO_PROPERTY_VALUE_CLOSEREQ_STR;
}
//=============================================================================
bool
closeFigure(go_handle fignum, bool forceClose)
{
    GOFigureHost* win = getFigure(fignum);
    if (win == nullptr) {
        return false;
    }
    GOFigure* fig = win->hostFigure();
    if (fig == nullptr) {
        return deleteFigure(fignum, forceClose);
    }

    GOCallbackProperty* goCallback = static_cast<GOCallbackProperty*>(
        fig->findProperty(GO_CLOSE_REQUEST_FCN_PROPERTY_NAME_STR));
    if (isDefaultCloseRequest(goCallback)) {
        return deleteFigure(fignum, forceClose);
    }
    if (goCallback) {
        goCallback->executeNow(fig, L"WindowCloseRequestData", L"Close");
    }
    return getFigure(fignum) == nullptr;
}
//=============================================================================
bool
deleteFigure(go_handle fignum, bool forceClose)
{
    auto& manager = GOFiguresManagerSingleton::getInstance();
    auto& hFigures = manager.getFigures();

    GOFigureHost* win = getFigure(fignum);
    if (win) {
        bool hostPrepared = false;
        GOFigure* fig = win->hostFigure();
        GOFigure* originalFig = fig;
        if (fig) {
            GOOnOffProperty* goOnOff = static_cast<GOOnOffProperty*>(
                fig->findProperty(GO_BEING_DELETED_PROPERTY_NAME_STR, false));
            bool alreadyBeingDeleted
                = fig->stringCheck(GO_BEING_DELETED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
            if (alreadyBeingDeleted) {
                return true;
            }
            if (goOnOff) {
                goOnOff->data(GO_PROPERTY_VALUE_ON_STR);
            }
            win->prepareHostClose(forceClose);
            hostPrepared = true;
            GOCallbackProperty* goCallback = static_cast<GOCallbackProperty*>(
                fig->findProperty(GO_DELETE_FCN_PROPERTY_NAME_STR, false));
            if (goCallback) {
                goCallback->executeNow(fig, L"EventData", L"ObjectBeingDestroyed");
                fig = win->hostFigure();
                if (fig == nullptr || fig != originalFig) {
                    forgetUiFigure(originalFig);
                    return true;
                }
            }
            fig->setRenderingStateInvalid(true);
            GOGObjectsProperty* hp
                = (GOGObjectsProperty*)fig->findProperty(GO_CHILDREN_PROPERTY_NAME_STR);
            if (hp) {
                std::vector<int64> children(hp->data());
                if (!children.empty()) {
                    std::stable_sort(children.begin(), children.end(), [](int64 lhs, int64 rhs) {
                        GraphicsObject* left = findGraphicsObject(lhs, false);
                        GraphicsObject* right = findGraphicsObject(rhs, false);
                        bool leftAxes = left
                            && (left->isType(GO_PROPERTY_VALUE_AXES_STR)
                                || left->isType(GO_PROPERTY_VALUE_POLAR_AXES_STR));
                        bool rightAxes = right
                            && (right->isType(GO_PROPERTY_VALUE_AXES_STR)
                                || right->isType(GO_PROPERTY_VALUE_POLAR_AXES_STR));
                        return !leftAxes && rightAxes;
                    });
                    for (auto c : children) {
                        deleteGraphicsObject(c, false, false);
                    }
                    children.clear();
                    hp->data(children);
                }
            }
        }
        if (!hostPrepared) {
            win->prepareHostClose(forceClose);
        }
        forgetUiFigure(win->hostFigure());
        // a new figure taking this number starts without the data of this one
        forgetGraphicsAppData(static_cast<int64>(fignum));
        hFigures[fignum] = nullptr;
        if (forceClose) {
            win->destroyHost();
        }
        win = nullptr;
        forgetWebFigureAnimation(static_cast<int64_t>(fignum));
        if (manager.getCurrentFig() == fignum) {
            std::vector<int64> nums = getFigureGraphicsObjects();
            if (nums.empty()) {
                manager.setCurrentFig(NO_FIGURE);
            } else {
                manager.setCurrentFig(nums.back());
            }
        }
        WebDesktopBridge::getInstance()->pushWebFigureLifecycle(
            fignum, false, FigureWindowStyle::Normal);
        noteWebFigureClosed();
        return true;
    }
    return false;
}
//=============================================================================
static FigureWindowStyle
figureWindowStyle(int64 figNum)
{
    GOFigureHost* host = getFigure(figNum);
    if (host == nullptr) {
        return FigureWindowStyle::Normal;
    }
    GOFigure* fig = host->hostFigure();
    if (fig == nullptr) {
        return FigureWindowStyle::Normal;
    }
    const std::wstring style = fig->findStringProperty(GO_WINDOW_STYLE_PROPERTY_NAME_STR);
    if (style == GO_PROPERTY_VALUE_DOCKED_STR) {
        return FigureWindowStyle::Docked;
    }
    if (style == GO_PROPERTY_VALUE_MODAL_STR) {
        return FigureWindowStyle::Modal;
    }
    if (style == GO_PROPERTY_VALUE_ALWAYS_ON_TOP_STR) {
        return FigureWindowStyle::AlwaysOnTop;
    }
    return FigureWindowStyle::Normal;
}
//=============================================================================
void
notifyWebFigureWindowStyleChanged(GOFigure* fig)
{
    if (fig == nullptr || !useWebGraphics()) {
        return;
    }
    const auto& hFigures = GOFiguresManagerSingleton::getInstance().getFigures();
    for (const auto& it : hFigures) {
        if (it.second != nullptr && it.second->hostFigure() == fig) {
            WebDesktopBridge::getInstance()->pushWebFigureWindowStyle(
                it.first, figureWindowStyle(it.first));
            return;
        }
    }
}
//=============================================================================
void
notifyWebFigureVisibleChanged(GOFigure* fig)
{
    if (fig == nullptr || !useWebGraphics()) {
        return;
    }
    const auto& hFigures = GOFiguresManagerSingleton::getInstance().getFigures();
    for (const auto& it : hFigures) {
        if (it.second != nullptr && it.second->hostFigure() == fig) {
            const bool visible
                = fig->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
            WebDesktopBridge::getInstance()->pushWebFigureVisible(it.first, visible);
            // Web mode does not consume the changed flag; clear it to avoid a repeat notification.
            fig->clearChanged(GO_VISIBLE_PROPERTY_NAME_STR);
            return;
        }
    }
}
//=============================================================================
void
notifyWebFigureWindowStateChanged(GOFigure* fig)
{
    if (fig == nullptr || !useWebGraphics()) {
        return;
    }
    const auto& hFigures = GOFiguresManagerSingleton::getInstance().getFigures();
    for (const auto& it : hFigures) {
        if (it.second != nullptr && it.second->hostFigure() == fig) {
            const bool fullScreen = fig->stringCheck(
                GO_WINDOW_STATE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_FULLSCREEN_STR);
            WebDesktopBridge::getInstance()->pushWebFigureFullScreen(it.first, fullScreen);
            return;
        }
    }
}
//=============================================================================
std::wstring
computeFigureTitle(int64 figNum)
{
    const std::wstring fallback = L"Figure " + std::to_wstring(figNum + 1);
    GOFigureHost* host = getFigure(figNum);
    if (host == nullptr) {
        return fallback;
    }
    GOFigure* fig = host->hostFigure();
    if (fig == nullptr) {
        return fallback;
    }
    const std::wstring name = fig->findStringProperty(GO_NAME_PROPERTY_NAME_STR);
    if (fig->stringCheck(GO_NUMBER_TITLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
        if (name.empty()) {
            return fallback;
        }
        return fallback + L": " + name;
    }
    return name;
}
//=============================================================================
void
notifyWebFigureTitleChanged(GOFigure* fig)
{
    if (fig == nullptr || !useWebGraphics()) {
        return;
    }
    const auto& hFigures = GOFiguresManagerSingleton::getInstance().getFigures();
    for (const auto& it : hFigures) {
        if (it.second != nullptr && it.second->hostFigure() == fig) {
            const std::string title = wstring_to_utf8(computeFigureTitle(it.first));
            WebDesktopBridge::getInstance()->pushWebFigureTitle(it.first, title.c_str());
            fig->clearChanged(GO_NAME_PROPERTY_NAME_STR);
            fig->clearChanged(GO_NUMBER_TITLE_PROPERTY_NAME_STR);
            return;
        }
    }
}
//=============================================================================
void
notifyWebFigurePositionChanged(GOFigure* fig)
{
    if (fig == nullptr || !useWebGraphics()) {
        return;
    }
    const auto& hFigures = GOFiguresManagerSingleton::getInstance().getFigures();
    for (const auto& it : hFigures) {
        if (it.second != nullptr && it.second->hostFigure() == fig) {
            std::vector<double> position
                = fig->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
            if (position.size() >= 4) {
                // The size is the one the frames of the figure carry: the window tells a
                // page that still shows an older frame by it.
                const int width
                    = fig->getWidth() > 0 ? fig->getWidth() : static_cast<int>(position[2]);
                const int height
                    = fig->getHeight() > 0 ? fig->getHeight() : static_cast<int>(position[3]);
                WebDesktopBridge::getInstance()->pushWebFigurePosition(it.first,
                    static_cast<int>(position[0]), static_cast<int>(position[1]), width, height);
            }
            return;
        }
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
