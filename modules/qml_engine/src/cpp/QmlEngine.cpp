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
#include <new>
#include <QtCore/QCoreApplication>
#include <QtCore/QFile>
#include <QtCore/QPointer>
#include <QtCore/QScopedPointer>
#include <QtCore/QThread>
#include <QtQml/QQmlComponent>
#include <QtQml/QQmlContext>
#include <QtQml/QQmlEngine>
#include <QtQml/QQmlProperty>
#include <QtQuick/QQuickItem>
#include <QtQuick/QQuickView>
#include <QtWidgets/QDialog>
#include "QmlEngine.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "MainGuiObject.hpp"
#include "QStringConverter.hpp"
#include "QVariantArrayOf.hpp"
#include "characters_encoding.hpp"
#include "nelsonObject.h"
#include "QObjectHandleObjectAllocator.hpp"
#include "ForceWindowsTitleBarToDark.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
QmlEngine* QmlEngine::m_pInstance = nullptr;
QQmlEngine* qmlengine = nullptr;
//=============================================================================
void
terminateQmlEngine()
{
    if (qmlengine != nullptr) {
        QmlEngine::getInstance()->destroy();
    }
}
//=============================================================================
QmlEngine*
QmlEngine::getInstance()
{
    if (m_pInstance == nullptr) {
        m_pInstance = new QmlEngine();
    }
    return m_pInstance;
}
//=============================================================================
void
QmlEngine::destroy()
{
    if (qmlengine) {
        QThread* qthread = qmlengine->thread();
        qthread->quit();
        qthread->wait();
        qmlengine->deleteLater();
        qmlengine = nullptr;
    }
    if (m_pInstance != nullptr) {
        delete m_pInstance;
        m_pInstance = nullptr;
    }
}
//=============================================================================
// QML creates native windows, which must happen on the Qt GUI thread. The WebView
// desktop runs the interpreter on another thread: fail cleanly instead of aborting.
static void
requireQtGuiThread()
{
    QCoreApplication* app = QCoreApplication::instance();
    if (app == nullptr || QThread::currentThread() != app->thread()) {
        Error(L"Nelson:qml:requiresQtDesktop",
            L"QML windows require the Qt desktop (nelson --gui): this desktop does not run the "
            L"interpreter on the Qt GUI thread.");
    }
}
//=============================================================================
QObjectHandleObject*
QmlEngine::setData(const std::wstring& data)
{
    requireQtGuiThread();
    QPointer<QQmlComponent> component = new QQmlComponent(qmlengine);
    if (component != nullptr) {
        qmlengine->clearComponentCache();
        QString qdata = wstringToQString(data).toUtf8();
        component->setData(qdata.toUtf8(), QUrl::fromLocalFile(wstringToQString(L"")));
        QObject* topLevel = component->create();
        if (topLevel == nullptr) {
            if (component->isError()) {
                component->deleteLater();
                RaiseError(QStringTowstring(component->errorString()), L"Nelson:qml:loadFailed");
            }
        } else {
            std::string classname = std::string(topLevel->metaObject()->className());
            if (topLevel->isWindowType() || (classname == "QQuickAbstractMessageDialog")) {
                QQuickWindow* QMainWindowParent = (QQuickWindow*)GetMainGuiObject();
                topLevel->setParent(QMainWindowParent);
            }
        }
        return QObjectHandleObjectAllocator(topLevel);
    }
    return nullptr;
}
//=============================================================================
QObjectHandleObject*
QmlEngine::loadQmlFile(const std::wstring& filename)
{
    requireQtGuiThread();
    QPointer<QQmlComponent> component = new QQmlComponent(qmlengine);
    if (component != nullptr) {
        qmlengine->clearComponentCache();
        component->loadUrl(QUrl::fromLocalFile(wstringToQString(filename)));
        QObject* topLevel = component->create();
        if (!topLevel && component->isError()) {
            component->deleteLater();
            RaiseError(QStringTowstring(component->errorString()), L"Nelson:qml:loadFailed");
        }
        if (topLevel != nullptr) {
            std::string classname = std::string(topLevel->metaObject()->className());
            if (topLevel->isWindowType() || (classname == "QQuickAbstractMessageDialog")) {
                if (topLevel->isWindowType()) {
#ifdef _MSC_VER
                    QWindow* qWindow = qobject_cast<QWindow*>(topLevel);
                    forceWindowsTitleBarToDark(qWindow->winId());
#endif
                }
                QQuickWindow* QMainWindowParent = (QQuickWindow*)GetMainGuiObject();
                topLevel->setParent(QMainWindowParent);
            }
            return QObjectHandleObjectAllocator(topLevel);
        }
    }
    return nullptr;
}
//=============================================================================
QObjectHandleObject*
QmlEngine::createQQuickView(const std::wstring& filename)
{
    requireQtGuiThread();
    QObject* topLevel = nullptr;
    QFile qf(wstringToQString(filename));

    if (qf.exists()) {
        QUrl qUrlLocal = QUrl::fromLocalFile(wstringToQString(filename));
        qmlengine->clearComponentCache();
        QQuickWindow* QMainWindowParent = (QQuickWindow*)GetMainGuiObject();
        QPointer<QQuickView> view = new QQuickView(qmlengine, nullptr);

        try {
            view->setSource(qUrlLocal);
        } catch (std::runtime_error&) {
        }
        topLevel = view->rootObject();
        if (topLevel == nullptr) {
            view->deleteLater();
            Error(L"Nelson:qml:cannotCreateView", L"Cannot create QQuickView.");
        }
#ifdef _MSC_VER
        Nelson::forceWindowsTitleBarToDark(view->winId());
#endif
        topLevel->setParent(view);
        view->show();
        if (topLevel != nullptr) {
            topLevel = topLevel->parent();
            topLevel->setParent(QMainWindowParent);
            return QObjectHandleObjectAllocator(topLevel);
        }
        Error(L"Nelson:qml:cannotSetParent", L"Cannot set parent.");

    } else {
        Error(L"Nelson:qml:fileDoesNotExist", L"File does not exist: %s", filename);
    }
    return QObjectHandleObjectAllocator(topLevel);
}
//=============================================================================
QmlEngine::QmlEngine()
{
    qmlengine = new (std::nothrow) QQmlEngine();
    if (qmlengine == nullptr) {
        Error(L"Nelson:qml:notInitialized", L"QML engine not initialized.");
    } else {
        nelsonObject* qobjnelson = new nelsonObject();
        QQmlContext* ctxt = qmlengine->rootContext();
        ctxt->setContextProperty("nelson", qobjnelson);
        QQmlEngine::setObjectOwnership(qobjnelson, QQmlEngine::CppOwnership);
    }
}
//=============================================================================
void
QmlEngine::clearComponentCache()
{
    if (qmlengine == nullptr) {
        Error(L"Nelson:qml:notInitialized", L"QML engine not initialized.");
    } else {
        qmlengine->clearComponentCache();
    }
}
//=============================================================================
wstringVector
QmlEngine::importPathList()
{
    wstringVector res;
    if (qmlengine == nullptr) {
        Error(L"Nelson:qml:notInitialized", L"QML engine not initialized.");
    } else {
        QStringList list = qmlengine->importPathList();
        for (auto& k : list) {
            res.push_back(QStringTowstring(k));
        }
    }
    return res;
}
//=============================================================================
wstringVector
QmlEngine::pluginPathList()
{
    wstringVector res;
    if (qmlengine == nullptr) {
        Error(L"Nelson:qml:notInitialized", L"QML engine not initialized.");
    }
    if (qmlengine) {
        QStringList list = qmlengine->pluginPathList();
        for (auto& k : list) {
            res.push_back(QStringTowstring(k));
        }
    }
    return res;
}
//=============================================================================
void
QmlEngine::addImportPath(const std::wstring& path)
{
    if (qmlengine == nullptr) {
        Error(L"Nelson:qml:notInitialized", L"QML engine not initialized.");
    } else {
        qmlengine->addImportPath(wstringToQString(path));
    }
}
//=============================================================================
void
QmlEngine::addPluginPath(const std::wstring& path)
{
    if (qmlengine == nullptr) {
        Error(L"Nelson:qml:notInitialized", L"QML engine not initialized.");
    } else {
        qmlengine->addPluginPath(wstringToQString(path));
    }
}
//=============================================================================
std::wstring
QmlEngine::offlineStoragePath()
{
    std::wstring result;
    if (qmlengine == nullptr) {
        Error(L"Nelson:qml:notInitialized", L"QML engine not initialized.");
    } else {
        result = QStringTowstring(qmlengine->offlineStoragePath());
    }
    return result;
}
//=============================================================================
void
QmlEngine::setOfflineStoragePath(const std::wstring& dir)
{
    if (qmlengine == nullptr) {
        Error(L"Nelson:qml:notInitialized", L"QML engine not initialized.");
    } else {
        qmlengine->setOfflineStoragePath(wstringToQString(dir));
    }
}
//=============================================================================
void
QmlEngine::collectGarbage()
{
    if (qmlengine == nullptr) {
        Error(L"Nelson:qml:notInitialized", L"QML engine not initialized.");
    } else {
        qmlengine->collectGarbage();
    }
}
//=============================================================================
static void
errorMessage(QJSValue evaluationResult)
{
    if (evaluationResult.isError()) {
        std::wstring filename = QStringTowstring(evaluationResult.property("fileName").toString());
        std::wstring msg;
        if (filename.empty()) {
            msg = resolveMessageTemplate(L"Nelson:qml_engine:uncaughtNelsonExceptionLine",
                      L"Uncaught NelsonException at line")
                + L" " + QStringTowstring(evaluationResult.property("lineNumber").toString())
                + L"\n" + QStringTowstring(evaluationResult.toString());
        } else {
            msg = resolveMessageTemplate(
                      L"Nelson:qml_engine:uncaughtNelsonException", L"Uncaught NelsonException in")
                + L"\n" + filename + L"\n"
                + resolveMessageTemplate(L"Nelson:qml_engine:line", L"at line") + L" "
                + QStringTowstring(evaluationResult.property("lineNumber").toString()) + L"\n"
                + QStringTowstring(evaluationResult.toString());
        }
        Error(L"Nelson:qml:evaluationError", msg);
    }
}
//=============================================================================
static QVariant
QJsValueToQVariant(QJSValue value)
{
    if (value.isBool()) {
        return value.toBool();
    }
    if (value.isNumber()) {
        return value.toNumber();
    }

#if QT_VERSION >= QT_VERSION_CHECK(6, 8, 0)
    if (value.isBool() || value.isNumber() || value.isNull() || value.isString()
        || value.isUndefined() || value.isQObject() || value.isQMetaObject() || value.isObject()
        || value.isDate() || value.isRegExp() || value.isArray() || value.isError()
        || value.isUrl()) {
        return value.toString();
    } else {
        return value.toVariant();
    }
#else
    if (value.isVariant()) {
        return value.toVariant();
    }
#endif
    return value.toString();
}
//=============================================================================
ArrayOf
QmlEngine::evaluateString(const std::wstring& program, bool& withOutput)
{
    if (qmlengine == nullptr) {
        Error(L"Nelson:qml:notInitialized", L"QML engine not initialized.");
    }
    QJSValue evaluationResult = qmlengine->evaluate(wstringToQString(program));
    errorMessage(evaluationResult);
    withOutput = !evaluationResult.isUndefined();
    if (withOutput) {
        return QVariantToArrayOf(QJsValueToQVariant(evaluationResult));
    }
    return {};
}
//=============================================================================
ArrayOf
QmlEngine::evaluateFile(const std::wstring& filename, bool& withOutput)
{
    QFile qf(wstringToQString(filename));
    if (!qf.exists()) {
        Error(L"Nelson:qml:fileDoesNotExist", L"File does not exist: %s", filename);
    }
    if (!qf.open(QFile::ReadOnly)) {
        Error(L"Nelson:qml:cannotOpenFile", L"Cannot open file: %s", filename);
    }
    QString source = QString::fromUtf8(qf.readAll());
    qf.close();
    ArrayOf res;
    if (qmlengine == nullptr) {
        Error(L"Nelson:qml:notInitialized", L"QML engine not initialized.");
    }
    QJSValue evaluationResult = qmlengine->evaluate(source, wstringToQString(filename));
    errorMessage(evaluationResult);
    withOutput = !evaluationResult.isUndefined();
    if (withOutput) {
        return QVariantToArrayOf(QJsValueToQVariant(evaluationResult));
    }
    return {};
}
//=============================================================================
} // namespace Nelson
//=============================================================================
