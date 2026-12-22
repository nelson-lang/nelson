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
#include <cstring>
#include <string>
#include <vector>
#include "mat.h"
#include "ArrayOf.hpp"
#include "DynamicLibrary.hpp"
#include "MatFileAccess.hpp"
#include "MxArrayOf.hpp"
#include "NelsonConfiguration.hpp"
#include "characters_encoding.hpp"
//=============================================================================
struct MatFile_tag
{
    void* file;
    size_t nextVariable;
    matError lastError;
    std::string variableName;
    std::string filename;
    FILE* pointer;
};
//=============================================================================
namespace {
// The matio module is optional: its library is loaded when a .mat file is opened.
struct MatioLibrary
{
    decltype(&NelsonMatFileOpen) open = nullptr;
    decltype(&NelsonMatFileClose) close = nullptr;
    decltype(&NelsonMatFileNames) names = nullptr;
    decltype(&NelsonMatFileRead) read = nullptr;
    decltype(&NelsonMatFileWrite) write = nullptr;
    decltype(&NelsonMatFileDelete) remove = nullptr;
    bool isLoaded = false;
};
}
//=============================================================================
static const MatioLibrary&
matio();
static MatioLibrary
loadMatio();
static FILE*
openForReading(const std::string& filename);
static mxArray*
getVariable(MATFile* pMF, const char* name, bool interleavedComplex);
static mxArray*
getNextVariable(MATFile* pMF, const char** name, bool interleavedComplex);
static int
putVariable(MATFile* pMF, const char* name, const mxArray* pm, bool isGlobal);
//=============================================================================
MATFile*
matOpen(const char* filename, const char* mode)
{
    if (filename == nullptr || mode == nullptr || !matio().isLoaded) {
        return nullptr;
    }
    auto* evaluator
        = (Nelson::Evaluator*)Nelson::NelsonConfiguration::getInstance()->getMainEvaluator();
    void* file = matio().open(filename, mode, evaluator);
    return file != nullptr ? new MatFile_tag { file, 0, matNO_ERROR, "", filename, nullptr }
                           : nullptr;
}
//=============================================================================
int
matClose(MATFile* pMF)
{
    if (pMF == nullptr) {
        return EOF;
    }
    if (pMF->pointer != nullptr) {
        fclose(pMF->pointer);
    }
    int res = matio().close(pMF->file);
    delete pMF;
    return res == 0 ? 0 : EOF;
}
//=============================================================================
char**
matGetDir(MATFile* pMF, int* num)
{
    if (num != nullptr) {
        *num = -1;
    }
    if (pMF == nullptr || num == nullptr) {
        return nullptr;
    }
    std::vector<std::string> names;
    matio().names(pMF->file, &names);
    *num = (int)names.size();
    if (names.empty()) {
        return nullptr;
    }
    // One block holds the pointers, then the names: a single mxFree releases it.
    size_t size = names.size() * sizeof(char*);
    for (const auto& name : names) {
        size += name.size() + 1;
    }
    auto** res = (char**)mxMalloc((mwSize)size);
    char* text = (char*)(res + names.size());
    for (size_t k = 0; k < names.size(); ++k) {
        res[k] = text;
        memcpy(text, names[k].c_str(), names[k].size() + 1);
        text += names[k].size() + 1;
    }
    return res;
}
//=============================================================================
FILE*
matGetFp(MATFile* pMF)
{
    if (pMF == nullptr) {
        return nullptr;
    }
    if (pMF->pointer == nullptr) {
        pMF->pointer = openForReading(pMF->filename);
    }
    return pMF->pointer;
}
//=============================================================================
matError
matGetErrno(MATFile* pMF)
{
    return pMF != nullptr ? pMF->lastError : matBAD_ARGUMENT;
}
//=============================================================================
int
matPutVariable(MATFile* pMF, const char* name, const mxArray* pm)
{
    return putVariable(pMF, name, pm, false);
}
//=============================================================================
int
matPutVariableAsGlobal(MATFile* pMF, const char* name, const mxArray* pm)
{
    return putVariable(pMF, name, pm, true);
}
//=============================================================================
int
matDeleteVariable(MATFile* pMF, const char* name)
{
    if (pMF == nullptr || name == nullptr) {
        return 1;
    }
    bool res = matio().remove(pMF->file, name);
    pMF->lastError = res ? matNO_ERROR : matVARIABLE_NOT_FOUND;
    return res ? 0 : 1;
}
//=============================================================================
mxArray*
matGetVariableSeparatedComplex(MATFile* pMF, const char* name)
{
    return getVariable(pMF, name, false);
}
//=============================================================================
mxArray*
matGetVariableInterleavedComplex(MATFile* pMF, const char* name)
{
    return getVariable(pMF, name, true);
}
//=============================================================================
mxArray*
matGetVariableInfoSeparatedComplex(MATFile* pMF, const char* name)
{
    return getVariable(pMF, name, false);
}
//=============================================================================
mxArray*
matGetVariableInfoInterleavedComplex(MATFile* pMF, const char* name)
{
    return getVariable(pMF, name, true);
}
//=============================================================================
mxArray*
matGetNextVariableSeparatedComplex(MATFile* pMF, const char** name)
{
    return getNextVariable(pMF, name, false);
}
//=============================================================================
mxArray*
matGetNextVariableInterleavedComplex(MATFile* pMF, const char** name)
{
    return getNextVariable(pMF, name, true);
}
//=============================================================================
mxArray*
matGetNextVariableInfoSeparatedComplex(MATFile* pMF, const char** name)
{
    return getNextVariable(pMF, name, false);
}
//=============================================================================
mxArray*
matGetNextVariableInfoInterleavedComplex(MATFile* pMF, const char** name)
{
    return getNextVariable(pMF, name, true);
}
//=============================================================================
const MatioLibrary&
matio()
{
    static const MatioLibrary library = loadMatio();
    return library;
}
//=============================================================================
MatioLibrary
loadMatio()
{
    MatioLibrary library;
    const std::wstring filename
        = Nelson::NelsonConfiguration::getInstance()->getNelsonLibraryDirectory() + L"/libnlsMatio"
        + Nelson::get_dynamic_library_extensionW();
    auto handle = Nelson::load_dynamic_libraryW(filename);
    if (handle == nullptr) {
        return library;
    }
    library.open = (decltype(library.open))Nelson::get_function(handle, "NelsonMatFileOpen");
    library.close = (decltype(library.close))Nelson::get_function(handle, "NelsonMatFileClose");
    library.names = (decltype(library.names))Nelson::get_function(handle, "NelsonMatFileNames");
    library.read = (decltype(library.read))Nelson::get_function(handle, "NelsonMatFileRead");
    library.write = (decltype(library.write))Nelson::get_function(handle, "NelsonMatFileWrite");
    library.remove = (decltype(library.remove))Nelson::get_function(handle, "NelsonMatFileDelete");
    library.isLoaded = library.open != nullptr && library.close != nullptr
        && library.names != nullptr && library.read != nullptr && library.write != nullptr
        && library.remove != nullptr;
    return library;
}
//=============================================================================
FILE*
openForReading(const std::string& filename)
{
#ifdef _WIN32
    FILE* file = nullptr;
    _wfopen_s(&file, Nelson::utf8_to_wstring(filename).c_str(), L"rb");
#else
    FILE* file = fopen(filename.c_str(), "rb");
#endif
    if (file == nullptr) {
        return nullptr;
    }
    // A v7.3 file is an HDF5 file: its header has version 0x0200 at byte 124.
    unsigned char header[128] = { 0 };
    bool isHdf5 = fread(header, 1, sizeof(header), file) == sizeof(header) && header[124] == 0
        && header[125] == 2 && header[126] == 'I' && header[127] == 'M';
    if (isHdf5) {
        fclose(file);
        return nullptr;
    }
    rewind(file);
    return file;
}
//=============================================================================
mxArray*
getVariable(MATFile* pMF, const char* name, bool interleavedComplex)
{
    if (pMF == nullptr || name == nullptr) {
        return nullptr;
    }
    std::vector<std::string> names;
    matio().names(pMF->file, &names);
    if (std::find(names.begin(), names.end(), name) == names.end()) {
        pMF->lastError = matVARIABLE_NOT_FOUND;
        return nullptr;
    }
    Nelson::ArrayOf value;
    bool isGlobal = false;
    if (!matio().read(pMF->file, name, &value, &isGlobal)) {
        pMF->lastError = matGENERIC_READ_ERROR;
        return nullptr;
    }
    pMF->lastError = matNO_ERROR;
    mxArray* res = Nelson::ArrayOfToMxArray(value, interleavedComplex);
    mxSetFromGlobalWS(res, isGlobal);
    return res;
}
//=============================================================================
mxArray*
getNextVariable(MATFile* pMF, const char** name, bool interleavedComplex)
{
    if (pMF == nullptr || name == nullptr) {
        return nullptr;
    }
    *name = nullptr;
    std::vector<std::string> names;
    matio().names(pMF->file, &names);
    if (pMF->nextVariable >= names.size()) {
        return nullptr;
    }
    pMF->variableName = names[pMF->nextVariable++];
    *name = pMF->variableName.c_str();
    return getVariable(pMF, *name, interleavedComplex);
}
//=============================================================================
int
putVariable(MATFile* pMF, const char* name, const mxArray* pm, bool isGlobal)
{
    if (pMF == nullptr || name == nullptr || pm == nullptr) {
        return 1;
    }
    Nelson::ArrayOf value = Nelson::MxArrayToArrayOf(pm);
    bool res = matio().write(pMF->file, name, &value, isGlobal);
    pMF->lastError = res ? matNO_ERROR : matGENERIC_WRITE_ERROR;
    return res ? 0 : 1;
}
//=============================================================================
