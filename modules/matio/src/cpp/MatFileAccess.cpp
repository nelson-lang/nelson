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
#include <matio.h>
#include "FileSystemWrapper.hpp"
#include "MatFileAccess.hpp"
#include "LoadMatioVariable.hpp"
#include "SaveMatioVariable.hpp"
#include "matioHelpers.hpp"
//=============================================================================
namespace {
struct MatFile
{
    mat_t* handle = nullptr;
    matio_compression compression = MAT_COMPRESSION_ZLIB;
    Nelson::Evaluator* evaluator = nullptr;
    std::string filename;
};
}
//=============================================================================
static bool
deleteByRewriting(MatFile* matFile, const char* name);
static bool
copyOtherVariables(MatFile* matFile, const std::string& copyName, const char* name);
//=============================================================================
void*
NelsonMatFileOpen(const char* filename, const char* mode, Nelson::Evaluator* evaluator)
{
    std::string openMode(mode);
    MatFile file;
    file.evaluator = evaluator;
    file.filename = filename;
    try {
        if (openMode == "r") {
            file.handle = Mat_Open(filename, MAT_ACC_RDONLY);
        } else if (openMode == "u") {
            file.handle = Mat_Open(filename, MAT_ACC_RDWR);
        } else if (openMode == "w" || openMode == "w4" || openMode == "w6" || openMode == "w7"
            || openMode == "wL" || openMode == "wz" || openMode == "w7.3") {
            mat_ft version = MAT_FT_MAT5;
            if (openMode == "w4") {
                version = MAT_FT_MAT4;
            } else if (openMode == "w7.3") {
                version = MAT_FT_MAT73;
            }
            if (openMode == "w4" || openMode == "w6") {
                file.compression = MAT_COMPRESSION_NONE;
            }
            std::string header = Nelson::createHeaderMatioFile();
            file.handle = Mat_CreateVer(filename, header.c_str(), version);
        }
    } catch (...) {
        return nullptr;
    }
    if (file.handle == nullptr) {
        return nullptr;
    }
    if (Mat_GetVersion(file.handle) == MAT_FT_MAT4) {
        file.compression = MAT_COMPRESSION_NONE;
    }
    return new MatFile(file);
}
//=============================================================================
int
NelsonMatFileClose(void* file)
{
    auto* matFile = (MatFile*)file;
    int res = Mat_Close(matFile->handle);
    delete matFile;
    return res;
}
//=============================================================================
void
NelsonMatFileNames(void* file, std::vector<std::string>* names)
{
    size_t count = 0;
    char* const* directory = Mat_GetDir(((MatFile*)file)->handle, &count);
    names->clear();
    for (size_t k = 0; directory != nullptr && k < count; ++k) {
        names->push_back(directory[k]);
    }
}
//=============================================================================
bool
NelsonMatFileRead(void* file, const char* name, Nelson::ArrayOf* value, bool* isGlobal)
{
    matvar_t* variable = Mat_VarRead(((MatFile*)file)->handle, name);
    if (variable == nullptr) {
        return false;
    }
    bool res = false;
    *isGlobal = variable->isGlobal != 0;
    try {
        res = Nelson::LoadMatioVariable(((MatFile*)file)->evaluator, variable, false, *value);
    } catch (...) {
        res = false;
    }
    Mat_VarFree(variable);
    return res;
}
//=============================================================================
bool
NelsonMatFileWrite(void* file, const char* name, const Nelson::ArrayOf* value, bool isGlobal)
{
    auto* matFile = (MatFile*)file;
    if (matFile->handle == nullptr) {
        return false;
    }
    std::vector<std::string> names;
    NelsonMatFileNames(file, &names);
    bool exists = std::find(names.begin(), names.end(), name) != names.end();
    matvar_t* variable = nullptr;
    try {
        variable = Nelson::SaveMatioVariable(
            matFile->evaluator, name, *value, Mat_GetVersion(matFile->handle));
    } catch (...) {
        return false;
    }
    if (variable == nullptr) {
        return false;
    }
    variable->isGlobal = isGlobal ? 1 : 0;
    bool res = (!exists || NelsonMatFileDelete(file, name))
        && Mat_VarWrite(matFile->handle, variable, matFile->compression) == 0;
    Mat_VarFree(variable);
    return res;
}
//=============================================================================
bool
NelsonMatFileDelete(void* file, const char* name)
{
    auto* matFile = (MatFile*)file;
    if (matFile->handle == nullptr) {
        return false;
    }
    if (Mat_GetVersion(matFile->handle) == MAT_FT_MAT73) {
        return deleteByRewriting(matFile, name);
    }
    return Mat_VarDelete(matFile->handle, name) == 0;
}
//=============================================================================
// Mat_VarDelete can lose other variables of a v7.3 file that holds structures or cells.
bool
deleteByRewriting(MatFile* matFile, const char* name)
{
    std::vector<std::string> names;
    NelsonMatFileNames(matFile, &names);
    if (std::find(names.begin(), names.end(), name) == names.end()) {
        return false;
    }
    std::string copyName = matFile->filename + ".tmp";
    while (Nelson::FileSystemWrapper::Path::exists(copyName)) {
        copyName += ".tmp";
    }
    if (!copyOtherVariables(matFile, copyName, name)) {
        Nelson::FileSystemWrapper::Path::remove(copyName);
        return false;
    }
    Mat_Close(matFile->handle);
    Nelson::FileSystemWrapper::Path target(matFile->filename);
    Nelson::FileSystemWrapper::Path copy(copyName);
    std::string errorMessage;
    bool res = Nelson::FileSystemWrapper::Path::copy_file(copy, target, errorMessage);
    // On failure, the copy is kept: it may be the only complete file.
    if (res) {
        Nelson::FileSystemWrapper::Path::remove(copyName);
    }
    matFile->handle = Mat_Open(matFile->filename.c_str(), MAT_ACC_RDWR);
    return res && matFile->handle != nullptr;
}
//=============================================================================
bool
copyOtherVariables(MatFile* matFile, const std::string& copyName, const char* name)
{
    std::string header = Nelson::createHeaderMatioFile();
    mat_t* copy = Mat_CreateVer(copyName.c_str(), header.c_str(), MAT_FT_MAT73);
    if (copy == nullptr) {
        return false;
    }
    std::vector<std::string> names;
    NelsonMatFileNames(matFile, &names);
    bool res = true;
    for (size_t k = 0; res && k < names.size(); ++k) {
        if (names[k] == name) {
            continue;
        }
        matvar_t* variable = Mat_VarRead(matFile->handle, names[k].c_str());
        res = variable != nullptr && Mat_VarWrite(copy, variable, matFile->compression) == 0;
        Mat_VarFree(variable);
    }
    return Mat_Close(copy) == 0 && res;
}
//=============================================================================
