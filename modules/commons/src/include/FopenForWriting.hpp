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
#include <cstdio>
#ifdef _WIN32
#include <share.h>
#else
#include <cstring>
#include <fcntl.h>
#include <unistd.h>
#endif
//=============================================================================
namespace Nelson {
//=============================================================================
// Like fopen with a "w" or "a" mode, but other users never get write access.
inline FILE*
fopenForWriting(const char* path, const char* mode)
{
#ifdef _WIN32
    return _fsopen(path, mode, _SH_DENYNO);
#else
    const bool append = mode[0] == 'a';
    const bool update = std::strchr(mode, '+') != nullptr;
    int flags = (update ? O_RDWR : O_WRONLY) | O_CREAT | (append ? O_APPEND : O_TRUNC);
    if (std::strchr(mode, 'x') != nullptr) {
        flags |= O_EXCL;
    }
    // 0664 filtered by the umask, where fopen asks for 0666
    const int descriptor = ::open(path, flags, 0664);
    if (descriptor < 0) {
        return nullptr;
    }
    const char* streamMode = update ? (append ? "a+" : "w+") : (append ? "a" : "w");
    FILE* file = fdopen(descriptor, streamMode);
    if (file == nullptr) {
        ::close(descriptor);
    }
    return file;
#endif
}
//=============================================================================
} // namespace Nelson
//=============================================================================
