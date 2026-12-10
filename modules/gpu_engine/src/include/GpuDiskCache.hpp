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
#include <cstddef>
#include <cstdint>
#include <string>
#include "nlsGpu_engine_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
// Files kept between sessions for one device: the compiled pipelines that the back-end asks to
// store, and small choices such as the fastest product kernel. Nothing is kept when the folder
// is empty (no preferences folder, or one that cannot be written).
void
GpuDiskCacheOpen(const std::string& deviceKey);
bool
GpuDiskCacheEnabled();
size_t
GpuDiskCacheLoad(size_t keySize, const uint8_t* key, size_t valueSize, uint8_t* value,
    void* userdata1, void* userdata2);
void
GpuDiskCacheStore(size_t keySize, const uint8_t* key, size_t valueSize, const uint8_t* value,
    void* userdata1, void* userdata2);
NLSGPU_ENGINE_IMPEXP bool
GpuDiskCacheReadText(const std::string& name, std::string& text);
NLSGPU_ENGINE_IMPEXP void
GpuDiskCacheWriteText(const std::string& name, const std::string& text);
// the folder of the device (empty when nothing is kept), the bytes of its files, and removing
// them: the kernels are compiled again, and kept again, when they are next used
NLSGPU_ENGINE_IMPEXP std::wstring
GpuDiskCacheFolder();
NLSGPU_ENGINE_IMPEXP uint64_t
GpuDiskCacheBytes();
NLSGPU_ENGINE_IMPEXP void
GpuDiskCacheClear();
//=============================================================================
} // namespace Nelson
//=============================================================================
