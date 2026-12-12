//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "Evaluator.hpp"
#include "NelsonGateway.hpp"
#include "zipBuiltin.hpp"
#include "unzipBuiltin.hpp"
#include "applicationArchiveBuiltin.hpp"
#include "zipOpenBuiltin.hpp"
#include "zipEntriesBuiltin.hpp"
#include "zipReadBuiltin.hpp"
#include "zipWriteBuiltin.hpp"
#include "zipAddBuiltin.hpp"
#include "zipCloseBuiltin.hpp"
#include "zipCompressionsBuiltin.hpp"
#include "zipRewriteBuiltin.hpp"
#include "streamCompressBuiltin.hpp"
#include "streamDecompressBuiltin.hpp"
#include "streamCompressFileBuiltin.hpp"
#include "streamDecompressFileBuiltin.hpp"
#include "streamVersionBuiltin.hpp"
#include "zipFopenBuiltin.hpp"
#include "tarBuiltin.hpp"
#include "untarBuiltin.hpp"
#include "tarOpenBuiltin.hpp"
#include "tarEntriesBuiltin.hpp"
#include "tarReadBuiltin.hpp"
#include "tarWriteBuiltin.hpp"
#include "tarAddBuiltin.hpp"
#include "tarCloseBuiltin.hpp"
#include "tarFopenBuiltin.hpp"
#include "tarExtractBuiltin.hpp"
#include "streamFopenBuiltin.hpp"
#include "streamTobytesBuiltin.hpp"
#include "archiveOpenBuiltin.hpp"
#include "tarCompressionsBuiltin.hpp"
#include "interruptibleBuiltin.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
const std::wstring gatewayName = L"file_archiver";
//=============================================================================
static const nlsGateway gateway[] = {
    { "nelson.io.internal.applicationArchive",
        (ptrBuiltin)Nelson::FileArchiverGateway::applicationArchiveBuiltin, 0, -6 },
    { "zip",
        (ptrBuiltin)
            Nelson::FileArchiverGateway::interruptible<Nelson::FileArchiverGateway::zipBuiltin>,
        -1, -3 },
    { "nelson.io.internal.unzip",
        (ptrBuiltin)
            Nelson::FileArchiverGateway::interruptible<Nelson::FileArchiverGateway::unzipBuiltin>,
        -1, -2 },
    { "nelson.io.internal.zipOpen", (ptrBuiltin)Nelson::FileArchiverGateway::zipOpenBuiltin, 1, 4 },
    { "nelson.io.internal.zipEntries", (ptrBuiltin)Nelson::FileArchiverGateway::zipEntriesBuiltin,
        1, 1 },
    { "nelson.io.internal.zipRead", (ptrBuiltin)Nelson::FileArchiverGateway::zipReadBuiltin, 1, 3 },
    { "nelson.io.internal.zipWrite", (ptrBuiltin)Nelson::FileArchiverGateway::zipWriteBuiltin, 0,
        6 },
    { "nelson.io.internal.zipAdd",
        (ptrBuiltin)
            Nelson::FileArchiverGateway::interruptible<Nelson::FileArchiverGateway::zipAddBuiltin>,
        1, 5 },
    { "nelson.io.internal.zipClose",
        (ptrBuiltin)Nelson::FileArchiverGateway::interruptible<
            Nelson::FileArchiverGateway::zipCloseBuiltin>,
        1, 2 },
    { "nelson.io.internal.zipCompressions",
        (ptrBuiltin)Nelson::FileArchiverGateway::zipCompressionsBuiltin, 1, 0 },
    { "nelson.io.internal.zipRewrite",
        (ptrBuiltin)Nelson::FileArchiverGateway::interruptible<
            Nelson::FileArchiverGateway::zipRewriteBuiltin>,
        0, 4 },
    { "nelson.io.internal.zipFopen", (ptrBuiltin)Nelson::FileArchiverGateway::zipFopenBuiltin, 1,
        9 },
    { "nelson.io.internal.streamCompress",
        (ptrBuiltin)Nelson::FileArchiverGateway::interruptible<
            Nelson::FileArchiverGateway::streamCompressBuiltin>,
        1, 4 },
    { "nelson.io.internal.streamDecompress",
        (ptrBuiltin)Nelson::FileArchiverGateway::interruptible<
            Nelson::FileArchiverGateway::streamDecompressBuiltin>,
        1, 3 },
    { "nelson.io.internal.streamCompressfile",
        (ptrBuiltin)Nelson::FileArchiverGateway::interruptible<
            Nelson::FileArchiverGateway::streamCompressFileBuiltin>,
        0, 5 },
    { "nelson.io.internal.streamDecompressfile",
        (ptrBuiltin)Nelson::FileArchiverGateway::interruptible<
            Nelson::FileArchiverGateway::streamDecompressFileBuiltin>,
        0, 4 },
    { "nelson.io.internal.streamVersion",
        (ptrBuiltin)Nelson::FileArchiverGateway::streamVersionBuiltin, 1, 1 },
    { "nelson.io.internal.streamFopen", (ptrBuiltin)Nelson::FileArchiverGateway::streamFopenBuiltin,
        1, 8 },
    { "nelson.io.internal.streamTobytes",
        (ptrBuiltin)Nelson::FileArchiverGateway::streamTobytesBuiltin, 1, 1 },
    { "tar",
        (ptrBuiltin)
            Nelson::FileArchiverGateway::interruptible<Nelson::FileArchiverGateway::tarBuiltin>,
        -1, -3 },
    { "nelson.io.internal.untar",
        (ptrBuiltin)
            Nelson::FileArchiverGateway::interruptible<Nelson::FileArchiverGateway::untarBuiltin>,
        -1, -2 },
    { "nelson.io.internal.tarOpen", (ptrBuiltin)Nelson::FileArchiverGateway::tarOpenBuiltin, 1, 4 },
    { "nelson.io.internal.tarEntries", (ptrBuiltin)Nelson::FileArchiverGateway::tarEntriesBuiltin,
        1, 1 },
    { "nelson.io.internal.tarRead", (ptrBuiltin)Nelson::FileArchiverGateway::tarReadBuiltin, 1, 3 },
    { "nelson.io.internal.tarWrite", (ptrBuiltin)Nelson::FileArchiverGateway::tarWriteBuiltin, 0,
        4 },
    { "nelson.io.internal.tarAdd",
        (ptrBuiltin)
            Nelson::FileArchiverGateway::interruptible<Nelson::FileArchiverGateway::tarAddBuiltin>,
        1, 3 },
    { "nelson.io.internal.tarClose",
        (ptrBuiltin)Nelson::FileArchiverGateway::interruptible<
            Nelson::FileArchiverGateway::tarCloseBuiltin>,
        1, 2 },
    { "nelson.io.internal.tarFopen", (ptrBuiltin)Nelson::FileArchiverGateway::tarFopenBuiltin, 1,
        6 },
    { "nelson.io.internal.tarExtract",
        (ptrBuiltin)Nelson::FileArchiverGateway::interruptible<
            Nelson::FileArchiverGateway::tarExtractBuiltin>,
        1, 2 },
    { "nelson.io.internal.archiveOpen", (ptrBuiltin)Nelson::FileArchiverGateway::archiveOpenBuiltin,
        1, 2 },
    { "nelson.io.internal.tarCompressions",
        (ptrBuiltin)Nelson::FileArchiverGateway::tarCompressionsBuiltin, 1, 0 },
};
//=============================================================================
NLS_GATEWAY_FUNC(gateway)
//=============================================================================
NLS_GATEWAY_REMOVE(gateway)
//=============================================================================
