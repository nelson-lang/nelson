/*
 * Copyright (c) 2016-present Allan CORNET (Nelson)
 * This file is part of Nelson.
 * SPDX-License-Identifier: LGPL-3.0-or-later
 */
#pragma once

#ifdef __cplusplus
extern "C" {
#endif

/* Same arguments as the f2c command line, argv[0] included.
 * Messages are written to messagesFile. Returns the exit code.
 * Not thread safe. */
int f2cTranslate(int argc, char** argv, const char* messagesFile);

#ifdef __cplusplus
}
#endif
