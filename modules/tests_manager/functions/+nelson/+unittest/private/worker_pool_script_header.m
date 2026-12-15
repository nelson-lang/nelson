%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
function content = worker_pool_script_header(privateDir)
  content = {
    'setenv(''NELSON_UNITTEST_RUNFILE_WORKER'', ''TRUE'');'
    ['addpath(', nelsonStringLiteral(privateDir), ');']
    'if ~ismodule(''tests_manager''); run([nelsonroot(), ''/modules/tests_manager/loader.m'']); end;'
    'if ~ismodule(''json''); run([nelsonroot(), ''/modules/json/loader.m'']); end;'
    'worker_files = {};'
  };
end
%=============================================================================
