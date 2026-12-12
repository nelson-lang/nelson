%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function skip_if_no_native_unittest_runner()
  hasProcessRunner = exist('nelson.unittest.internal.runProcesses', 'builtin') == 5;
  hasProcessSupervisor = ...
    exist('nelson.unittest.internal.processSupervisorStart', 'builtin') == 5;
  skip_testsuite(~hasProcessRunner || ~hasProcessSupervisor, ...
    'Native unittest process supervisor is not available.');
end
