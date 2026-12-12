%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
function tf = runfile_isSkipError(ex)
  % a figure that cannot be drawn in a disconnected Windows session skips the test
  skipIds = {'Nelson:tests_manager:testsuite_skipped', 'Nelson:graphics:figureSessionDisconnected'};
  tf = any(strcmp(ex.identifier, skipIds));
end
%=============================================================================
