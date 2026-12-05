%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Shared helper for the Windows installer tests (not a test itself: no test_
% prefix, so the runner does not collect it).
%
%   cleanup = onCleanup(@() remove_test_directory(directory));
%
% An unattended Inno Setup uninstall returns as soon as its temporary copy of
% the uninstaller has started: that copy, and real-time antivirus scanning of
% freshly written executables, can keep files of the folder open for a few
% more seconds (much longer under x64 emulation on Windows ARM64). Removing the
% folder right away then fails with "Access is denied". Retry for a while and
% raise the last error only if the folder is still locked after that.
%=============================================================================
function remove_test_directory(directory)
  if ~isfolder(directory)
    return
  end
  lastError = [];
  for attempt = 1:120
    try
      rmdir(directory, 's');
      return
    catch err
      lastError = err;
      if ~isfolder(directory)
        return
      end
      sleep(0.5);
    end
  end
  rethrow(lastError);
end
%=============================================================================
