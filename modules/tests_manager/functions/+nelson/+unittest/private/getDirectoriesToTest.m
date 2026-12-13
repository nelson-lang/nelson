%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function directories = getDirectoriesToTest(param) %#ok<NLS0026>
  directories = [];
  if iscellstr(param)
    for k = param(:)'
      resolved = resolveTestDirectory(k{1});
      if ~isempty(resolved)
        if isempty(directories)
          directories = {resolved};
        else
          directories = [directories; resolved];
        end
      end
    end
  elseif ischar(param)
    resolved = resolveTestDirectory(param);
    if ~isempty(resolved)
      directories = {resolved};
    end
  end
end
%=============================================================================
function resolved = resolveTestDirectory(name)
  resolved = '';
  if ~ischar(name)
    return
  end
  % A module name or a file is handled by getModulesToTest / getFilesToTest,
  % so only a genuine directory that is neither is treated as a directory
  % target here.
  if ismodule(name) || isfile(name)
    return
  end
  if isdir(name)
    resolved = fullpath(name);
    lastChar = resolved(end);
    if lastChar ~= '/' && lastChar ~= '\'
      resolved = [resolved, '/'];
    end
  end
end
%=============================================================================
