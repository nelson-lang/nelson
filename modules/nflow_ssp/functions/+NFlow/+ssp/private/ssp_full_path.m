%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function p = ssp_full_path(p)
  % Absolute path of an existing or new file.
  p = char(p);
  isAbsolute = ~isempty(p) && (p(1) == '/' || p(1) == '\' || (numel(p) > 1 && p(2) == ':'));
  if ~isAbsolute
    p = fullfile(pwd(), p);
  end
end
%=============================================================================
