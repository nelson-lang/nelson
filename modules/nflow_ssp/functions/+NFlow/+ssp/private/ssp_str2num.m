%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function v = ssp_str2num(s)
  % Parse an xs:double / xs:long list ("1 2.5 INF") into a row vector.
  s = strtrim(char(s));
  if isempty(s)
    v = [];
    return
  end
  parts = strsplit(s);
  v = zeros(1, numel(parts));
  for k = 1:numel(parts)
    p = parts{k};
    switch upper(p)
      case 'INF'
        v(k) = Inf;
      case '-INF'
        v(k) = -Inf;
      case 'NAN'
        v(k) = NaN;
      otherwise
        v(k) = str2double(p);
    end
  end
end
%=============================================================================
