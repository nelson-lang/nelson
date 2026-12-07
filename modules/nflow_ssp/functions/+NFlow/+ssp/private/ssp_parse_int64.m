%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function v = ssp_parse_int64(text, typeName)
  % Exact parse of a list of 64-bit integers (no round trip through double).
  parts = strsplit(strtrim(char(text)));
  if strcmp(typeName, 'UInt64')
    v = zeros(1, numel(parts), 'uint64');
  else
    v = zeros(1, numel(parts), 'int64');
  end
  for k = 1:numel(parts)
    p = parts{k};
    if isempty(p)
      continue
    end
    negative = p(1) == '-';
    if negative || p(1) == '+'
      p = p(2:end);
    end
    if strcmp(typeName, 'UInt64')
      acc = uint64(0);
      for c = p
        acc = acc * uint64(10) + uint64(c - '0');
      end
      v(k) = acc;
    else
      acc = int64(0);
      for c = p
        if negative
          acc = acc * int64(10) - int64(c - '0');
        else
          acc = acc * int64(10) + int64(c - '0');
        end
      end
      v(k) = acc;
    end
  end
end
%=============================================================================
