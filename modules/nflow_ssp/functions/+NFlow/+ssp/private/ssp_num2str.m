%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function s = ssp_num2str(v)
  % Lossless text form of a numeric or logical value (space separated list).
  if islogical(v)
    parts = cell(1, numel(v));
    for k = 1:numel(v)
      if v(k)
        parts{k} = 'true';
      else
        parts{k} = 'false';
      end
    end
    s = strjoin(parts, ' ');
    return
  end
  if isempty(v)
    s = '';
    return
  end
  if isinteger(v)
    vv = v(:).';
    parts = cell(1, numel(vv));
    for k = 1:numel(vv)
      parts{k} = num2str(vv(k));
    end
  else
    parts = cell(1, numel(v));
    vv = double(v(:).');
    for k = 1:numel(vv)
      x = vv(k);
      if isnan(x)
        parts{k} = 'NaN';
      elseif isinf(x)
        if x > 0
          parts{k} = 'INF';
        else
          parts{k} = '-INF';
        end
      elseif x == fix(x) && abs(x) < 1e15
        parts{k} = sprintf('%d', x);
      else
        % Shortest text that reads back to the same double.
        parts{k} = sprintf('%.15g', x);
        if str2double(parts{k}) ~= x
          parts{k} = sprintf('%.16g', x);
          if str2double(parts{k}) ~= x
            parts{k} = sprintf('%.17g', x);
          end
        end
      end
    end
  end
  s = strjoin(parts, ' ');
end
%=============================================================================
