%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = gtext(str, varargin)
  % gtext(str), gtext(str, Name, Value), t = gtext(...): each text is placed where the
  % mouse is clicked in the current figure, one click per element of str
  narginchk(1, Inf);
  nargoutchk(0, 1);
  strings = gtextStrings(str);
  if mod(numel(varargin), 2) ~= 0
    error('Nelson:gtext:invalidOption', 'Name-value arguments must come in pairs.');
  end
  fig = gcf();
  ax = gca();
  t = gobjects(0, 1);
  for k = 1:numel(strings)
    [x, y] = ginput(1);
    if isempty(x)
      break
    end
    if ~isempty(fig.CurrentAxes)
      ax = fig.CurrentAxes;
    end
    t(end + 1, 1) = text(ax, x, y, strings{k}, varargin{:}); %#ok<AGROW>
  end
  if nargout > 0
    varargout{1} = t;
  end
end
%=============================================================================
function strings = gtextStrings(str)
  % one text per element of a cell or string array, per row of a character matrix
  if ischar(str)
    if isempty(str)
      strings = {''};
    else
      strings = cellstr(str);
    end
  elseif isstring(str) || iscellstr(str)
    strings = cellstr(str);
    strings = strings(:)';
  elseif iscell(str)
    strings = str(:)';
  else
    msg = 'The text must be a character vector, a character array, a cell array or a string array.';
    error('Nelson:gtext:invalidText', msg);
  end
end
%=============================================================================
