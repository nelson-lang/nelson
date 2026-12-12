%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = linestyleorder(varargin)
  narginchk(0, 2);
  nargoutchk(0, 1);
  args = convertStringToCharArgs(varargin);
  if ~isempty(args) && isscalar(args{1}) && isgraphics(args{1})
    ax = args{1};
    args = args(2:end);
    if ~isprop(ax, 'LineStyleOrder')
      error('Nelson:linestyleorder:invalidAxes', 'First argument must be an axes.');
    end
  else
    if numel(args) > 1
      error('Nelson:narginchk:tooManyInputs', 'Too many input arguments.');
    end
    ax = gca();
  end
  if isempty(args)
    varargout{1} = ax.LineStyleOrder;
    return
  end
  ax.LineStyleOrder = lineStyleOrderValue(args{1});
  if nargout == 1
    varargout{1} = ax.LineStyleOrder;
  end
end
%=============================================================================
function styles = lineStyleOrderValue(value)
  if ischar(value) && strcmpi(value, 'mixedstyles')
    styles = {'-', '--', '-.', ':'};
    return
  end
  if ischar(value) && strcmpi(value, 'mixedmarkers')
    styles = {'-o', '-*', '-^', '-x', '-s', '-p', '-d'};
    return
  end
  if ischar(value)
    styles = {value};
  elseif iscellstr(value)
    styles = value(:)';
  else
    styles = {};
  end
  if isempty(styles) || ~all(cellfun(@isLineStyleSpecifier, styles))
    error('Nelson:linestyleorder:invalidStyles', ...
      'Line styles must be ''mixedstyles'', ''mixedmarkers'' or line and marker specifiers.');
  end
end
%=============================================================================
function tf = isLineStyleSpecifier(spec)
  % a line style, a marker, or both, without a color
  pattern = '^(--|-\.|-|:)?(o|\+|\*|\.|x|s|d|v|\^|<|>|p|h|square|diamond|pentagram|hexagram)?$';
  tf = ischar(spec) && ~isempty(spec) && ~isempty(regexp(spec, pattern, 'once'));
end
%=============================================================================
