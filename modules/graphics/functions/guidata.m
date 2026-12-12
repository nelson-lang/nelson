%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = guidata(varargin)
  narginchk(1, 2);
  fig = guidataFigure(varargin{1});
  if nargin == 2
    nargoutchk(0, 0);
    setappdata(fig, 'UsedByGUIData_m', varargin{2});
    return
  end
  nargoutchk(0, 1);
  if isappdata(fig, 'UsedByGUIData_m')
    varargout{1} = getappdata(fig, 'UsedByGUIData_m');
  else
    varargout{1} = [];
  end
end
%=============================================================================
function fig = guidataFigure(h)
  fig = [];
  if ~ischar(h) && ~isstring(h) && isscalar(h) && isgraphics(h)
    fig = ancestor(h, 'figure');
  end
  if isempty(fig)
    error('Nelson:guidata:invalidInput', 'Object must be a figure or one of its descendants.');
  end
end
%=============================================================================
