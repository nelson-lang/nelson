%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function uiresume(varargin)
  % uiresume(fig): ends the uiwait waiting on the figure.
  narginchk(0, 1);
  if nargin == 0
    fig = gcf();
  else
    fig = varargin{1};
  end
  if ~(isscalar(fig) && isgraphics(fig) && strcmp(get(fig, 'Type'), 'figure'))
    error('Nelson:uiresume:invalidInputType', 'Figure object expected.');
  end
  set(fig, 'WaitStatus', 'inactive');
end
%=============================================================================
