%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = surface(varargin)
  % surface(X, Y, Z)
  % surface(X, Y, Z, C)
  % surface(Z)
  % surface(Z, C)
  % surface(ax, ...)
  nargoutchk(0, 1);
  [h, hasData] = surfaceCreate(varargin{:});
  % a surface made here has no data sources nor data tip template
  if hasData
    % the low-level surface fills its data once: it does not follow ZData
    set(h, 'Primitive', 'on', 'XDataMode', 'manual', 'YDataMode', 'manual', 'CDataMode', 'manual');
  else
    set(h, 'Primitive', 'on');
  end
  if nargout > 0
    varargout{1} = h;
  end
end
%=============================================================================
