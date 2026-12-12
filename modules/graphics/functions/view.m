%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = view(varargin)
  % view(2), view(3)
  % view([0 90]), view([0 90 0])
  % view(az, el)

  narginchk(0, 3);
  nargoutchk(0, 2);
  if chartConvenience('view', varargin)
    return
  end

  if (nargin == 0)
    ax = gca();
    args = {ax};
  elseif (nargin == 1)
    if (isgraphics(varargin{1}, 'axes'))
      % view(ax) queries that axes, without touching the current figure
      args = {varargin{1}};
    else
      ax = gca();
      args = {ax, varargin{1}};
    end
  elseif (nargin == 2)
    if (isgraphics(varargin{1}))
      args = {varargin{1}, varargin{2}};
    else
      ax = gca();
      args = {ax, varargin{1}, varargin{2}};
    end
  else
    args = varargin;
  end
  % the same view changes nothing, not even a camera placed by hand
  if (nargout == 0 && isgraphics(args{1}, 'axes') && isequal(args{1}.View, requestedView(args)))
    varargout = {};
    return
  end
  [azimuth, elevation] = nelson.graphics.internal.view(args{:});
  if (nargout == 0)
    varargout = {};
  elseif (nargout == 1)
    varargout{1} = [azimuth, elevation];
  else
    varargout{1} = azimuth;
    varargout{2} = elevation;
  end
end
%=============================================================================
function v = requestedView(args)
  % [az el] asked by view(ax, az, el), view(ax, [az el]), view(ax, 2) or view(ax, 3)
  v = [];
  if (numel(args) == 3)
    v = [args{2}, args{3}];
  elseif (numel(args) == 2 && isnumeric(args{2}))
    v = reshape(args{2}, 1, []);
    if (isequal(v, 2))
      v = [0, 90];
    elseif (isequal(v, 3))
      v = [-37.5, 30];
    end
  end
end
%=============================================================================
