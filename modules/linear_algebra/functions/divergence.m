%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function div = divergence(varargin)
  % divergence of a 2-D or 3-D vector field
  %   div = divergence(X, Y, U, V) or divergence(U, V)
  %   div = divergence(X, Y, Z, U, V, W) or divergence(U, V, W)
  switch nargin
    case 2
      [U, V] = deal(varargin{:});
      checkPlanar(U, V);
      [X, Y] = meshgrid(1:size(U, 2), 1:size(U, 1));
      div = planarDivergence(X, Y, U, V);
    case 4
      [X, Y, U, V] = deal(varargin{:});
      checkPlanar(U, V, X, Y);
      div = planarDivergence(X, Y, U, V);
    case 3
      [U, V, W] = deal(varargin{:});
      checkVolume(U, V, W);
      [X, Y, Z] = meshgrid(1:size(U, 2), 1:size(U, 1), 1:size(U, 3));
      div = volumeDivergence(X, Y, Z, U, V, W);
    case 6
      [X, Y, Z, U, V, W] = deal(varargin{:});
      checkVolume(U, V, W, X, Y, Z);
      div = volumeDivergence(X, Y, Z, U, V, W);
    otherwise
      error('Nelson:divergence:invalidNumberOfInputs', 'Wrong number of input arguments.');
  end
end
%=============================================================================
function checkPlanar(varargin)
  if ~all(cellfun(@(a) isequal(size(a), size(varargin{1})), varargin))
    error('Nelson:divergence:inputSizeMismatch', 'X, Y, U and V must have the same size.');
  end
end
%=============================================================================
function checkVolume(varargin)
  if ndims(varargin{1}) ~= 3
    error('Nelson:divergence:notVolume', 'U, V and W must be 3-D arrays.');
  end
  if ~all(cellfun(@(a) isequal(size(a), size(varargin{1})), varargin))
    error('Nelson:divergence:inputSizeMismatch3D', 'X, Y, Z, U, V and W must have the same size.');
  end
end
%=============================================================================
function div = planarDivergence(X, Y, U, V)
  xv = X(1, :);
  yv = Y(:, 1);
  [dUdx, ~] = gradient(U, xv, yv);
  [~, dVdy] = gradient(V, xv, yv);
  div = dUdx + dVdy;
end
%=============================================================================
function div = volumeDivergence(X, Y, Z, U, V, W)
  xv = squeeze(X(1, :, 1));
  yv = squeeze(Y(:, 1, 1));
  zv = squeeze(Z(1, 1, :));
  [dUdx, ~, ~] = gradient(U, xv, yv, zv);
  [~, dVdy, ~] = gradient(V, xv, yv, zv);
  [~, ~, dWdz] = gradient(W, xv, yv, zv);
  div = dUdx + dVdy + dWdz;
end
%=============================================================================
