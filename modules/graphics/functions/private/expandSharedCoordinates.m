%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [coordinates, transposed, matrixSize] = expandSharedCoordinates(coordinates)
  % Repeat the vectors shared by the columns of the matrix inputs (coordinates
  % or sizes).
  % Vectors matching only the number of columns make each row a series: the
  % matrices are then transposed. Other inputs are returned unchanged.
  transposed = false;
  matrixSize = [];
  isShared = cellfun(@(c) isvector(c), coordinates);
  isData = cellfun(@(c) ismatrix(c) && ~isvector(c) && ~isempty(c), coordinates);
  if ~any(isShared) || ~any(isData) || ~all(isShared | isData)
    return
  end
  matrices = coordinates(isData);
  matrixSize = size(matrices{1});
  if ~all(cellfun(@(c) isequal(size(c), matrixSize), matrices))
    return
  end
  lengths = cellfun(@numel, coordinates(isShared));
  if all(lengths == matrixSize(1))
    rowCount = matrixSize(1);
  elseif all(lengths == matrixSize(2))
    rowCount = matrixSize(2);
    transposed = true;
  else
    return
  end
  for k = 1:numel(coordinates)
    if isShared(k)
      values = reshape(coordinates{k}, rowCount, 1);
      coordinates{k} = repmat(values, 1, prod(matrixSize) / rowCount);
    elseif transposed
      coordinates{k} = coordinates{k}.';
    end
  end
end
%=============================================================================
