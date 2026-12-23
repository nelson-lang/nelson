%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = assignProperty(sys, name, value)
  switch name
    case {'A', 'B', 'C', 'D', 'E'}
      if ~isempty(sys.InternalDelayValue)
        error('Nelson:control_system:internalDelayMatrix', ...
          'Matrix %s cannot be changed because the model has internal delays.', name);
      end
      sys = assignMatrix(sys, name, value);
    case 'Offsets'
      if ~isempty(value) && ~isstruct(value)
        error('Nelson:control_system:invalidType', '%s expected.', 'Structure');
      end
      sys.Offsets = value;
    case 'Scaled'
      if ~isscalar(value) || ~(islogical(value) || isnumeric(value))
        error('Nelson:control_system:invalidType', '%s expected.', 'Logical scalar');
      end
      sys.Scaled = logical(value);
    otherwise
      sys.(name) = value;
  end
end
%=============================================================================
function sys = assignMatrix(sys, name, value)
  if ~isnumeric(value)
    error('Nelson:control_system:invalidType', '%s expected.', 'Numeric matrix');
  end
  [ny, nu] = size(sys);
  n = size(sys.A, 1);
  isEmptyModel = n == 0 && isempty(sys.B) && isempty(sys.C) && isempty(sys.D);
  value = double(value);
  if isempty(value) && any(strcmp(name, {'B', 'C', 'D'}))
    [~, B, C, D] = fullMatrices(sys);
    current = struct('B', B, 'C', C, 'D', D);
    value = zeros(size(current.(name)));
  end
  sys.(name) = value;
  if n == 0 && strcmp(name, 'A') && size(value, 1) == size(value, 2) && ~isempty(value)
    % the states added to a gain are not connected
    n = size(value, 1);
    sys.B = zeros(n, nu);
    sys.C = zeros(ny, n);
  end
  if isEmptyModel
    return
  end
  expected = struct('A', [n, n], 'B', [n, nu], 'C', [ny, n], 'D', [ny, nu], 'E', [n, n]);
  isDefault = strcmp(name, 'E') && isempty(value);
  if ~isDefault && ~isequal(size(value), expected.(name))
    error('Nelson:control_system:stateSpaceSize', 'Wrong size for matrix %s.', name);
  end
end
%=============================================================================
