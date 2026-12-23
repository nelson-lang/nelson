%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = getDelayModel(sys)
  % [H, tau] = getDelayModel(sys)
  % [A, B1, B2, C1, C2, D11, D12, D21, D22, E, tau] = getDelayModel(sys)
  % the last channels of H are connected by the delays tau
  nargoutchk(0, 11);
  [A, B, C, D, E, delays] = fullMatrices(sys);
  if nargout <= 2
    H = ss();
    H.TsValue = sys.TsValue;
    H.TimeUnitValue = sys.TimeUnitValue;
    varargout = {withMatrices(H, A, B, C, D, E, []), delays};
    return
  end
  [ny, nu] = size(sys);
  varargout = {A, B(:, 1:nu), B(:, nu + 1:end), C(1:ny, :), C(ny + 1:end, :), ...
      D(1:ny, 1:nu), D(1:ny, nu + 1:end), D(ny + 1:end, 1:nu), D(ny + 1:end, nu + 1:end), E, delays};
end
%=============================================================================
