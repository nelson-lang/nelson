%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = selectChannels(sys, outputs, inputs)
  [ny, nu] = size(sys);
  [A, B, C, D, E, delays] = fullMatrices(sys);
  outputs = [reshape(outputs, 1, []), ny + (1:numel(delays))];
  inputs = [reshape(inputs, 1, []), nu + (1:numel(delays))];
  sys = withMatrices(sys, A, B(:, inputs), C(outputs, :), D(outputs, inputs), E, delays);
end
%=============================================================================
