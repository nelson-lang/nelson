%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Mantissa (1, 2 or 5) and power of ten of a step of the nice sequence.
function [mantissa, scale] = polarNiceStepParts(step)
  scale = 10 ^ floor(log10(step) + 1e-9);
  mantissa = round(step / scale);
end
%=============================================================================
