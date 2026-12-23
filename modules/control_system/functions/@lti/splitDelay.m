%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [inputDelay, outputDelay, rest] = splitDelay(total)
  % largest delays of the inputs, then of the outputs, and what is left for each channel
  inputDelay = min(total, [], 1).';
  rest = total - inputDelay.';
  outputDelay = min(rest, [], 2);
  rest = rest - outputDelay;
end
%=============================================================================
