%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function tf = isDeletionValue(value)
  % only a literal [] deletes: an empty variable is a value
  tf = isa(value, 'double') && isequal(size(value), [0 0]) && ~nelson.interpreter.internal.isComputedEmpty(value);
end
%=============================================================================
