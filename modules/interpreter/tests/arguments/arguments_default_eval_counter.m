%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = arguments_default_eval_counter()
  global arguments_default_eval_count
  arguments_default_eval_count = arguments_default_eval_count + 1;
  value = arguments_default_eval_count;
end
