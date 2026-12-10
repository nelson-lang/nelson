%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function option = interactionModeOption(args, allowed, optionPosition)
  % The lower-case option of a mode function ('toggle' when none is given),
  % checked against the allowed ones.
  if isempty(args)
    option = 'toggle';
    return;
  end
  option = args{1};
  if ~((ischar(option) && isrow(option)) || isStringScalar(option))
    error('Nelson:graphics:wrongTypeForInput', 'Wrong type for input arguments.');
  end
  option = lower(convertStringsToChars(option));
  mustBeMember(option, allowed, optionPosition);
end
%=============================================================================
