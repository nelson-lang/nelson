%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [left, right] = toCommonModel(left, right)
  % frd is chosen before ss, ss before zpk, and zpk before tf
  if isa(left, 'frd')
    right = withSamePoints(left, right);
    return
  elseif isa(right, 'frd')
    left = withSamePoints(right, left);
    return
  end
  if isa(left, 'ss') || isa(right, 'ss')
    className = 'ss';
  elseif isa(left, 'zpk') || isa(right, 'zpk')
    className = 'zpk';
  else
    className = 'tf';
  end
  left = convertOperand(left, className);
  right = convertOperand(right, className);
end
%=============================================================================
function sys = convertOperand(operand, className)
  if isa(operand, className)
    sys = operand;
    return
  end
  if isnumeric(operand) && ismatrix(operand)
    operand = double(full(operand));
  elseif ~islti(operand)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end
  sys = feval(className, operand);
end
%=============================================================================
