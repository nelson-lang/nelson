%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = subsasgn(varargin)
  obj = varargin{1};
  s = varargin{2};
  value = varargin{3};
  if strcmp(s(1).type, '()')
    if length(s) > 1
      currentValue = subsref(obj, s(1));
      value = subsasgn(currentValue, s(2:end), value);
    end
    if length(s) == 1 && lti.isDeletionValue(value)
      obj = deleteSubsystem(obj, s(1).subs);
    else
      obj = assignSubsystem(obj, s(1).subs, value);
    end
    varargout{1} = obj;
    return
  end
  if strcmp(s(1).type, '{}')
    error('Nelson:control_system:invalidSubscript:illegalIndexingStructureArgumentTypeValue', ...
      'Illegal indexing structure argument: type %s expected.', "'.' or '()'");
  end
  if ~strcmp(s(1).type, '.')
    error('Nelson:control_system:invalidSubscript:notAValidIndexingExpression', 'Not a valid indexing expression');
  end
  name = s(1).subs;
  if ~isprop(obj, name)
    msg = _('No property of the class ''%s'' matches the identifier ''%s''.');
    error('Nelson:control_system:unknownProperty', sprintf(msg, 'ss', name));
  end
  if length(s) > 1
    currentValue = subscriptGet(obj, name);
    value = subsasgn(currentValue, s(2:end), value);
  end
  switch name
    case 'Ts'
      obj.Ts = lti.validateSampleTime(value);
      obj.Internal.Ts = obj.Ts;
      obj.Internal.IsStatic = false;
    case 'TimeUnit'
      obj.TimeUnit = lti.validateTimeUnit(value);
    case 'Name'
      obj.Name = lti.validateTextScalar('Name', value);
    otherwise
      obj = subscriptSet(obj, name, value);
  end
  varargout{1} = obj;
end
%=============================================================================
function obj = deleteSubsystem(obj, subs)
  [outputs, inputs] = lti.remainingChannels(obj, subs);
  B = obj.B;
  C = obj.C;
  D = obj.D;
  if ~isempty(B)
    obj.B = B(:, inputs);
  end
  if ~isempty(C)
    obj.C = C(outputs, :);
  end
  obj.D = D(outputs, inputs);
  obj = lti.keepChannelMetadata(obj, outputs, inputs);
end
%=============================================================================
function obj = assignSubsystem(obj, indices, value)
  if length(indices) ~= 2
    error('Nelson:control_system:invalidSubscript', '%s expected.', 'Two indices');
  end
  value = ss(value);
  lti.checkSampleTimeCompatibility(obj, value);
  outputs = indices{1};
  inputs = indices{2};
  D = obj.D;
  D(outputs, inputs) = value.D;
  obj.D = D;
  if isempty(obj.A) && isempty(value.A)
    return
  end
  if ~isequal(obj.A, value.A)
    if isempty(value.A)
      return
    end
    error('Nelson:control_system:invalidAssignment', 'State-space assignment must preserve the state matrix.');
  end
  B = obj.B;
  C = obj.C;
  if ~isempty(B) && ~isempty(value.B)
    B(:, inputs) = value.B;
    obj.B = B;
  end
  if ~isempty(C) && ~isempty(value.C)
    C(outputs, :) = value.C;
    obj.C = C;
  end
end
%=============================================================================
