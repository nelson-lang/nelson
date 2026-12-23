%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = subsref(sys, s)
  switch s(1).type
    case '()'
      if numel(s(1).subs) > 2
        sys = lti.selectModels(sys, s(1).subs(3:end));
        s(1).subs = s(1).subs(1:2);
      end
      [outputs, inputs] = lti.channelIndices(sys, s(1).subs);
      select = @(x) lti.keepChannelMetadata(selectChannels(x, outputs, inputs), outputs, inputs);
      if lti.isModelArray(sys)
        value = lti.mapModels(select, sys);
      else
        value = select(sys);
      end
      value.NotesValue = [];
      value.UserData = [];
    case '.'
      name = dotName(sys, s(1).subs);
      if lti.isModelArray(sys)
        value = lti.arrayProperty(sys, name);
      else
        value = sys.(name);
      end
    otherwise
      error('Nelson:control_system:invalidSubscript:illegalIndexingStructureArgumentTypeValue', ...
        'Illegal indexing structure argument: type %s expected.', "'.' or '()'");
  end
  if numel(s) > 1
    [varargout{1:nargout}] = subsref(value, s(2:end));
  else
    varargout{1} = value;
  end
end
%=============================================================================
