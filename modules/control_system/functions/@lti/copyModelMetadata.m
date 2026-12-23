%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function out = copyModelMetadata(out, in)
  % everything but the data, the sample time and the variable
  names = {'TimeUnitValue', 'InputNameValue', 'InputUnitValue', 'InputGroupValue', 'OutputNameValue', ...
    'OutputUnitValue', 'OutputGroupValue', 'NotesValue', 'UserData', 'NameValue', 'SamplingGridValue', ...
    'InputDelayValue', 'OutputDelayValue'};
  for k = 1:numel(names)
    out.(names{k}) = in.(names{k});
  end
  if isa(in, 'ss') || all(in.IODelayValue(:) == 0)
    return
  end
  if isa(out, 'ss')
    [out.InputDelayValue, out.OutputDelayValue, rest] = lti.splitDelay(lti.channelDelays(in));
    out = withChannelDelay(out, rest);
  else
    out.IODelayValue = in.IODelayValue;
  end
end
%=============================================================================
