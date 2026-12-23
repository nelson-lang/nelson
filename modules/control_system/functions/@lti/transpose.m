%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = transpose(sys)
  if lti.isModelArray(sys)
    res = lti.mapModels(@transpose, sys);
    return
  end
  res = lti.clearDescription(transposeData(sys));
  res.InputDelayValue = sys.OutputDelayValue;
  res.OutputDelayValue = sys.InputDelayValue;
  if ~isa(sys, 'ss')
    res.IODelayValue = sys.IODelayValue.';
  end
  res = clearChannels(res);
end
%=============================================================================
function sys = clearChannels(sys)
  sys.InputNameValue = {};
  sys.InputUnitValue = {};
  sys.InputGroupValue = [];
  sys.OutputNameValue = {};
  sys.OutputUnitValue = {};
  sys.OutputGroupValue = [];
end
%=============================================================================
