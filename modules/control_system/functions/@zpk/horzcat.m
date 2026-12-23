%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = horzcat(varargin)
  % [A, B]
  % a tf or ss model in the list gives the class of its own concatenation
  isMixed = any(cellfun(@(model) isa(model, 'tf') || isa(model, 'ss'), varargin));
  if isMixed
    models = cellfun(@tf, varargin, 'UniformOutput', false);
    sys = zpk(horzcat(models{:}));
    return
  end
  sys = zpk(varargin{1});
  for k = 2:nargin
    sysA = sys;
    sysB = zpk(varargin{k});
    if size(sysA, 1) ~= size(sysB, 1)
      error('Nelson:control_system:systemsOutputIncompatible', 'dimensions of systems output is incompatible.')
    end
    sys.Z = [sysA.Z, sysB.Z];
    sys.P = [sysA.P, sysB.P];
    sys.K = [sysA.K, sysB.K];
    sys.Ts = lti.resolveSampleTime(sysA, sysB);
    if isstatic(sysA)
      sys.Variable = sysB.Variable;
    end
    sys.TimeUnit = mergeTimeUnit(sysA, sysB);
    sys.InputName = lti.mergeCellMetadata(sysA.InputName, size(sysA, 2), sysB.InputName, size(sysB, 2), 'concat');
    sys.InputUnit = lti.mergeCellMetadata(sysA.InputUnit, size(sysA, 2), sysB.InputUnit, size(sysB, 2), 'concat');
    sys.OutputName = lti.mergeCellMetadata(sysA.OutputName, size(sysA, 1), sysB.OutputName, size(sysB, 1), 'match');
    sys.OutputUnit = lti.mergeCellMetadata(sysA.OutputUnit, size(sysA, 1), sysB.OutputUnit, size(sysB, 1), 'match');
    sys.UserData = mergeUserData(sysA, sysB);
  end
end
%=============================================================================
