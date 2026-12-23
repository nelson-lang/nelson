%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = d2c(varargin)
  % sysc = d2c(sysd)
  % sysc = d2c(sysd, method)
  % sysc = d2c(sysd, 'prewarp', w0)
  if lti.isModelArray(varargin{:})
    varargout = lti.mapOutputs(nargout, @d2c, varargin);
    return
  end

  narginchk(1, 3);
  nargoutchk(0, 1);

  sys = varargin{1};
  if ~isdt(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'Discrete model');
  end
  method = lti.conversionMethod(varargin, false);
  Ts = abs(sys.Ts);
  if method == 'M'
    if ~issiso(sys)
      error('Nelson:control_system:invalidType', '%s expected.', 'SISO LTI model');
    end
    terms = channelTerms(tf(d2c(zpk(lti.undelayed(sys)), 'matched')));
  else
    if any(strcmp(sys.VariableValue, {'z^-1', 'q^-1'}))
      sys.Variable = 'z';
    end
    terms = channelTerms(sys);
    for k = 1:numel(terms)
      channel = tf(d2c(ss(tf(terms{k}{1}, terms{k}{2}, sys.TsValue)), varargin{2:end}));
      terms{k} = {channel.Numerator{1}, channel.Denominator{1}};
    end
  end
  sysc = lti.copyModelMetadata(tf.fromTerms(terms, 0), sys);
  sysc.TsValue = 0;
  sysc.VariableValue = 's';
  sysc.InputDelayValue = 0;
  sysc.OutputDelayValue = 0;
  sysc.IODelayValue = 0;
  sysc.InputDelay = sys.InputDelay * Ts;
  sysc.OutputDelay = sys.OutputDelay * Ts;
  sysc.IODelay = sys.IODelay * Ts;
  varargout{1} = sysc;
end
%=============================================================================
