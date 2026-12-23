%=============================================================================
% Copyright (c) 2017 September Daniel Mårtensson (Swedish Embedded Control Systems Toolbox)
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = impulse(varargin)
  % Do a impulse response of a transfer function or a state space model
  % [y,t,x] = impulse(sys)
  % [y,t,x] = impulse(sys,tFinal)
  % [y,t,x] = impulse(sys,[t0,tFinal])
  % [y,t,x] = impulse(sys,t)
  % impulse(...)
  if lti.isModelArray(varargin{:})
    lti.plotModels(@impulse, nargout, varargin);
    return
  end

  narginchk(1, 2);
  nargoutchk(0, 3);

  sys = varargin{1};
  if ~islti(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end
  if ~isa(sys, 'ss')
    sys = ss(sys);
  end
  if ~issiso(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'SISO LTI model');
  end

  % an unspecified sample time is one period
  Ts = abs(sys.Ts);

  if nargin > 1
    t = varargin{2};
  else
    t = 10;
  end

  if isvector(t) && ~isscalar(t)
    if (numel(t) == 2)
      if (Ts > 0)
        t = t(1):Ts:t(2);
      else
        t = t(1):0.01:t(2); % Sample time assumed to be 0.01
      end
    end
  else
    if (Ts > 0)
      t = 0:Ts:t;
    else
      t = 0:0.01:t; % Sample time assumed to be 0.01
    end
  end

  u = zeros(size(sys.B, 2), length(t));
  if (Ts ~= 0)
    % Discrete-time: the impulse has a unit area over the first sample.
    u(:, 1) = 1 / Ts;
    x0 = zeros(size(sys.A, 1), 1);
  else
    % Continuous-time: the impulse moves the states from 0 to B.
    if ~isempty(sys.InternalDelay)
      error('Nelson:control_system:internalDelayNotSupported', ...
        'This operation is not supported for models with internal delays.');
    end
    sys = explicitForm(sys);
    delay = lti.channelDelays(sys);
    sys.InputDelay = 0;
    sys.OutputDelay = delay;
    x0 = sys.B;
  end

  % Call lsim!
  if nargout == 0
    lsim(sys, u, t, x0);
    ax = gca();
    % Dotted light gray baseline through y = 0, kept behind the response.
    xLimits = ax.XLim;
    yLimits = ax.YLim;
    hold(ax, 'on');
    topChildren = ax.Children;
    hBaseline = plot(ax, xLimits, [0, 0], ':', 'Color', [0.8, 0.8, 0.8]);
    ax.XLim = xLimits;
    ax.YLim = yLimits;
    ax.Children = [topChildren; hBaseline];
    hold(ax, 'off');
    title(ax, _('Impulse Response'));
  else
    [Y, T, X] = lsim(sys, u, t, x0);
    varargout{1} = Y;
    if nargout > 1
      varargout{2} = T;
    end
    if nargout > 2
      varargout{3} = X;
    end
  end
end
