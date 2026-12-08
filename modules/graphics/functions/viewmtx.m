%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function T = viewmtx(az, el, phi, xc)
  % T = viewmtx(az, el)            orthographic view transform
  % T = viewmtx(az, el, phi)       perspective, phi = view angle in degrees
  % T = viewmtx(az, el, phi, xc)   perspective about the point xc
  narginchk(2, 4);
  nargoutchk(0, 1);
  viewAngle = 0;
  if nargin >= 3
    viewAngle = phi;
  end
  checkAngle(az, 'az');
  checkAngle(el, 'el');
  checkAngle(viewAngle, 'phi');
  useSingle = isa(az, 'single') || isa(el, 'single') || isa(viewAngle, 'single');
  a = double(az) * pi / 180;
  e = double(el) * pi / 180;
  R = [cos(a), sin(a), 0; ...
    -sin(e) * sin(a), sin(e) * cos(a), cos(e); ...
    cos(e) * sin(a), -cos(e) * cos(a), sin(e)];
  T = eye(4);
  T(1:3, 1:3) = R;
  if double(viewAngle) > 0
    if nargin < 4
      % the unit cube centre, moved back by its half diagonal
      shift = -R * [0.5; 0.5; 0.5] - [0; 0; sqrt(3) / 2];
    else
      if ~isnumeric(xc) || ~isreal(xc) || numel(xc) ~= 3
        error('Nelson:viewmtx:invalidCenter', 'xc must be a real three-element vector.');
      end
      useSingle = useSingle || isa(xc, 'single');
      shift = -R * double(xc(:));
    end
    T(1:3, 4) = shift;
    d = sqrt(2) * tan(double(viewAngle) * pi / 360);
    T = [eye(3), zeros(3, 1); 0, 0, -d, 1] * T;
  end
  if useSingle
    T = single(T);
  end
end
%=============================================================================
function checkAngle(value, name)
  if ~isnumeric(value) || ~isreal(value) || ~isscalar(value)
    error('Nelson:viewmtx:invalidAngle', '%s must be a real numeric scalar.', name);
  end
end
%=============================================================================
