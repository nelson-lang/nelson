%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function t = isjTime(values, lo, hi, n)
  % time of the improved Sheather-Jones rule for values binned on [lo, hi], n distinct values
  % the root of the fixed-point equation is searched from 0, a bounded minimum replaces it on failure
  p = problemLocal(values, lo, hi, n);
  t = rootLocal(p);
  if isnan(t)
    t = minimumLocal(p);
  end
end
%=============================================================================
function p = problemLocal(values, lo, hi, n)
  % cosine coefficients of the histogram on 2^14 bins of [lo, hi]
  bins = 2 ^ 14;
  values = values(values >= lo & values <= hi);
  edges = linspace(lo, hi, bins + 1)';
  bin = min(max(floor((values - lo) / ((hi - lo) / bins)) + 1, 1), bins);
  down = values < edges(bin);
  bin(down) = bin(down) - 1;
  up = bin < bins & values >= edges(bin + 1);
  bin(up) = bin(up) + 1;
  counts = accumarray(bin(:), 1, [bins, 1]);
  h = counts / sum(counts);
  weight = [1; 2 * exp(-1i * (1:bins - 1)' * pi / (2 * bins))];
  a = real(weight .* fft([h(1:2:end); h(end:-2:2)]));
  a2 = (a(2:end) / 2) .^ 2;
  squares = (1:bins - 1)' .^ 2;
  % exact zero terms are dropped: at negative t they would give 0 * Inf
  keep = a2 ~= 0;
  a2 = a2(keep);
  squares = squares(keep);
  p.n = n;
  p.valid = all(isfinite(a2));
  p.scaled = squares * pi ^ 2;
  p.terms = cell(1, 7);
  for s = 2:7
    p.terms{s} = squares .^ s .* a2;
  end
end
%=============================================================================
function value = fixedPointLocal(t, p)
  % t minus the time given by the plug-in recursion over the derivative functionals
  if ~p.valid
    value = NaN;
    return
  end
  f = 2 * pi ^ 14 * sumLocal(p, 7, t);
  for s = 6:-1:2
    k0 = prod(1:2:2 * s - 1) / sqrt(2 * pi);
    c = (1 + (1 / 2) ^ (s + 1 / 2)) / 3;
    time = (2 * c * k0 / p.n / f) ^ (2 / (3 + 2 * s));
    f = 2 * pi ^ (2 * s) * sumLocal(p, s, time);
  end
  value = t - (2 * p.n * sqrt(pi) * f) ^ (-2 / 5);
end
%=============================================================================
function f = sumLocal(p, s, t)
  % sum of terms .* exp(-scaled * t); the scaled values increase, so the underflowing tail adds zero
  x = p.scaled * t;
  if isnan(t)
    f = NaN;
  elseif x(end) < -709.79
    % at negative t the largest exponential overflows and the positive terms sum to Inf
    f = Inf;
  else
    m = sum(x <= 745.2);
    f = sum(p.terms{s}(1:m) .* exp(-x(1:m)));
  end
end
%=============================================================================
function tf = isValidValueLocal(value)
  tf = isreal(value) && isfinite(value);
end
%=============================================================================
function t = rootLocal(p)
  % sign change searched outward from 0, then Brent-Dekker steps; NaN when the search fails
  t = NaN;
  fb = fixedPointLocal(0, p);
  if ~isValidValueLocal(fb)
    return
  end
  a = 0;
  b = 0;
  fa = fb;
  dx = 1 / 50;
  while fb ~= 0 && (fa > 0) == (fb > 0)
    dx = sqrt(2) * dx;
    a = -dx;
    fa = fixedPointLocal(a, p);
    if ~isValidValueLocal(fa)
      return
    end
    if (fa > 0) ~= (fb > 0)
      break
    end
    b = dx;
    fb = fixedPointLocal(b, p);
    if ~isValidValueLocal(fb)
      return
    end
  end
  t = brentZeroLocal(p, a, fa, b, fb);
end
%=============================================================================
function b = brentZeroLocal(p, a, fa, b, fb)
  c = a;
  fc = fa;
  d = b - c;
  e = d;
  while fb ~= 0
    if (fa > 0) == (fb > 0)
      a = c;
      fa = fc;
      d = b - c;
      e = d;
    end
    if abs(fa) < abs(fb)
      c = b;
      b = a;
      a = c;
      fc = fb;
      fb = fa;
      fa = fc;
    end
    m = 0.5 * (a - b);
    tol = 2 * eps * max(abs(b), 1);
    if abs(m) <= tol || fb == 0
      break
    end
    if abs(e) < tol || abs(fc) <= abs(fb)
      d = m;
      e = m;
    else
      s = fb / fc;
      if a == c
        num = 2 * m * s;
        den = 1 - s;
      else
        den = fc / fa;
        r = fb / fa;
        num = s * (2 * m * den * (den - r) - (b - c) * (r - 1));
        den = (den - 1) * (r - 1) * (s - 1);
      end
      if num > 0
        den = -den;
      else
        num = -num;
      end
      if 2 * num < 3 * m * den - abs(tol * den) && num < abs(0.5 * e * den)
        e = d;
        d = num / den;
      else
        d = m;
        e = m;
      end
    end
    c = b;
    fc = fb;
    if abs(d) > tol
      b = b + d;
    else
      b = b - sign(b - a) * tol;
    end
    fb = fixedPointLocal(b, p);
  end
end
%=============================================================================
function xf = minimumLocal(p)
  % golden section and parabolic steps on |t - time(t)| over [0, 0.1], absolute tolerance 1e-4
  a = 0;
  b = 0.1;
  tol = 1e-4;
  seps = sqrt(eps);
  golden = 0.5 * (3 - sqrt(5));
  v = a + golden * (b - a);
  w = v;
  xf = v;
  d = 0;
  e = 0;
  fx = abs(fixedPointLocal(xf, p));
  fv = fx;
  fw = fx;
  xm = 0.5 * (a + b);
  tol1 = seps * abs(xf) + tol / 3;
  tol2 = 2 * tol1;
  count = 1;
  while abs(xf - xm) > tol2 - 0.5 * (b - a) && count < 500
    useGolden = true;
    if abs(e) > tol1
      useGolden = false;
      r = (xf - w) * (fx - fv);
      q = (xf - v) * (fx - fw);
      num = (xf - v) * q - (xf - w) * r;
      q = 2 * (q - r);
      if q > 0
        num = -num;
      end
      q = abs(q);
      r = e;
      e = d;
      if abs(num) < abs(0.5 * q * r) && num > q * (a - xf) && num < q * (b - xf)
        d = num / q;
        x = xf + d;
        if x - a < tol2 || b - x < tol2
          d = tol1 * (sign(xm - xf) + (xm == xf));
        end
      else
        useGolden = true;
      end
    end
    if useGolden
      if xf >= xm
        e = a - xf;
      else
        e = b - xf;
      end
      d = golden * e;
    end
    x = xf + (sign(d) + (d == 0)) * max(abs(d), tol1);
    fu = abs(fixedPointLocal(x, p));
    count = count + 1;
    if fu <= fx
      if x >= xf
        a = xf;
      else
        b = xf;
      end
      v = w;
      fv = fw;
      w = xf;
      fw = fx;
      xf = x;
      fx = fu;
    else
      if x < xf
        a = x;
      else
        b = x;
      end
      if fu <= fw || w == xf
        v = w;
        fv = fw;
        w = x;
        fw = fu;
      elseif fu <= fv || v == xf || v == w
        v = x;
        fv = fu;
      end
    end
    xm = 0.5 * (a + b);
    tol1 = seps * abs(xf) + tol / 3;
    tol2 = 2 * tol1;
  end
end
%=============================================================================
