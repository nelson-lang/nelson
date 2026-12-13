%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--REUSE PROCESS-->
%=============================================================================
asserts.isequal(nargin('ecdf'), -2);
asserts.isequal(nargout('ecdf'), 4);
%=============================================================================
y = [3 1 4 1 5 9 2 6 5 3 5];
%=============================================================================
% Greenwood bounds, NaN on the first row and where every subject at risk fails
[F, X, FLO, FUP] = ecdf(y);
asserts.isequal(size(F), [8 1]);
ref = [0; 0.181818181818182; 0.272727272727273; 0.454545454545455; 0.545454545454545; 0.818181818181818; ...
  0.909090909090909; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 1]);
asserts.isapprox(X, [1; 1; 2; 3; 4; 5; 6; 9], 1e-12);
asserts.isequal(size(FLO), [8 1]);
ref = [NaN; 0; 0.00954012095691376; 0.160293273463916; 0.251202364373007; 0.590255058799017; ...
  0.739204333133848; NaN];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [8 1]);
ref = [NaN; 0.409744941200983; 0.535914424497632; 0.748797635626993; 0.839706726536084; 1; 1; NaN];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf(y');
asserts.isequal(size(F), [8 1]);
ref = [0; 0.181818181818182; 0.272727272727273; 0.454545454545455; 0.545454545454545; 0.818181818181818; ...
  0.909090909090909; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 1]);
asserts.isapprox(X, [1; 1; 2; 3; 4; 5; 6; 9], 1e-12);
asserts.isequal(size(FLO), [8 1]);
ref = [NaN; 0; 0.00954012095691376; 0.160293273463916; 0.251202364373007; 0.590255058799017; ...
  0.739204333133848; NaN];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [8 1]);
ref = [NaN; 0.409744941200983; 0.535914424497632; 0.748797635626993; 0.839706726536084; 1; 1; NaN];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf(y, 'Alpha', 0.1);
asserts.isequal(size(F), [8 1]);
ref = [0; 0.181818181818182; 0.272727272727273; 0.454545454545455; 0.545454545454545; 0.818181818181818; ...
  0.909090909090909; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 1]);
asserts.isapprox(X, [1; 1; 2; 3; 4; 5; 6; 9], 1e-12);
asserts.isequal(size(FLO), [8 1]);
ref = [NaN; 0; 0.0518536523081238; 0.207601239698603; 0.298510330607694; 0.626899651872994; ...
  0.766517600174259; NaN];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [8 1]);
ref = [NaN; 0.373100348127006; 0.493600893146422; 0.701489669392306; 0.792398760301397; 1; 1; NaN];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf(y, 'Bounds', 'on');
asserts.isequal(size(F), [8 1]);
ref = [0; 0.181818181818182; 0.272727272727273; 0.454545454545455; 0.545454545454545; 0.818181818181818; ...
  0.909090909090909; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 1]);
asserts.isapprox(X, [1; 1; 2; 3; 4; 5; 6; 9], 1e-12);
asserts.isequal(size(FLO), [8 1]);
ref = [NaN; 0; 0.00954012095691376; 0.160293273463916; 0.251202364373007; 0.590255058799017; ...
  0.739204333133848; NaN];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [8 1]);
ref = [NaN; 0.409744941200983; 0.535914424497632; 0.748797635626993; 0.839706726536084; 1; 1; NaN];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf(5);
asserts.isequal(size(F), [2 1]);
asserts.isapprox(F, [0; 1], 1e-12);
asserts.isequal(size(X), [2 1]);
asserts.isapprox(X, [5; 5], 1e-12);
asserts.isequal(size(FLO), [2 1]);
asserts.isapprox(FLO, [NaN; NaN], 1e-12);
asserts.isequal(size(FUP), [2 1]);
asserts.isapprox(FUP, [NaN; NaN], 1e-12);
[F, X, FLO, FUP] = ecdf([2 2 2]);
asserts.isequal(size(F), [2 1]);
asserts.isapprox(F, [0; 1], 1e-12);
asserts.isequal(size(X), [2 1]);
asserts.isapprox(X, [2; 2], 1e-12);
asserts.isequal(size(FLO), [2 1]);
asserts.isapprox(FLO, [NaN; NaN], 1e-12);
asserts.isequal(size(FUP), [2 1]);
asserts.isapprox(FUP, [NaN; NaN], 1e-12);
[F, X, FLO, FUP] = ecdf([3 1 2 2]);
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.25; 0.75; 1], 1e-12);
asserts.isequal(size(X), [4 1]);
asserts.isapprox(X, [1; 1; 2; 3], 1e-12);
asserts.isequal(size(FLO), [4 1]);
asserts.isapprox(FLO, [NaN; 0; 0.325655349721436; NaN], 1e-12);
asserts.isequal(size(FUP), [4 1]);
asserts.isapprox(FUP, [NaN; 0.674344650278564; 1; NaN], 1e-12);
%=============================================================================
% function names, abbreviated and case insensitive
[F, X, FLO, FUP] = ecdf(y, 'Function', 'survivor');
asserts.isequal(size(F), [8 1]);
ref = [1; 0.818181818181818; 0.727272727272727; 0.545454545454545; 0.454545454545455; 0.181818181818182; ...
  0.0909090909090909; 0];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 1]);
asserts.isapprox(X, [1; 1; 2; 3; 4; 5; 6; 9], 1e-12);
asserts.isequal(size(FLO), [8 1]);
ref = [NaN; 0.590255058799017; 0.464085575502368; 0.251202364373007; 0.160293273463916; 0; 0; NaN];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [8 1]);
ref = [NaN; 1; 0.990459879043086; 0.839706726536084; 0.748797635626993; 0.409744941200983; ...
  0.260795666866152; NaN];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf(y, 'Function', 'cumulative hazard');
asserts.isequal(size(F), [8 1]);
ref = [0; 0.181818181818182; 0.292929292929293; 0.542929292929293; 0.70959595959596; 1.30959595959596; ...
  1.80959595959596; 2.80959595959596];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 1]);
asserts.isapprox(X, [1; 1; 2; 3; 4; 5; 6; 9], 1e-12);
asserts.isequal(size(FLO), [8 1]);
ref = [NaN; 0; 0; 0.0623398706517772; 0.128499253127267; 0.41592463256792; 0.483318030229121; ...
  0.443064327307957];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [8 1]);
ref = [NaN; 0.433800695336305; 0.625976743990467; 1.02351871520681; 1.29069266606465; 2.203267286624; ...
  3.1358738889628; 5.17612759188396];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf(y, 'Function', 'cumhazard');
asserts.isequal(size(F), [8 1]);
ref = [0; 0.181818181818182; 0.292929292929293; 0.542929292929293; 0.70959595959596; 1.30959595959596; ...
  1.80959595959596; 2.80959595959596];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 1]);
asserts.isapprox(X, [1; 1; 2; 3; 4; 5; 6; 9], 1e-12);
asserts.isequal(size(FLO), [8 1]);
ref = [NaN; 0; 0; 0.0623398706517772; 0.128499253127267; 0.41592463256792; 0.483318030229121; ...
  0.443064327307957];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [8 1]);
ref = [NaN; 0.433800695336305; 0.625976743990467; 1.02351871520681; 1.29069266606465; 2.203267286624; ...
  3.1358738889628; 5.17612759188396];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf(y, 'Function', 'cdf');
asserts.isequal(size(F), [8 1]);
ref = [0; 0.181818181818182; 0.272727272727273; 0.454545454545455; 0.545454545454545; 0.818181818181818; ...
  0.909090909090909; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 1]);
asserts.isapprox(X, [1; 1; 2; 3; 4; 5; 6; 9], 1e-12);
asserts.isequal(size(FLO), [8 1]);
ref = [NaN; 0; 0.00954012095691376; 0.160293273463916; 0.251202364373007; 0.590255058799017; ...
  0.739204333133848; NaN];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [8 1]);
ref = [NaN; 0.409744941200983; 0.535914424497632; 0.748797635626993; 0.839706726536084; 1; 1; NaN];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf(y, 'func', 'survivor');
asserts.isequal(size(F), [8 1]);
ref = [1; 0.818181818181818; 0.727272727272727; 0.545454545454545; 0.454545454545455; 0.181818181818182; ...
  0.0909090909090909; 0];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 1]);
asserts.isapprox(X, [1; 1; 2; 3; 4; 5; 6; 9], 1e-12);
asserts.isequal(size(FLO), [8 1]);
ref = [NaN; 0.590255058799017; 0.464085575502368; 0.251202364373007; 0.160293273463916; 0; 0; NaN];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [8 1]);
ref = [NaN; 1; 0.990459879043086; 0.839706726536084; 0.748797635626993; 0.409744941200983; ...
  0.260795666866152; NaN];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf(y, 'Function', 'surv');
asserts.isequal(size(F), [8 1]);
ref = [1; 0.818181818181818; 0.727272727272727; 0.545454545454545; 0.454545454545455; 0.181818181818182; ...
  0.0909090909090909; 0];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 1]);
asserts.isapprox(X, [1; 1; 2; 3; 4; 5; 6; 9], 1e-12);
asserts.isequal(size(FLO), [8 1]);
ref = [NaN; 0.590255058799017; 0.464085575502368; 0.251202364373007; 0.160293273463916; 0; 0; NaN];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [8 1]);
ref = [NaN; 1; 0.990459879043086; 0.839706726536084; 0.748797635626993; 0.409744941200983; ...
  0.260795666866152; NaN];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf(y, 'Function', 'cumulative');
asserts.isequal(size(F), [8 1]);
ref = [0; 0.181818181818182; 0.292929292929293; 0.542929292929293; 0.70959595959596; 1.30959595959596; ...
  1.80959595959596; 2.80959595959596];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 1]);
asserts.isapprox(X, [1; 1; 2; 3; 4; 5; 6; 9], 1e-12);
asserts.isequal(size(FLO), [8 1]);
ref = [NaN; 0; 0; 0.0623398706517772; 0.128499253127267; 0.41592463256792; 0.483318030229121; ...
  0.443064327307957];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [8 1]);
ref = [NaN; 0.433800695336305; 0.625976743990467; 1.02351871520681; 1.29069266606465; 2.203267286624; ...
  3.1358738889628; 5.17612759188396];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf(y, 'Function', 'CDF');
asserts.isequal(size(F), [8 1]);
ref = [0; 0.181818181818182; 0.272727272727273; 0.454545454545455; 0.545454545454545; 0.818181818181818; ...
  0.909090909090909; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 1]);
asserts.isapprox(X, [1; 1; 2; 3; 4; 5; 6; 9], 1e-12);
asserts.isequal(size(FLO), [8 1]);
ref = [NaN; 0; 0.00954012095691376; 0.160293273463916; 0.251202364373007; 0.590255058799017; ...
  0.739204333133848; NaN];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [8 1]);
ref = [NaN; 0.409744941200983; 0.535914424497632; 0.748797635626993; 0.839706726536084; 1; 1; NaN];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf(y, 'Function', 'c');
asserts.isequal(size(F), [8 1]);
ref = [0; 0.181818181818182; 0.292929292929293; 0.542929292929293; 0.70959595959596; 1.30959595959596; ...
  1.80959595959596; 2.80959595959596];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 1]);
asserts.isapprox(X, [1; 1; 2; 3; 4; 5; 6; 9], 1e-12);
asserts.isequal(size(FLO), [8 1]);
ref = [NaN; 0; 0; 0.0623398706517772; 0.128499253127267; 0.41592463256792; 0.483318030229121; ...
  0.443064327307957];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [8 1]);
ref = [NaN; 0.433800695336305; 0.625976743990467; 1.02351871520681; 1.29069266606465; 2.203267286624; ...
  3.1358738889628; 5.17612759188396];
asserts.isapprox(FUP, ref, 1e-12);
%=============================================================================
% right censoring
[F, X, FLO, FUP] = ecdf(y, 'Censoring', [0 0 1 0 0 1 0 0 0 0 0]);
asserts.isequal(size(F), [6 1]);
ref = [0; 0.181818181818182; 0.272727272727273; 0.454545454545455; 0.781818181818182; 0.890909090909091];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [6 1]);
asserts.isapprox(X, [1; 1; 2; 3; 5; 6], 1e-12);
asserts.isequal(size(FLO), [6 1]);
ref = [NaN; 0; 0.00954012095691376; 0.160293273463916; 0.519685892616454; 0.690817607773645];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [6 1]);
ref = [NaN; 0.409744941200983; 0.535914424497632; 0.748797635626993; 1; 1];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf(y, 'Censoring', [0 0 1 0 0 1 0 0 0 0 0], 'Function', 'survivor');
asserts.isequal(size(F), [6 1]);
ref = [1; 0.818181818181818; 0.727272727272727; 0.545454545454545; 0.218181818181818; 0.109090909090909];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [6 1]);
asserts.isapprox(X, [1; 1; 2; 3; 5; 6], 1e-12);
asserts.isequal(size(FLO), [6 1]);
ref = [NaN; 0.590255058799017; 0.464085575502368; 0.251202364373007; 0; 0];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [6 1]);
ref = [NaN; 1; 0.990459879043086; 0.839706726536084; 0.480314107383546; 0.309182392226355];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf(y, 'Censoring', [0 0 1 0 0 1 0 0 0 0 0], 'Function', 'cumulative hazard');
asserts.isequal(size(F), [6 1]);
ref = [0; 0.181818181818182; 0.292929292929293; 0.542929292929293; 1.14292929292929; 1.64292929292929];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [6 1]);
asserts.isapprox(X, [1; 1; 2; 3; 5; 6], 1e-12);
asserts.isequal(size(FLO), [6 1]);
ref = [NaN; 0; 0; 0.0623398706517772; 0.311099231385271; 0.35750875611581];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [6 1]);
ref = [NaN; 0.433800695336305; 0.625976743990467; 1.02351871520681; 1.97475935447331; 2.92834982974278];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf([1 2 3 4], 'Censoring', [0 0 0 1]);
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.25; 0.5; 0.75], 1e-12);
asserts.isequal(size(X), [4 1]);
asserts.isapprox(X, [1; 1; 2; 3], 1e-12);
asserts.isequal(size(FLO), [4 1]);
asserts.isapprox(FLO, [NaN; 0; 0.0100090038649864; 0.325655349721436], 1e-12);
asserts.isequal(size(FUP), [4 1]);
asserts.isapprox(FUP, [NaN; 0.674344650278564; 0.989990996135014; 1], 1e-12);
[F, X, FLO, FUP] = ecdf(y, 'Censoring', logical([0 0 1 0 0 1 0 0 0 0 0]));
asserts.isequal(size(F), [6 1]);
ref = [0; 0.181818181818182; 0.272727272727273; 0.454545454545455; 0.781818181818182; 0.890909090909091];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [6 1]);
asserts.isapprox(X, [1; 1; 2; 3; 5; 6], 1e-12);
asserts.isequal(size(FLO), [6 1]);
ref = [NaN; 0; 0.00954012095691376; 0.160293273463916; 0.519685892616454; 0.690817607773645];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [6 1]);
ref = [NaN; 0.409744941200983; 0.535914424497632; 0.748797635626993; 1; 1];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf([1 2 3 4], 'Censoring', [0 0 0 1], 'Function', 'survivor');
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [1; 0.75; 0.5; 0.25], 1e-12);
asserts.isequal(size(X), [4 1]);
asserts.isapprox(X, [1; 1; 2; 3], 1e-12);
asserts.isequal(size(FLO), [4 1]);
asserts.isapprox(FLO, [NaN; 0.325655349721436; 0.0100090038649864; 0], 1e-12);
asserts.isequal(size(FUP), [4 1]);
asserts.isapprox(FUP, [NaN; 1; 0.989990996135014; 0.674344650278564], 1e-12);
[F, X, FLO, FUP] = ecdf([1 2 3 4], 'Censoring', [0 0 0 1], 'Function', 'cumulative hazard');
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.25; 0.583333333333333; 1.08333333333333], 1e-12);
asserts.isequal(size(X), [4 1]);
asserts.isapprox(X, [1; 1; 2; 3], 1e-12);
asserts.isequal(size(FLO), [4 1]);
asserts.isapprox(FLO, [NaN; 0; 0; 0], 1e-12);
asserts.isequal(size(FUP), [4 1]);
asserts.isapprox(FUP, [NaN; 0.739990996135014; 1.39998499355836; 2.35898400625356], 1e-12);
[F, X, FLO, FUP] = ecdf([1 2 3 4 5 6], 'Censoring', [1 0 1 0 1 1]);
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.2; 0.466666666666667], 1e-12);
asserts.isequal(size(X), [3 1]);
asserts.isapprox(X, [1; 2; 4], 1e-12);
asserts.isequal(size(FLO), [3 1]);
asserts.isapprox(FLO, [NaN; 0; 0], 1e-12);
asserts.isequal(size(FUP), [3 1]);
asserts.isapprox(FUP, [NaN; 0.550609016230633; 0.953233912129052], 1e-12);
[F, X, FLO, FUP] = ecdf([1 2 3 4 5 6], 'Censoring', [1 0 1 0 1 1], 'Function', 'survivor');
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [1; 0.8; 0.533333333333333], 1e-12);
asserts.isequal(size(X), [3 1]);
asserts.isapprox(X, [1; 2; 4], 1e-12);
asserts.isequal(size(FLO), [3 1]);
asserts.isapprox(FLO, [NaN; 0.449390983769367; 0.0467660878709483], 1e-12);
asserts.isequal(size(FUP), [3 1]);
asserts.isapprox(FUP, [NaN; 1; 1], 1e-12);
[F, X, FLO, FUP] = ecdf([1 2 3 4 5 6], 'Censoring', [1 0 1 0 1 1], 'Function', 'cumulative hazard');
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.2; 0.533333333333333], 1e-12);
asserts.isequal(size(X), [3 1]);
asserts.isapprox(X, [1; 2; 4], 1e-12);
asserts.isequal(size(FLO), [3 1]);
asserts.isapprox(FLO, [NaN; 0; 0], 1e-12);
asserts.isequal(size(FUP), [3 1]);
asserts.isapprox(FUP, [NaN; 0.591992796908011; 1.29523038063216], 1e-12);
[F, X, FLO, FUP] = ecdf(y, 'Censoring', [0 0 1 0 0 1 0 0 0 0 0], 'Alpha', 0.01);
asserts.isequal(size(F), [6 1]);
ref = [0; 0.181818181818182; 0.272727272727273; 0.454545454545455; 0.781818181818182; 0.890909090909091];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [6 1]);
asserts.isapprox(X, [1; 1; 2; 3; 5; 6], 1e-12);
asserts.isequal(size(FLO), [6 1]);
ref = [NaN; 0; 0; 0.0678325370420897; 0.43731795770278; 0.627944307006803];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [6 1]);
ref = [NaN; 0.481364719668945; 0.61861382125319; 0.841258372048819; 1; 1];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf(y', 'Censoring', [0 0 1 0 0 1 0 0 0 0 0]', 'Frequency', (1:11)');
asserts.isequal(size(F), [6 1]);
ref = [0; 0.0909090909090909; 0.196969696969697; 0.363636363636364; 0.771561771561772; 0.902097902097902];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [6 1]);
asserts.isapprox(X, [1; 1; 2; 3; 5; 6], 1e-12);
asserts.isequal(size(FLO), [6 1]);
ref = [NaN; 0.0215531867018617; 0.101020399624849; 0.247581738327733; 0.667090209839435; 0.827859729815008];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [6 1]);
ref = [NaN; 0.16026499511632; 0.292918994314545; 0.479690988944994; 0.876033333284108; 0.976336074380796];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf([2 1 1 3], 'Censoring', [1 0 1 0], 'Function', 'survivor');
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [1; 0.75; 0], 1e-12);
asserts.isequal(size(X), [3 1]);
asserts.isapprox(X, [1; 1; 3], 1e-12);
asserts.isequal(size(FLO), [3 1]);
asserts.isapprox(FLO, [NaN; 0.325655349721436; NaN], 1e-12);
asserts.isequal(size(FUP), [3 1]);
asserts.isapprox(FUP, [NaN; 1; NaN], 1e-12);
[F, X, FLO, FUP] = ecdf([1 2 3 4], 'Censoring', [1 0 0 0]);
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.333333333333333; 0.666666666666667; 1], 1e-12);
asserts.isequal(size(X), [4 1]);
asserts.isapprox(X, [1; 2; 3; 4], 1e-12);
asserts.isequal(size(FLO), [4 1]);
asserts.isapprox(FLO, [NaN; 0; 0.133232035960521; NaN], 1e-12);
asserts.isequal(size(FUP), [4 1]);
asserts.isapprox(FUP, [NaN; 0.866767964039479; 1; NaN], 1e-12);
[F, X, FLO, FUP] = ecdf([1 2 3 3], 'Censoring', [0 0 0 1]);
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.25; 0.5; 0.75], 1e-12);
asserts.isequal(size(X), [4 1]);
asserts.isapprox(X, [1; 1; 2; 3], 1e-12);
asserts.isequal(size(FLO), [4 1]);
asserts.isapprox(FLO, [NaN; 0; 0.0100090038649864; 0.325655349721436], 1e-12);
asserts.isequal(size(FUP), [4 1]);
asserts.isapprox(FUP, [NaN; 0.674344650278564; 0.989990996135014; 1], 1e-12);
[F, X, FLO, FUP] = ecdf([1 2 3 3], 'Censoring', [0 0 1 0]);
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.25; 0.5; 0.75], 1e-12);
asserts.isequal(size(X), [4 1]);
asserts.isapprox(X, [1; 1; 2; 3], 1e-12);
asserts.isequal(size(FLO), [4 1]);
asserts.isapprox(FLO, [NaN; 0; 0.0100090038649864; 0.325655349721436], 1e-12);
asserts.isequal(size(FUP), [4 1]);
asserts.isapprox(FUP, [NaN; 0.674344650278564; 0.989990996135014; 1], 1e-12);
[F, X, FLO, FUP] = ecdf([1 2 3 4], 'Censoring', [0 0 1 1], 'Function', 'cumulative hazard');
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.25; 0.583333333333333], 1e-12);
asserts.isequal(size(X), [3 1]);
asserts.isapprox(X, [1; 1; 2], 1e-12);
asserts.isequal(size(FLO), [3 1]);
asserts.isapprox(FLO, [NaN; 0; 0], 1e-12);
asserts.isequal(size(FUP), [3 1]);
asserts.isapprox(FUP, [NaN; 0.739990996135014; 1.39998499355836], 1e-12);
[F, X, FLO, FUP] = ecdf([1 1 2 2 3], 'Censoring', [0 1 0 1 0], 'Function', 'survivor');
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [1; 0.8; 0.533333333333333; 0], 1e-12);
asserts.isequal(size(X), [4 1]);
asserts.isapprox(X, [1; 1; 2; 3], 1e-12);
asserts.isequal(size(FLO), [4 1]);
asserts.isapprox(FLO, [NaN; 0.449390983769367; 0.0467660878709483; NaN], 1e-12);
asserts.isequal(size(FUP), [4 1]);
asserts.isapprox(FUP, [NaN; 1; 1; NaN], 1e-12);
[F, X, FLO, FUP] = ecdf([1 2 3]', 'Censoring', [0 0 0]');
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.333333333333333; 0.666666666666667; 1], 1e-12);
asserts.isequal(size(X), [4 1]);
asserts.isapprox(X, [1; 1; 2; 3], 1e-12);
asserts.isequal(size(FLO), [4 1]);
asserts.isapprox(FLO, [NaN; 0; 0.133232035960521; NaN], 1e-12);
asserts.isequal(size(FUP), [4 1]);
asserts.isapprox(FUP, [NaN; 0.866767964039479; 1; NaN], 1e-12);
%=============================================================================
% frequencies, missing values and infinite values
[F, X, FLO, FUP] = ecdf(y, 'Frequency', 1:11);
asserts.isequal(size(F), [8 1]);
ref = [0; 0.0909090909090909; 0.196969696969697; 0.363636363636364; 0.409090909090909; 0.787878787878788; ...
  0.909090909090909; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 1]);
asserts.isapprox(X, [1; 1; 2; 3; 4; 5; 6; 9], 1e-12);
asserts.isequal(size(FLO), [8 1]);
ref = [NaN; 0.0215531867018617; 0.101020399624849; 0.247581738327733; 0.29047406274699; 0.689251321363553; ...
  0.83973500488368; NaN];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [8 1]);
ref = [NaN; 0.16026499511632; 0.292918994314545; 0.479690988944994; 0.527707755434828; 0.886506254394022; ...
  0.978446813298138; NaN];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf([1 NaN 2 4 2]);
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.25; 0.75; 1], 1e-12);
asserts.isequal(size(X), [4 1]);
asserts.isapprox(X, [1; 1; 2; 4], 1e-12);
asserts.isequal(size(FLO), [4 1]);
asserts.isapprox(FLO, [NaN; 0; 0.325655349721436; NaN], 1e-12);
asserts.isequal(size(FUP), [4 1]);
asserts.isapprox(FUP, [NaN; 0.674344650278564; 1; NaN], 1e-12);
[F, X, FLO, FUP] = ecdf([1 2 Inf 3]);
asserts.isequal(size(F), [5 1]);
asserts.isapprox(F, [0; 0.25; 0.5; 0.75; 1], 1e-12);
asserts.isequal(size(X), [5 1]);
asserts.isapprox(X, [1; 1; 2; 3; Inf], 1e-12);
asserts.isequal(size(FLO), [5 1]);
asserts.isapprox(FLO, [NaN; 0; 0.0100090038649864; 0.325655349721436; NaN], 1e-12);
asserts.isequal(size(FUP), [5 1]);
asserts.isapprox(FUP, [NaN; 0.674344650278564; 0.989990996135014; 1; NaN], 1e-12);
[F, X, FLO, FUP] = ecdf(y, 'Frequency', [0 1 1 1 1 1 1 1 1 1 2]);
asserts.isequal(size(F), [8 1]);
ref = [0; 0.181818181818182; 0.272727272727273; 0.363636363636364; 0.454545454545455; 0.818181818181818; ...
  0.909090909090909; 1];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 1]);
asserts.isapprox(X, [1; 1; 2; 3; 4; 5; 6; 9], 1e-12);
asserts.isequal(size(FLO), [8 1]);
ref = [NaN; 0; 0.00954012095691376; 0.0793617493403284; 0.160293273463916; 0.590255058799017; ...
  0.739204333133848; NaN];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [8 1]);
ref = [NaN; 0.409744941200983; 0.535914424497632; 0.647910977932399; 0.748797635626993; 1; 1; NaN];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf(y, 'Frequency', [1 NaN 1 1 1 1 1 1 1 1 1]);
asserts.isequal(size(F), [8 1]);
asserts.isapprox(F, [0; 0.1; 0.2; 0.4; 0.5; 0.8; 0.9; 1], 1e-12);
asserts.isequal(size(X), [8 1]);
asserts.isapprox(X, [1; 1; 2; 3; 4; 5; 6; 9], 1e-12);
asserts.isequal(size(FLO), [8 1]);
ref = [NaN; 0; 0; 0.0963636851484016; 0.190102483847719; 0.552081987078175; 0.714061490308632; NaN];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [8 1]);
ref = [NaN; 0.285938509691368; 0.447918012921825; 0.703636314851598; 0.809897516152281; 1; 1; NaN];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf([1 2 2 3 4 5 6], 'Censoring', [1 0 1 0 0 1 0], 'Frequency', [1 2 1 3 1 1 2]);
asserts.isequal(size(F), [5 1]);
asserts.isapprox(F, [0; 0.2; 0.542857142857143; 0.657142857142857; 1], 1e-12);
asserts.isequal(size(X), [5 1]);
asserts.isapprox(X, [1; 2; 3; 4; 6], 1e-12);
asserts.isequal(size(FLO), [5 1]);
asserts.isapprox(FLO, [NaN; 0; 0.217154055197799; 0.345210133616795; NaN], 1e-12);
asserts.isequal(size(FUP), [5 1]);
ref = [NaN; 0.447918012921825; 0.868560230516487; 0.969075580668919; NaN];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf([1 2 2 3 4 5 6], 'Censoring', [1 0 1 0 0 1 0], 'Frequency', [1 2 1 3 1 1 2], ...
  'Function', 'cumulative hazard');
asserts.isequal(size(F), [5 1]);
ref = [0; 0.2; 0.628571428571429; 0.878571428571429; 1.87857142857143];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [5 1]);
asserts.isapprox(X, [1; 2; 3; 4; 6], 1e-12);
asserts.isequal(size(FLO), [5 1]);
ref = [NaN; 0; 0.0699834473339956; 0.135529229853016; 0.306044443294751];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [5 1]);
ref = [NaN; 0.477180764869936; 1.18715940980886; 1.62161362728984; 3.45109841384811];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf(y, 'Function', 'cumulative hazard', 'Frequency', 1:11);
asserts.isequal(size(F), [8 1]);
ref = [0; 0.0909090909090909; 0.207575757575758; 0.415122927387078; 0.48655149881565; 1.12757713984129; ...
  1.69900571126986; 2.69900571126986];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [8 1]);
asserts.isapprox(X, [1; 1; 2; 3; 4; 5; 6; 9], 1e-12);
asserts.isequal(size(FLO), [8 1]);
ref = [NaN; 0.0181680049037074; 0.0946121844395319; 0.248378028139241; 0.301249165701238; ...
  0.815363585598769; 1.19475226206788; 1.75321785037586];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [8 1]);
ref = [NaN; 0.163650176914474; 0.320539330711983; 0.581867826634915; 0.671853831930061; 1.43979069408381; ...
  2.20325916047185; 3.64479357216387];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf([1 2 3], 'Frequency', single([1 2 1]));
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.25; 0.75; 1], 1e-12);
asserts.isequal(size(X), [4 1]);
asserts.isapprox(X, [1; 1; 2; 3], 1e-12);
asserts.isequal(size(FLO), [4 1]);
asserts.isapprox(FLO, [NaN; 0; 0.325655349721436; NaN], 1e-12);
asserts.isequal(size(FUP), [4 1]);
asserts.isapprox(FUP, [NaN; 0.674344650278564; 1; NaN], 1e-12);
[F, X, FLO, FUP] = ecdf([1 2 3], 'Frequency', [1 2.5 1]);
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.222222222222222; 0.777777777777778; 1], 1e-12);
asserts.isequal(size(X), [4 1]);
asserts.isapprox(X, [1; 1; 2; 3], 1e-12);
asserts.isequal(size(FLO), [4 1]);
asserts.isapprox(FLO, [NaN; 0; 0.393660942093613; NaN], 1e-12);
asserts.isequal(size(FUP), [4 1]);
asserts.isapprox(FUP, [NaN; 0.606339057906387; 1; NaN], 1e-12);
[F, X, FLO, FUP] = ecdf([1 2 Inf], 'Function', 'cumulative hazard');
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.333333333333333; 0.833333333333333; 1.83333333333333], 1e-12);
asserts.isequal(size(X), [4 1]);
asserts.isapprox(X, [1; 1; 2; Inf], 1e-12);
asserts.isequal(size(FLO), [4 1]);
asserts.isapprox(FLO, [NaN; 0; 0; 0], 1e-12);
asserts.isequal(size(FUP), [4 1]);
asserts.isapprox(FUP, [NaN; 0.986654661513351; 2.01112510738698; 4.1199579819634], 1e-12);
[F, X, FLO, FUP] = ecdf([-Inf 2 3]);
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.333333333333333; 0.666666666666667; 1], 1e-12);
asserts.isequal(size(X), [4 1]);
asserts.isapprox(X, [-Inf; -Inf; 2; 3], 1e-12);
asserts.isequal(size(FLO), [4 1]);
asserts.isapprox(FLO, [NaN; 0; 0.133232035960521; NaN], 1e-12);
asserts.isequal(size(FUP), [4 1]);
asserts.isapprox(FUP, [NaN; 0.866767964039479; 1; NaN], 1e-12);
%=============================================================================
% left censoring: Kaplan-Meier estimate on reversed time
[F, X, FLO, FUP] = ecdf(y, 'Censoring', [0 0 -1 0 0 0 0 0 0 0 0]);
asserts.isequal(size(F), [6 1]);
ref = [0; 0.218181818181818; 0.327272727272727; 0.545454545454546; 0.818181818181818; 0.909090909090909];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [6 1]);
asserts.isapprox(X, [1; 2; 3; 5; 6; 9], 1e-12);
asserts.isequal(size(FLO), [6 1]);
ref = [NaN; 0; 0.0339636645822155; 0.251202364373007; 0.590255058799017; 0.739204333133848];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [6 1]);
ref = [NaN; 0.480314107383546; 0.620581789963239; 0.839706726536084; 1; 1];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf(y, 'Censoring', [0 0 -1 0 0 0 0 0 0 0 0], 'Function', 'survivor');
asserts.isequal(size(F), [6 1]);
ref = [1; 0.781818181818182; 0.672727272727273; 0.454545454545454; 0.181818181818182; 0.0909090909090909];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [6 1]);
asserts.isapprox(X, [1; 2; 3; 5; 6; 9], 1e-12);
asserts.isequal(size(FLO), [6 1]);
ref = [NaN; 0.519685892616454; 0.379418210036761; 0.160293273463916; 0; 0];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [6 1]);
ref = [NaN; 1; 0.966036335417784; 0.748797635626993; 0.409744941200983; 0.260795666866152];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf(y, 'Censoring', [0 0 -1 0 0 0 0 0 0 0 0], 'Function', 'cumulative hazard');
asserts.isequal(size(F), [6 1]);
ref = [0; 0.246133069538909; 0.396415272588247; 0.78845736036427; 1.70474809223842; 2.39789527279837];
asserts.isapprox(F, ref, 1e-12);
asserts.isequal(size(X), [6 1]);
asserts.isapprox(X, [1; 2; 3; 5; 6; 9], 1e-12);
asserts.isequal(size(FLO), [6 1]);
ref = [NaN; 0; 0.103106209897735; 0.494205179282732; 1.47682133285562; 2.22800869684131];
asserts.isapprox(FLO, ref, 1e-12);
asserts.isequal(size(FUP), [6 1]);
ref = [NaN; 0.508265358740636; 0.689724335278758; 1.08270954144581; 1.93267485162123; 2.56778184875543];
asserts.isapprox(FUP, ref, 1e-12);
[F, X, FLO, FUP] = ecdf([1 2 3 4], 'Censoring', [0 -1 0 -1]);
asserts.isequal(size(F), [2 1]);
asserts.isapprox(F, [0; 0.666666666666667], 1e-12);
asserts.isequal(size(X), [2 1]);
asserts.isapprox(X, [1; 3], 1e-12);
asserts.isequal(size(FLO), [2 1]);
asserts.isapprox(FLO, [NaN; 0.133232035960521], 1e-12);
asserts.isequal(size(FUP), [2 1]);
asserts.isapprox(FUP, [NaN; 1], 1e-12);
%=============================================================================
% single data give single results
[F, X, FLO, FUP] = ecdf(single(y));
asserts.isequal(class(F), 'single');
asserts.isequal(size(F), [8 1]);
ref = [0; 0.181818187236786; 0.272727251052856; 0.454545438289642; 0.545454502105713; 0.818181812763214; ...
  0.909090936183929; 1];
asserts.isapprox(F, ref, 1e-6);
asserts.isequal(class(X), 'single');
asserts.isequal(size(X), [8 1]);
asserts.isapprox(X, [1; 1; 2; 3; 4; 5; 6; 9], 1e-6);
asserts.isequal(class(FLO), 'single');
asserts.isequal(size(FLO), [8 1]);
ref = [NaN; 0; 0.00954008102416992; 0.160293221473694; 0.251202315092087; 0.59025502204895; ...
  0.739204347133636; NaN];
asserts.isapprox(FLO, ref, 1e-6);
asserts.isequal(class(FUP), 'single');
asserts.isequal(size(FUP), [8 1]);
ref = [NaN; 0.40974497795105; 0.535914421081543; 0.748797655105591; 0.839706659317017; 1; 1; NaN];
asserts.isapprox(FUP, ref, 1e-6);
[F, X, FLO, FUP] = ecdf(single([1 2 3]), 'Censoring', [0 1 0]);
asserts.isequal(class(F), 'single');
asserts.isequal(size(F), [3 1]);
asserts.isapprox(F, [0; 0.333333373069763; 1], 1e-6);
asserts.isequal(class(X), 'single');
asserts.isequal(size(X), [3 1]);
asserts.isapprox(X, [1; 1; 3], 1e-6);
asserts.isequal(class(FLO), 'single');
asserts.isequal(size(FLO), [3 1]);
asserts.isapprox(FLO, [NaN; 0; NaN], 1e-6);
asserts.isequal(class(FUP), 'single');
asserts.isequal(size(FUP), [3 1]);
asserts.isapprox(FUP, [NaN; 0.866767942905426; NaN], 1e-6);
[F, X, FLO, FUP] = ecdf(single([1 2 3]), 'Frequency', [1 2 1]);
asserts.isequal(class(F), 'single');
asserts.isequal(size(F), [4 1]);
asserts.isapprox(F, [0; 0.25; 0.75; 1], 1e-6);
asserts.isequal(class(X), 'single');
asserts.isequal(size(X), [4 1]);
asserts.isapprox(X, [1; 1; 2; 3], 1e-6);
asserts.isequal(class(FLO), 'single');
asserts.isequal(size(FLO), [4 1]);
asserts.isapprox(FLO, [NaN; 0; 0.325655400753021; NaN], 1e-6);
asserts.isequal(class(FUP), 'single');
asserts.isequal(size(FUP), [4 1]);
asserts.isapprox(FUP, [NaN; 0.674344658851624; 1; NaN], 1e-6);
%=============================================================================
% left and right censoring together: maximum likelihood estimate on cells ending at the observed values
[F, X, FLO, FUP] = ecdf(y, 'Censoring', [1 0 -1 0 0 0 0 0 0 0 0]);
asserts.isequal(size(F), [8 1]);
ref = [0; 0.227272714900845; 0.340909075403592; 0.454545435906339; 0.454545458273277; 0.781818183309311; ...
  0.890909091654655; 1];
asserts.isapprox(F, ref, 1e-12, 1e-6);
asserts.isequal(size(X), [8 1]);
asserts.isapprox(X, [1; 1; 2; 3; 4; 5; 6; 9], 1e-12);
[F, X, FLO, FUP] = ecdf(y, 'Censoring', [0 0 -1 0 0 1 0 0 0 0 0]);
asserts.isequal(size(F), [7 1]);
ref = [0; 0.21818181457349; 0.327272724867175; 0.545454542447605; 0.545454545454545; 0.818181818181818; ...
  0.909090909090909];
asserts.isapprox(F, ref, 1e-12, 1e-6);
asserts.isequal(size(X), [7 1]);
asserts.isapprox(X, [1; 1; 2; 3; 4; 5; 6], 1e-12);
[F, X, FLO, FUP] = ecdf([1 2 3 4 5], 'Censoring', [-1 0 1 0 0]);
asserts.isequal(size(F), [5 1]);
asserts.isapprox(F, [0; 0.2; 0.4; 0.7; 1], 1e-12, 1e-6);
asserts.isequal(size(X), [5 1]);
asserts.isapprox(X, [1; 1; 2; 4; 5], 1e-12);
[F, X, FLO, FUP] = ecdf([1 2 3 4 5], 'Censoring', [0 -1 0 1 0]);
asserts.isequal(size(F), [5 1]);
asserts.isapprox(F, [0; 0.399999904632568; 0.4; 0.6; 1], 1e-12, 1e-6);
asserts.isequal(size(X), [5 1]);
asserts.isapprox(X, [1; 1; 2; 3; 5], 1e-12);
%=============================================================================
% all observations censored
[F, X, FLO, FUP] = ecdf([1 2 3], 'Censoring', [1 1 1]);
asserts.isequal(size(F), [0 1]);
asserts.isequal(size(X), [0 1]);
asserts.isequal(FLO, []);
asserts.isequal(FUP, []);
[F, X, FLO, FUP] = ecdf([1 2 3 4], 'Censoring', [-1 -1 -1 -1]);
asserts.isequal(size(F), [0 1]);
asserts.isequal(FLO, []);
%=============================================================================
% errors
asserts.checkerror('ecdf()', _('Not enough input arguments.'));
msg = _('Y must be of class double or single.');
asserts.checkerror('ecdf(int32([1 2]))', msg);
asserts.checkerror('ecdf(true(1, 3))', msg);
asserts.checkerror('ecdf({1})', msg);
msg = _('Y must be a real numeric vector or two-column matrix.');
asserts.checkerror('ecdf([])', msg);
asserts.checkerror('ecdf(magic(3))', msg);
asserts.checkerror('ecdf(ones(2, 2, 2))', msg);
asserts.checkerror('ecdf([NaN NaN])', _('Y must contain at least one value that is not NaN.'));
msg = sprintf(_('%s must match Y.'), 'Censoring and frequency');
asserts.checkerror('ecdf([1 2], ''Censoring'', [0 1 0])', msg);
asserts.checkerror('ecdf([1 2], ''Frequency'', [1 2 3])', msg);
asserts.checkerror('ecdf([1 2], ''Censoring'', [0 2])', _('Censoring values must be -1, 0, or 1.'));
asserts.checkerror('ecdf([1 2 3], ''Frequency'', [1 -1 1])', _('Frequency must contain nonnegative values.'));
msg = sprintf(_('Unsupported %s.'), 'function type');
asserts.checkerror('ecdf([1 2], ''Function'', ''bad'')', msg);
asserts.checkerror('ecdf([1 2], ''Function'', ''survival'')', msg);
asserts.checkerror('ecdf([1 2], ''Function'', ''hazard'')', msg);
asserts.checkerror('ecdf([1 2], ''Bounds'', ''bad'')', _('Bounds must be ''on'' or ''off''.'));
msg = _('Alpha must be a scalar between 0 and 1.');
asserts.checkerror('ecdf([1 2], ''Alpha'', 2)', msg);
asserts.checkerror('ecdf([1 2], ''Alpha'', [0.1 0.2])', msg);
asserts.checkerror('ecdf([1 2], ''bad'', 1)', _('Unknown option.'));
asserts.checkerror('ecdf([1 2], ''F'', 1)', _('Ambiguous name-value argument name.'));
asserts.checkerror('ecdf([1 2], ''Function'')', _('Name-value argument must be followed by a value.'));
%=============================================================================
