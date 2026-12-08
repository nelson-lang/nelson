%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ENGLISH IMPOSED-->
% <--SEQUENTIAL TEST REQUIRED-->
%=============================================================================
% Variants and model references:
%  - 'AllVariants' imports every variant .ssd of a package as the choices of
%    one Variant Subsystem, and NFlow.ssp.export writes them back as variants;
%  - 'ModelReferences' imports a component package as its own model run by a
%    Model Reference block, and NFlow.ssp.export writes it back as a package.
%=============================================================================
NS = ['xmlns:ssd="http://ssp-standard.org/SSP1/SystemStructureDescription" ', ...
  'xmlns:ssc="http://ssp-standard.org/SSP1/SystemStructureCommon" ', ...
  'xmlns:ssv="http://ssp-standard.org/SSP1/SystemStructureParameterValues"'];
function text = gainSsd(NS, name, factor)
  % Parameter p = 1 drives the output y through a linear transformation.
  text = ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
    '<ssd:SystemStructureDescription version="1.0" name="', name, '" ', NS, '>', newline, ...
    '<ssd:System name="', name, '">', ...
    '<ssd:Connectors><ssd:Connector name="p" kind="parameter"><ssc:Real/></ssd:Connector>', ...
    '<ssd:Connector name="y" kind="output"><ssc:Real/></ssd:Connector></ssd:Connectors>', ...
    '<ssd:ParameterBindings><ssd:ParameterBinding><ssd:ParameterValues>', ...
    '<ssv:ParameterSet version="1.0" name="ps"><ssv:Parameters>', ...
    '<ssv:Parameter name="p"><ssv:Real value="1"/></ssv:Parameter>', ...
    '</ssv:Parameters></ssv:ParameterSet></ssd:ParameterValues></ssd:ParameterBinding></ssd:ParameterBindings>', ...
    '<ssd:Connections><ssd:Connection startConnector="p" endConnector="y">', ...
    '<ssc:LinearTransformation factor="', num2str(factor), '" offset="0"/></ssd:Connection></ssd:Connections>', ...
    '</ssd:System>', newline, ...
    '<ssd:DefaultExperiment startTime="0" stopTime="0.1"/>', newline, ...
    '</ssd:SystemStructureDescription>', newline];
end
function writeText(file, text)
  fid = fopen(file, 'wt');
  fwrite(fid, text);
  fclose(fid);
end
function t = blockTypes(m)
  b = m.blocks;
  if ~iscell(b)
    b = num2cell(b);
  end
  t = cellfun(@(x) x.type, b, 'UniformOutput', false);
end
function v = lastValue(out, name)
  s = out.logsout(find(strcmp({out.logsout.name}, name), 1));
  v = s.values(end);
end
%=============================================================================
work = [tempname(), '_sspvariants'];
stage = [work, '/stage'];
mkdir(stage);
writeText([stage, '/SystemStructure.ssd'], gainSsd(NS, 'main', 2));
writeText([stage, '/Alt.ssd'], gainSsd(NS, 'main', 3));
sspFile = [work, '/gains.ssp'];
zip(sspFile, {[stage, '/SystemStructure.ssd'], [stage, '/Alt.ssd']}, [stage, '/']);
% Default import: the default variant only.
p0 = NFlow.ssp.import(sspFile, work, 'Name', 'gains_default');
assert_isapprox(lastValue(sim(p0), 'y'), 2, 1e-12);
% All variants: one Variant Subsystem, the default variant active.
[p1, report] = NFlow.ssp.import(sspFile, work, 'Name', 'gains_all', 'AllVariants', true);
assert_istrue(any(strcmp({report.code}, 'variants')));
m = jsondecode(fileread(p1));
types = blockTypes(m);
assert_isequal(sum(strcmp(types, 'variantSubsystem')), 1);
assert_isapprox(lastValue(sim(p1), 'y'), 2, 1e-12);
% Label mode selects another variant.
text = fileread(p1);
writeText(p1, strrep(text, '"LabelModeActiveChoice":"SystemStructure"', '"LabelModeActiveChoice":"Alt"'));
assert_isapprox(lastValue(sim(p1), 'y'), 3, 1e-12);
writeText(p1, text);
% Export: the choices are the variants of the package.
sspOut = [work, '/gains_out.ssp'];
NFlow.ssp.export(p1, sspOut);
s = NFlow.ssp.read(sspOut);
assert_istrue(all(ismember({'Alt.ssd', 'SystemStructure.ssd'}, s.variants)));
p2 = NFlow.ssp.import(sspOut, work, 'Name', 'gains_back', 'Variant', 'Alt.ssd');
assert_isapprox(lastValue(sim(p2), 'y'), 3, 1e-12);
p3 = NFlow.ssp.import(sspOut, work, 'Name', 'gains_back_all', 'AllVariants', true);
assert_isapprox(lastValue(sim(p3), 'y'), 2, 1e-12);
%=============================================================================
% Model reference: the parent drives a component package (y = 4 u).
child = ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
  '<ssd:SystemStructureDescription version="1.0" name="child" ', NS, '>', newline, ...
  '<ssd:System name="child">', ...
  '<ssd:Connectors><ssd:Connector name="u" kind="input"><ssc:Real/></ssd:Connector>', ...
  '<ssd:Connector name="y" kind="output"><ssc:Real/></ssd:Connector></ssd:Connectors>', ...
  '<ssd:Connections><ssd:Connection startConnector="u" endConnector="y">', ...
  '<ssc:LinearTransformation factor="4" offset="0"/></ssd:Connection></ssd:Connections>', ...
  '</ssd:System>', newline, '</ssd:SystemStructureDescription>', newline];
cstage = [work, '/cstage'];
mkdir(cstage);
writeText([cstage, '/SystemStructure.ssd'], child);
pstage = [work, '/pstage'];
mkdir([pstage, '/resources']);
zip([pstage, '/resources/child.ssp'], {[cstage, '/SystemStructure.ssd']}, [cstage, '/']);
parent = ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
  '<ssd:SystemStructureDescription version="1.0" name="parent" ', NS, '>', newline, ...
  '<ssd:System name="parent">', ...
  '<ssd:Connectors><ssd:Connector name="p" kind="parameter"><ssc:Real/></ssd:Connector>', ...
  '<ssd:Connector name="y" kind="output"><ssc:Real/></ssd:Connector></ssd:Connectors>', ...
  '<ssd:ParameterBindings><ssd:ParameterBinding><ssd:ParameterValues>', ...
  '<ssv:ParameterSet version="1.0" name="ps"><ssv:Parameters>', ...
  '<ssv:Parameter name="p"><ssv:Real value="1"/></ssv:Parameter>', ...
  '</ssv:Parameters></ssv:ParameterSet></ssd:ParameterValues></ssd:ParameterBinding></ssd:ParameterBindings>', ...
  '<ssd:Elements><ssd:Component name="C" source="resources/child.ssp" type="application/x-ssp-package">', ...
  '<ssd:Connectors><ssd:Connector name="u" kind="input"><ssc:Real/></ssd:Connector>', ...
  '<ssd:Connector name="y" kind="output"><ssc:Real/></ssd:Connector></ssd:Connectors>', ...
  '</ssd:Component></ssd:Elements>', ...
  '<ssd:Connections><ssd:Connection startConnector="p" endElement="C" endConnector="u"/>', ...
  '<ssd:Connection startElement="C" startConnector="y" endConnector="y"/></ssd:Connections>', ...
  '</ssd:System>', newline, ...
  '<ssd:DefaultExperiment startTime="0" stopTime="0.1"/>', newline, ...
  '</ssd:SystemStructureDescription>', newline];
writeText([pstage, '/SystemStructure.ssd'], parent);
psp = [work, '/parent.ssp'];
zip(psp, {[pstage, '/SystemStructure.ssd'], [pstage, '/resources']}, [pstage, '/']);
% Copied as a subsystem by default.
q0 = NFlow.ssp.import(psp, work, 'Name', 'parent_copy');
assert_isapprox(lastValue(sim(q0), 'y'), 4, 1e-12);
% Referenced: its own model and a Model Reference block.
[q1, report] = NFlow.ssp.import(psp, work, 'Name', 'parent_ref', 'ModelReferences', true);
assert_istrue(any(strcmp({report.code}, 'modelReference')));
assert_istrue(isfile([work, '/parent_ref_C.nflow']));
m = jsondecode(fileread(q1));
types = blockTypes(m);
assert_isequal(sum(strcmp(types, 'ModelReference')), 1);
assert_isapprox(lastValue(sim(q1), 'y'), 4, 1e-12);
% Export: the referenced model is a package component.
qOut = [work, '/parent_out.ssp'];
NFlow.ssp.export(q1, qOut);
unzip(qOut, [work, '/qout']);
ssdText = fileread([work, '/qout/SystemStructure.ssd']);
assert_istrue(contains(ssdText, 'type="application/x-ssp-package"'));
assert_istrue(isfile([work, '/qout/resources/parent_ref_C.ssp']));
q2 = NFlow.ssp.import(qOut, work, 'Name', 'parent_back', 'ModelReferences', true);
assert_isapprox(lastValue(sim(q2), 'y'), 4, 1e-12);
%=============================================================================
rmdir(work, 's');
%=============================================================================
