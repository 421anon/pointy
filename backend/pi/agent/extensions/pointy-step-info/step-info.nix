steps: ids:
let
  flatten =
    list:
    builtins.concatLists (map (value: if builtins.isList value then flatten value else [ value ]) list);
  isStep = value: builtins.isAttrs value && (value.meta.pointy.id or null) != null;
  describeStep =
    id:
    let
      key = toString id;
    in
    if !(builtins.hasAttr key steps) then
      {
        inherit id;
        exists = false;
      }
    else
      let
        step = steps.${key};
        pointyMeta = step.meta.pointy or { };
        argValues = flatten (builtins.attrValues (pointyMeta.args or { }));
        upstreamSteps = map (dep: dep.meta.pointy.id) (builtins.filter isStep argValues);
      in
      {
        inherit id;
        exists = true;
        type = pointyMeta.type or "";
        upstreamSteps = upstreamSteps;
        outputPath = step.outPath or null;
      };
in
map describeStep ids
