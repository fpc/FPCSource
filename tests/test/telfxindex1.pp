{ %target=linux }
{ %cpu=i386,x86_64 }
{ %opt=-Aelf }

{ the internal ELF object writer: an object of more than 65,535 sections
  (16 x 16 nested records each declaring 256 class vars, where each static
  variable gets its own .bss section) needs the extended section numbering of
  the ELF specification: the section count and the index of .shstrtab in the
  null section header, and a symbol's section index in .symtab_shndx }

program telfxindex1;

{$mode objfpc}
{$modeswitch advancedrecords}
{$macro on}

{ repeat16X: the text of repX sixteen times, with idX as X0 ... X15 }
{$define repeat16A :=
  {$define idA := A0} repA {$define idA := A1} repA {$define idA := A2} repA {$define idA := A3} repA
  {$define idA := A4} repA {$define idA := A5} repA {$define idA := A6} repA {$define idA := A7} repA
  {$define idA := A8} repA {$define idA := A9} repA {$define idA := A10} repA {$define idA := A11} repA
  {$define idA := A12} repA {$define idA := A13} repA {$define idA := A14} repA {$define idA := A15} repA
{$undef idA} {$undef repA}}

{$define repeat16B :=
  {$define idB := B0} repB {$define idB := B1} repB {$define idB := B2} repB {$define idB := B3} repB
  {$define idB := B4} repB {$define idB := B5} repB {$define idB := B6} repB {$define idB := B7} repB
  {$define idB := B8} repB {$define idB := B9} repB {$define idB := B10} repB {$define idB := B11} repB
  {$define idB := B12} repB {$define idB := B13} repB {$define idB := B14} repB {$define idB := B15} repB
{$undef idB} {$undef repB}}

{$define vars256 :=
  v0,v1,v2,v3,v4,v5,v6,v7,v8,v9,v10,v11,v12,v13,v14,v15,
  v16,v17,v18,v19,v20,v21,v22,v23,v24,v25,v26,v27,v28,v29,v30,v31,
  v32,v33,v34,v35,v36,v37,v38,v39,v40,v41,v42,v43,v44,v45,v46,v47,
  v48,v49,v50,v51,v52,v53,v54,v55,v56,v57,v58,v59,v60,v61,v62,v63,
  v64,v65,v66,v67,v68,v69,v70,v71,v72,v73,v74,v75,v76,v77,v78,v79,
  v80,v81,v82,v83,v84,v85,v86,v87,v88,v89,v90,v91,v92,v93,v94,v95,
  v96,v97,v98,v99,v100,v101,v102,v103,v104,v105,v106,v107,v108,v109,v110,v111,
  v112,v113,v114,v115,v116,v117,v118,v119,v120,v121,v122,v123,v124,v125,v126,v127,
  v128,v129,v130,v131,v132,v133,v134,v135,v136,v137,v138,v139,v140,v141,v142,v143,
  v144,v145,v146,v147,v148,v149,v150,v151,v152,v153,v154,v155,v156,v157,v158,v159,
  v160,v161,v162,v163,v164,v165,v166,v167,v168,v169,v170,v171,v172,v173,v174,v175,
  v176,v177,v178,v179,v180,v181,v182,v183,v184,v185,v186,v187,v188,v189,v190,v191,
  v192,v193,v194,v195,v196,v197,v198,v199,v200,v201,v202,v203,v204,v205,v206,v207,
  v208,v209,v210,v211,v212,v213,v214,v215,v216,v217,v218,v219,v220,v221,v222,v223,
  v224,v225,v226,v227,v228,v229,v230,v231,v232,v233,v234,v235,v236,v237,v238,v239,
  v240,v241,v242,v243,v244,v245,v246,v247,v248,v249,v250,v251,v252,v253,v254,v255}

type
  { 3-byte non-regable type so -O2+ regvar allocation does not assign 65,536
    virtual registers for the program's static variables }
  TNonReg = array[0..2] of byte;

{$define repA :=
  idA = record
    type
    {$define repB :=
      idB = record
        class var vars256: TNonReg;
      end;} repeat16B
  end;} repeat16A

const
  { typed const in .data with section index > 65,535 and a relocation to a
    symbol whose section index is also > SHN_LORESERVE }
  p: ^TNonReg = @A15.B15.v255;

procedure check(var a, b: TNonReg);
begin
  if (a[0] <> 1) or (b[0] <> 42) or (p^[0] <> 42) then
    halt(1);
end;

begin
  A0.B0.v0[0] := 1;
  A15.B15.v255[0] := 42;
  check(A0.B0.v0, A15.B15.v255);
  writeln('ok');
end.
