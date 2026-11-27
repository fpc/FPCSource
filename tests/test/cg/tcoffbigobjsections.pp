{ %CPU=x86_64 }
{ %TARGET=win64 }
{ %OPT=-Apecoff -Xi }

{ An object with more than 32767 sections is written as COFF BigObj, whose
  symbol records hold a 32-bit section number. Every class var below gets a
  section of its own with a global symbol at offset 0, so the class vars of
  the last specializations lie in sections above 65535. A section number cut
  to 16 bits makes the symbol in section 65536 undefined, and makes the others
  resolve to other sections, where class vars would share memory. }

program tcoffbigobjsections;

{$mode objfpc}

type
  TBase = class
    class procedure Fill; virtual; abstract;
    class function Check: boolean; virtual; abstract;
  end;
  TBaseClass = class of TBase;

  generic TVars<const N: longint> = class(TBase)
  public
    class var
      V00, V01, V02, V03, V04, V05, V06, V07, V08, V09,
      V10, V11, V12, V13, V14, V15, V16, V17, V18, V19,
      V20, V21, V22, V23, V24, V25, V26, V27, V28, V29,
      V30, V31, V32, V33, V34, V35, V36, V37, V38, V39,
      V40, V41, V42, V43, V44, V45, V46, V47, V48, V49,
      V50, V51, V52, V53, V54, V55, V56, V57, V58, V59,
      V60, V61, V62, V63, V64, V65, V66, V67, V68, V69,
      V70, V71, V72, V73, V74, V75, V76, V77, V78, V79,
      V80, V81, V82, V83, V84, V85, V86, V87, V88, V89,
      V90, V91, V92, V93, V94, V95, V96, V97, V98, V99: longint;
    class procedure Fill; override;
    class function Check: boolean; override;
  end;


class procedure TVars.Fill;
begin
  V00:=N*100+0;
  V01:=N*100+1;
  V02:=N*100+2;
  V03:=N*100+3;
  V04:=N*100+4;
  V05:=N*100+5;
  V06:=N*100+6;
  V07:=N*100+7;
  V08:=N*100+8;
  V09:=N*100+9;
  V10:=N*100+10;
  V11:=N*100+11;
  V12:=N*100+12;
  V13:=N*100+13;
  V14:=N*100+14;
  V15:=N*100+15;
  V16:=N*100+16;
  V17:=N*100+17;
  V18:=N*100+18;
  V19:=N*100+19;
  V20:=N*100+20;
  V21:=N*100+21;
  V22:=N*100+22;
  V23:=N*100+23;
  V24:=N*100+24;
  V25:=N*100+25;
  V26:=N*100+26;
  V27:=N*100+27;
  V28:=N*100+28;
  V29:=N*100+29;
  V30:=N*100+30;
  V31:=N*100+31;
  V32:=N*100+32;
  V33:=N*100+33;
  V34:=N*100+34;
  V35:=N*100+35;
  V36:=N*100+36;
  V37:=N*100+37;
  V38:=N*100+38;
  V39:=N*100+39;
  V40:=N*100+40;
  V41:=N*100+41;
  V42:=N*100+42;
  V43:=N*100+43;
  V44:=N*100+44;
  V45:=N*100+45;
  V46:=N*100+46;
  V47:=N*100+47;
  V48:=N*100+48;
  V49:=N*100+49;
  V50:=N*100+50;
  V51:=N*100+51;
  V52:=N*100+52;
  V53:=N*100+53;
  V54:=N*100+54;
  V55:=N*100+55;
  V56:=N*100+56;
  V57:=N*100+57;
  V58:=N*100+58;
  V59:=N*100+59;
  V60:=N*100+60;
  V61:=N*100+61;
  V62:=N*100+62;
  V63:=N*100+63;
  V64:=N*100+64;
  V65:=N*100+65;
  V66:=N*100+66;
  V67:=N*100+67;
  V68:=N*100+68;
  V69:=N*100+69;
  V70:=N*100+70;
  V71:=N*100+71;
  V72:=N*100+72;
  V73:=N*100+73;
  V74:=N*100+74;
  V75:=N*100+75;
  V76:=N*100+76;
  V77:=N*100+77;
  V78:=N*100+78;
  V79:=N*100+79;
  V80:=N*100+80;
  V81:=N*100+81;
  V82:=N*100+82;
  V83:=N*100+83;
  V84:=N*100+84;
  V85:=N*100+85;
  V86:=N*100+86;
  V87:=N*100+87;
  V88:=N*100+88;
  V89:=N*100+89;
  V90:=N*100+90;
  V91:=N*100+91;
  V92:=N*100+92;
  V93:=N*100+93;
  V94:=N*100+94;
  V95:=N*100+95;
  V96:=N*100+96;
  V97:=N*100+97;
  V98:=N*100+98;
  V99:=N*100+99;
end;


class function TVars.Check: boolean;
begin
  result:=false;
  if V00<>N*100+0 then exit;
  if V01<>N*100+1 then exit;
  if V02<>N*100+2 then exit;
  if V03<>N*100+3 then exit;
  if V04<>N*100+4 then exit;
  if V05<>N*100+5 then exit;
  if V06<>N*100+6 then exit;
  if V07<>N*100+7 then exit;
  if V08<>N*100+8 then exit;
  if V09<>N*100+9 then exit;
  if V10<>N*100+10 then exit;
  if V11<>N*100+11 then exit;
  if V12<>N*100+12 then exit;
  if V13<>N*100+13 then exit;
  if V14<>N*100+14 then exit;
  if V15<>N*100+15 then exit;
  if V16<>N*100+16 then exit;
  if V17<>N*100+17 then exit;
  if V18<>N*100+18 then exit;
  if V19<>N*100+19 then exit;
  if V20<>N*100+20 then exit;
  if V21<>N*100+21 then exit;
  if V22<>N*100+22 then exit;
  if V23<>N*100+23 then exit;
  if V24<>N*100+24 then exit;
  if V25<>N*100+25 then exit;
  if V26<>N*100+26 then exit;
  if V27<>N*100+27 then exit;
  if V28<>N*100+28 then exit;
  if V29<>N*100+29 then exit;
  if V30<>N*100+30 then exit;
  if V31<>N*100+31 then exit;
  if V32<>N*100+32 then exit;
  if V33<>N*100+33 then exit;
  if V34<>N*100+34 then exit;
  if V35<>N*100+35 then exit;
  if V36<>N*100+36 then exit;
  if V37<>N*100+37 then exit;
  if V38<>N*100+38 then exit;
  if V39<>N*100+39 then exit;
  if V40<>N*100+40 then exit;
  if V41<>N*100+41 then exit;
  if V42<>N*100+42 then exit;
  if V43<>N*100+43 then exit;
  if V44<>N*100+44 then exit;
  if V45<>N*100+45 then exit;
  if V46<>N*100+46 then exit;
  if V47<>N*100+47 then exit;
  if V48<>N*100+48 then exit;
  if V49<>N*100+49 then exit;
  if V50<>N*100+50 then exit;
  if V51<>N*100+51 then exit;
  if V52<>N*100+52 then exit;
  if V53<>N*100+53 then exit;
  if V54<>N*100+54 then exit;
  if V55<>N*100+55 then exit;
  if V56<>N*100+56 then exit;
  if V57<>N*100+57 then exit;
  if V58<>N*100+58 then exit;
  if V59<>N*100+59 then exit;
  if V60<>N*100+60 then exit;
  if V61<>N*100+61 then exit;
  if V62<>N*100+62 then exit;
  if V63<>N*100+63 then exit;
  if V64<>N*100+64 then exit;
  if V65<>N*100+65 then exit;
  if V66<>N*100+66 then exit;
  if V67<>N*100+67 then exit;
  if V68<>N*100+68 then exit;
  if V69<>N*100+69 then exit;
  if V70<>N*100+70 then exit;
  if V71<>N*100+71 then exit;
  if V72<>N*100+72 then exit;
  if V73<>N*100+73 then exit;
  if V74<>N*100+74 then exit;
  if V75<>N*100+75 then exit;
  if V76<>N*100+76 then exit;
  if V77<>N*100+77 then exit;
  if V78<>N*100+78 then exit;
  if V79<>N*100+79 then exit;
  if V80<>N*100+80 then exit;
  if V81<>N*100+81 then exit;
  if V82<>N*100+82 then exit;
  if V83<>N*100+83 then exit;
  if V84<>N*100+84 then exit;
  if V85<>N*100+85 then exit;
  if V86<>N*100+86 then exit;
  if V87<>N*100+87 then exit;
  if V88<>N*100+88 then exit;
  if V89<>N*100+89 then exit;
  if V90<>N*100+90 then exit;
  if V91<>N*100+91 then exit;
  if V92<>N*100+92 then exit;
  if V93<>N*100+93 then exit;
  if V94<>N*100+94 then exit;
  if V95<>N*100+95 then exit;
  if V96<>N*100+96 then exit;
  if V97<>N*100+97 then exit;
  if V98<>N*100+98 then exit;
  if V99<>N*100+99 then exit;
  result:=true;
end;


{ Distinct constants: two specializations with the same argument are one. }
type
  T001 = specialize TVars<1>;
  T002 = specialize TVars<2>;
  T003 = specialize TVars<3>;
  T004 = specialize TVars<4>;
  T005 = specialize TVars<5>;
  T006 = specialize TVars<6>;
  T007 = specialize TVars<7>;
  T008 = specialize TVars<8>;
  T009 = specialize TVars<9>;
  T010 = specialize TVars<10>;
  T011 = specialize TVars<11>;
  T012 = specialize TVars<12>;
  T013 = specialize TVars<13>;
  T014 = specialize TVars<14>;
  T015 = specialize TVars<15>;
  T016 = specialize TVars<16>;
  T017 = specialize TVars<17>;
  T018 = specialize TVars<18>;
  T019 = specialize TVars<19>;
  T020 = specialize TVars<20>;
  T021 = specialize TVars<21>;
  T022 = specialize TVars<22>;
  T023 = specialize TVars<23>;
  T024 = specialize TVars<24>;
  T025 = specialize TVars<25>;
  T026 = specialize TVars<26>;
  T027 = specialize TVars<27>;
  T028 = specialize TVars<28>;
  T029 = specialize TVars<29>;
  T030 = specialize TVars<30>;
  T031 = specialize TVars<31>;
  T032 = specialize TVars<32>;
  T033 = specialize TVars<33>;
  T034 = specialize TVars<34>;
  T035 = specialize TVars<35>;
  T036 = specialize TVars<36>;
  T037 = specialize TVars<37>;
  T038 = specialize TVars<38>;
  T039 = specialize TVars<39>;
  T040 = specialize TVars<40>;
  T041 = specialize TVars<41>;
  T042 = specialize TVars<42>;
  T043 = specialize TVars<43>;
  T044 = specialize TVars<44>;
  T045 = specialize TVars<45>;
  T046 = specialize TVars<46>;
  T047 = specialize TVars<47>;
  T048 = specialize TVars<48>;
  T049 = specialize TVars<49>;
  T050 = specialize TVars<50>;
  T051 = specialize TVars<51>;
  T052 = specialize TVars<52>;
  T053 = specialize TVars<53>;
  T054 = specialize TVars<54>;
  T055 = specialize TVars<55>;
  T056 = specialize TVars<56>;
  T057 = specialize TVars<57>;
  T058 = specialize TVars<58>;
  T059 = specialize TVars<59>;
  T060 = specialize TVars<60>;
  T061 = specialize TVars<61>;
  T062 = specialize TVars<62>;
  T063 = specialize TVars<63>;
  T064 = specialize TVars<64>;
  T065 = specialize TVars<65>;
  T066 = specialize TVars<66>;
  T067 = specialize TVars<67>;
  T068 = specialize TVars<68>;
  T069 = specialize TVars<69>;
  T070 = specialize TVars<70>;
  T071 = specialize TVars<71>;
  T072 = specialize TVars<72>;
  T073 = specialize TVars<73>;
  T074 = specialize TVars<74>;
  T075 = specialize TVars<75>;
  T076 = specialize TVars<76>;
  T077 = specialize TVars<77>;
  T078 = specialize TVars<78>;
  T079 = specialize TVars<79>;
  T080 = specialize TVars<80>;
  T081 = specialize TVars<81>;
  T082 = specialize TVars<82>;
  T083 = specialize TVars<83>;
  T084 = specialize TVars<84>;
  T085 = specialize TVars<85>;
  T086 = specialize TVars<86>;
  T087 = specialize TVars<87>;
  T088 = specialize TVars<88>;
  T089 = specialize TVars<89>;
  T090 = specialize TVars<90>;
  T091 = specialize TVars<91>;
  T092 = specialize TVars<92>;
  T093 = specialize TVars<93>;
  T094 = specialize TVars<94>;
  T095 = specialize TVars<95>;
  T096 = specialize TVars<96>;
  T097 = specialize TVars<97>;
  T098 = specialize TVars<98>;
  T099 = specialize TVars<99>;
  T100 = specialize TVars<100>;
  T101 = specialize TVars<101>;
  T102 = specialize TVars<102>;
  T103 = specialize TVars<103>;
  T104 = specialize TVars<104>;
  T105 = specialize TVars<105>;
  T106 = specialize TVars<106>;
  T107 = specialize TVars<107>;
  T108 = specialize TVars<108>;
  T109 = specialize TVars<109>;
  T110 = specialize TVars<110>;
  T111 = specialize TVars<111>;
  T112 = specialize TVars<112>;
  T113 = specialize TVars<113>;
  T114 = specialize TVars<114>;
  T115 = specialize TVars<115>;
  T116 = specialize TVars<116>;
  T117 = specialize TVars<117>;
  T118 = specialize TVars<118>;
  T119 = specialize TVars<119>;
  T120 = specialize TVars<120>;
  T121 = specialize TVars<121>;
  T122 = specialize TVars<122>;
  T123 = specialize TVars<123>;
  T124 = specialize TVars<124>;
  T125 = specialize TVars<125>;
  T126 = specialize TVars<126>;
  T127 = specialize TVars<127>;
  T128 = specialize TVars<128>;
  T129 = specialize TVars<129>;
  T130 = specialize TVars<130>;
  T131 = specialize TVars<131>;
  T132 = specialize TVars<132>;
  T133 = specialize TVars<133>;
  T134 = specialize TVars<134>;
  T135 = specialize TVars<135>;
  T136 = specialize TVars<136>;
  T137 = specialize TVars<137>;
  T138 = specialize TVars<138>;
  T139 = specialize TVars<139>;
  T140 = specialize TVars<140>;
  T141 = specialize TVars<141>;
  T142 = specialize TVars<142>;
  T143 = specialize TVars<143>;
  T144 = specialize TVars<144>;
  T145 = specialize TVars<145>;
  T146 = specialize TVars<146>;
  T147 = specialize TVars<147>;
  T148 = specialize TVars<148>;
  T149 = specialize TVars<149>;
  T150 = specialize TVars<150>;
  T151 = specialize TVars<151>;
  T152 = specialize TVars<152>;
  T153 = specialize TVars<153>;
  T154 = specialize TVars<154>;
  T155 = specialize TVars<155>;
  T156 = specialize TVars<156>;
  T157 = specialize TVars<157>;
  T158 = specialize TVars<158>;
  T159 = specialize TVars<159>;
  T160 = specialize TVars<160>;
  T161 = specialize TVars<161>;
  T162 = specialize TVars<162>;
  T163 = specialize TVars<163>;
  T164 = specialize TVars<164>;
  T165 = specialize TVars<165>;
  T166 = specialize TVars<166>;
  T167 = specialize TVars<167>;
  T168 = specialize TVars<168>;
  T169 = specialize TVars<169>;
  T170 = specialize TVars<170>;
  T171 = specialize TVars<171>;
  T172 = specialize TVars<172>;
  T173 = specialize TVars<173>;
  T174 = specialize TVars<174>;
  T175 = specialize TVars<175>;
  T176 = specialize TVars<176>;
  T177 = specialize TVars<177>;
  T178 = specialize TVars<178>;
  T179 = specialize TVars<179>;
  T180 = specialize TVars<180>;
  T181 = specialize TVars<181>;
  T182 = specialize TVars<182>;
  T183 = specialize TVars<183>;
  T184 = specialize TVars<184>;
  T185 = specialize TVars<185>;
  T186 = specialize TVars<186>;
  T187 = specialize TVars<187>;
  T188 = specialize TVars<188>;
  T189 = specialize TVars<189>;
  T190 = specialize TVars<190>;
  T191 = specialize TVars<191>;
  T192 = specialize TVars<192>;
  T193 = specialize TVars<193>;
  T194 = specialize TVars<194>;
  T195 = specialize TVars<195>;
  T196 = specialize TVars<196>;
  T197 = specialize TVars<197>;
  T198 = specialize TVars<198>;
  T199 = specialize TVars<199>;
  T200 = specialize TVars<200>;
  T201 = specialize TVars<201>;
  T202 = specialize TVars<202>;
  T203 = specialize TVars<203>;
  T204 = specialize TVars<204>;
  T205 = specialize TVars<205>;
  T206 = specialize TVars<206>;
  T207 = specialize TVars<207>;
  T208 = specialize TVars<208>;
  T209 = specialize TVars<209>;
  T210 = specialize TVars<210>;
  T211 = specialize TVars<211>;
  T212 = specialize TVars<212>;
  T213 = specialize TVars<213>;
  T214 = specialize TVars<214>;
  T215 = specialize TVars<215>;
  T216 = specialize TVars<216>;
  T217 = specialize TVars<217>;
  T218 = specialize TVars<218>;
  T219 = specialize TVars<219>;
  T220 = specialize TVars<220>;
  T221 = specialize TVars<221>;
  T222 = specialize TVars<222>;
  T223 = specialize TVars<223>;
  T224 = specialize TVars<224>;
  T225 = specialize TVars<225>;
  T226 = specialize TVars<226>;
  T227 = specialize TVars<227>;
  T228 = specialize TVars<228>;
  T229 = specialize TVars<229>;
  T230 = specialize TVars<230>;
  T231 = specialize TVars<231>;
  T232 = specialize TVars<232>;
  T233 = specialize TVars<233>;
  T234 = specialize TVars<234>;
  T235 = specialize TVars<235>;
  T236 = specialize TVars<236>;
  T237 = specialize TVars<237>;
  T238 = specialize TVars<238>;
  T239 = specialize TVars<239>;
  T240 = specialize TVars<240>;
  T241 = specialize TVars<241>;
  T242 = specialize TVars<242>;
  T243 = specialize TVars<243>;
  T244 = specialize TVars<244>;
  T245 = specialize TVars<245>;
  T246 = specialize TVars<246>;
  T247 = specialize TVars<247>;
  T248 = specialize TVars<248>;
  T249 = specialize TVars<249>;
  T250 = specialize TVars<250>;
  T251 = specialize TVars<251>;
  T252 = specialize TVars<252>;
  T253 = specialize TVars<253>;
  T254 = specialize TVars<254>;
  T255 = specialize TVars<255>;
  T256 = specialize TVars<256>;
  T257 = specialize TVars<257>;
  T258 = specialize TVars<258>;
  T259 = specialize TVars<259>;
  T260 = specialize TVars<260>;
  T261 = specialize TVars<261>;
  T262 = specialize TVars<262>;
  T263 = specialize TVars<263>;
  T264 = specialize TVars<264>;
  T265 = specialize TVars<265>;
  T266 = specialize TVars<266>;
  T267 = specialize TVars<267>;
  T268 = specialize TVars<268>;
  T269 = specialize TVars<269>;
  T270 = specialize TVars<270>;
  T271 = specialize TVars<271>;
  T272 = specialize TVars<272>;
  T273 = specialize TVars<273>;
  T274 = specialize TVars<274>;
  T275 = specialize TVars<275>;
  T276 = specialize TVars<276>;
  T277 = specialize TVars<277>;
  T278 = specialize TVars<278>;
  T279 = specialize TVars<279>;
  T280 = specialize TVars<280>;
  T281 = specialize TVars<281>;
  T282 = specialize TVars<282>;
  T283 = specialize TVars<283>;
  T284 = specialize TVars<284>;
  T285 = specialize TVars<285>;
  T286 = specialize TVars<286>;
  T287 = specialize TVars<287>;
  T288 = specialize TVars<288>;
  T289 = specialize TVars<289>;
  T290 = specialize TVars<290>;
  T291 = specialize TVars<291>;
  T292 = specialize TVars<292>;
  T293 = specialize TVars<293>;
  T294 = specialize TVars<294>;
  T295 = specialize TVars<295>;
  T296 = specialize TVars<296>;
  T297 = specialize TVars<297>;
  T298 = specialize TVars<298>;
  T299 = specialize TVars<299>;
  T300 = specialize TVars<300>;
  T301 = specialize TVars<301>;
  T302 = specialize TVars<302>;
  T303 = specialize TVars<303>;
  T304 = specialize TVars<304>;
  T305 = specialize TVars<305>;
  T306 = specialize TVars<306>;
  T307 = specialize TVars<307>;
  T308 = specialize TVars<308>;
  T309 = specialize TVars<309>;
  T310 = specialize TVars<310>;
  T311 = specialize TVars<311>;
  T312 = specialize TVars<312>;
  T313 = specialize TVars<313>;
  T314 = specialize TVars<314>;
  T315 = specialize TVars<315>;
  T316 = specialize TVars<316>;
  T317 = specialize TVars<317>;
  T318 = specialize TVars<318>;
  T319 = specialize TVars<319>;
  T320 = specialize TVars<320>;
  T321 = specialize TVars<321>;
  T322 = specialize TVars<322>;
  T323 = specialize TVars<323>;
  T324 = specialize TVars<324>;
  T325 = specialize TVars<325>;
  T326 = specialize TVars<326>;
  T327 = specialize TVars<327>;
  T328 = specialize TVars<328>;
  T329 = specialize TVars<329>;
  T330 = specialize TVars<330>;
  T331 = specialize TVars<331>;
  T332 = specialize TVars<332>;
  T333 = specialize TVars<333>;
  T334 = specialize TVars<334>;
  T335 = specialize TVars<335>;
  T336 = specialize TVars<336>;
  T337 = specialize TVars<337>;
  T338 = specialize TVars<338>;
  T339 = specialize TVars<339>;
  T340 = specialize TVars<340>;
  T341 = specialize TVars<341>;
  T342 = specialize TVars<342>;
  T343 = specialize TVars<343>;
  T344 = specialize TVars<344>;
  T345 = specialize TVars<345>;
  T346 = specialize TVars<346>;
  T347 = specialize TVars<347>;
  T348 = specialize TVars<348>;
  T349 = specialize TVars<349>;
  T350 = specialize TVars<350>;
  T351 = specialize TVars<351>;
  T352 = specialize TVars<352>;
  T353 = specialize TVars<353>;
  T354 = specialize TVars<354>;
  T355 = specialize TVars<355>;
  T356 = specialize TVars<356>;
  T357 = specialize TVars<357>;
  T358 = specialize TVars<358>;
  T359 = specialize TVars<359>;
  T360 = specialize TVars<360>;
  T361 = specialize TVars<361>;
  T362 = specialize TVars<362>;
  T363 = specialize TVars<363>;
  T364 = specialize TVars<364>;
  T365 = specialize TVars<365>;
  T366 = specialize TVars<366>;
  T367 = specialize TVars<367>;
  T368 = specialize TVars<368>;
  T369 = specialize TVars<369>;
  T370 = specialize TVars<370>;
  T371 = specialize TVars<371>;
  T372 = specialize TVars<372>;
  T373 = specialize TVars<373>;
  T374 = specialize TVars<374>;
  T375 = specialize TVars<375>;
  T376 = specialize TVars<376>;
  T377 = specialize TVars<377>;
  T378 = specialize TVars<378>;
  T379 = specialize TVars<379>;
  T380 = specialize TVars<380>;
  T381 = specialize TVars<381>;
  T382 = specialize TVars<382>;
  T383 = specialize TVars<383>;
  T384 = specialize TVars<384>;
  T385 = specialize TVars<385>;
  T386 = specialize TVars<386>;
  T387 = specialize TVars<387>;
  T388 = specialize TVars<388>;
  T389 = specialize TVars<389>;
  T390 = specialize TVars<390>;
  T391 = specialize TVars<391>;
  T392 = specialize TVars<392>;
  T393 = specialize TVars<393>;
  T394 = specialize TVars<394>;
  T395 = specialize TVars<395>;
  T396 = specialize TVars<396>;
  T397 = specialize TVars<397>;
  T398 = specialize TVars<398>;
  T399 = specialize TVars<399>;
  T400 = specialize TVars<400>;
  T401 = specialize TVars<401>;
  T402 = specialize TVars<402>;
  T403 = specialize TVars<403>;
  T404 = specialize TVars<404>;
  T405 = specialize TVars<405>;
  T406 = specialize TVars<406>;
  T407 = specialize TVars<407>;
  T408 = specialize TVars<408>;
  T409 = specialize TVars<409>;
  T410 = specialize TVars<410>;
  T411 = specialize TVars<411>;
  T412 = specialize TVars<412>;
  T413 = specialize TVars<413>;
  T414 = specialize TVars<414>;
  T415 = specialize TVars<415>;
  T416 = specialize TVars<416>;
  T417 = specialize TVars<417>;
  T418 = specialize TVars<418>;
  T419 = specialize TVars<419>;
  T420 = specialize TVars<420>;
  T421 = specialize TVars<421>;
  T422 = specialize TVars<422>;
  T423 = specialize TVars<423>;
  T424 = specialize TVars<424>;
  T425 = specialize TVars<425>;
  T426 = specialize TVars<426>;
  T427 = specialize TVars<427>;
  T428 = specialize TVars<428>;
  T429 = specialize TVars<429>;
  T430 = specialize TVars<430>;
  T431 = specialize TVars<431>;
  T432 = specialize TVars<432>;
  T433 = specialize TVars<433>;
  T434 = specialize TVars<434>;
  T435 = specialize TVars<435>;
  T436 = specialize TVars<436>;
  T437 = specialize TVars<437>;
  T438 = specialize TVars<438>;
  T439 = specialize TVars<439>;
  T440 = specialize TVars<440>;
  T441 = specialize TVars<441>;
  T442 = specialize TVars<442>;
  T443 = specialize TVars<443>;
  T444 = specialize TVars<444>;
  T445 = specialize TVars<445>;
  T446 = specialize TVars<446>;
  T447 = specialize TVars<447>;
  T448 = specialize TVars<448>;
  T449 = specialize TVars<449>;
  T450 = specialize TVars<450>;
  T451 = specialize TVars<451>;
  T452 = specialize TVars<452>;
  T453 = specialize TVars<453>;
  T454 = specialize TVars<454>;
  T455 = specialize TVars<455>;
  T456 = specialize TVars<456>;
  T457 = specialize TVars<457>;
  T458 = specialize TVars<458>;
  T459 = specialize TVars<459>;
  T460 = specialize TVars<460>;
  T461 = specialize TVars<461>;
  T462 = specialize TVars<462>;
  T463 = specialize TVars<463>;
  T464 = specialize TVars<464>;
  T465 = specialize TVars<465>;
  T466 = specialize TVars<466>;
  T467 = specialize TVars<467>;
  T468 = specialize TVars<468>;
  T469 = specialize TVars<469>;
  T470 = specialize TVars<470>;
  T471 = specialize TVars<471>;
  T472 = specialize TVars<472>;
  T473 = specialize TVars<473>;
  T474 = specialize TVars<474>;
  T475 = specialize TVars<475>;
  T476 = specialize TVars<476>;
  T477 = specialize TVars<477>;
  T478 = specialize TVars<478>;
  T479 = specialize TVars<479>;
  T480 = specialize TVars<480>;
  T481 = specialize TVars<481>;
  T482 = specialize TVars<482>;
  T483 = specialize TVars<483>;
  T484 = specialize TVars<484>;
  T485 = specialize TVars<485>;
  T486 = specialize TVars<486>;
  T487 = specialize TVars<487>;
  T488 = specialize TVars<488>;
  T489 = specialize TVars<489>;
  T490 = specialize TVars<490>;
  T491 = specialize TVars<491>;
  T492 = specialize TVars<492>;
  T493 = specialize TVars<493>;
  T494 = specialize TVars<494>;
  T495 = specialize TVars<495>;
  T496 = specialize TVars<496>;
  T497 = specialize TVars<497>;
  T498 = specialize TVars<498>;
  T499 = specialize TVars<499>;
  T500 = specialize TVars<500>;
  T501 = specialize TVars<501>;
  T502 = specialize TVars<502>;
  T503 = specialize TVars<503>;
  T504 = specialize TVars<504>;
  T505 = specialize TVars<505>;
  T506 = specialize TVars<506>;
  T507 = specialize TVars<507>;
  T508 = specialize TVars<508>;
  T509 = specialize TVars<509>;
  T510 = specialize TVars<510>;
  T511 = specialize TVars<511>;
  T512 = specialize TVars<512>;
  T513 = specialize TVars<513>;
  T514 = specialize TVars<514>;
  T515 = specialize TVars<515>;
  T516 = specialize TVars<516>;
  T517 = specialize TVars<517>;
  T518 = specialize TVars<518>;
  T519 = specialize TVars<519>;
  T520 = specialize TVars<520>;
  T521 = specialize TVars<521>;
  T522 = specialize TVars<522>;
  T523 = specialize TVars<523>;
  T524 = specialize TVars<524>;
  T525 = specialize TVars<525>;
  T526 = specialize TVars<526>;
  T527 = specialize TVars<527>;
  T528 = specialize TVars<528>;
  T529 = specialize TVars<529>;
  T530 = specialize TVars<530>;
  T531 = specialize TVars<531>;
  T532 = specialize TVars<532>;
  T533 = specialize TVars<533>;
  T534 = specialize TVars<534>;
  T535 = specialize TVars<535>;
  T536 = specialize TVars<536>;
  T537 = specialize TVars<537>;
  T538 = specialize TVars<538>;
  T539 = specialize TVars<539>;
  T540 = specialize TVars<540>;
  T541 = specialize TVars<541>;
  T542 = specialize TVars<542>;
  T543 = specialize TVars<543>;
  T544 = specialize TVars<544>;
  T545 = specialize TVars<545>;
  T546 = specialize TVars<546>;
  T547 = specialize TVars<547>;
  T548 = specialize TVars<548>;
  T549 = specialize TVars<549>;
  T550 = specialize TVars<550>;
  T551 = specialize TVars<551>;
  T552 = specialize TVars<552>;
  T553 = specialize TVars<553>;
  T554 = specialize TVars<554>;
  T555 = specialize TVars<555>;
  T556 = specialize TVars<556>;
  T557 = specialize TVars<557>;
  T558 = specialize TVars<558>;
  T559 = specialize TVars<559>;
  T560 = specialize TVars<560>;
  T561 = specialize TVars<561>;
  T562 = specialize TVars<562>;
  T563 = specialize TVars<563>;
  T564 = specialize TVars<564>;
  T565 = specialize TVars<565>;
  T566 = specialize TVars<566>;
  T567 = specialize TVars<567>;
  T568 = specialize TVars<568>;
  T569 = specialize TVars<569>;
  T570 = specialize TVars<570>;
  T571 = specialize TVars<571>;
  T572 = specialize TVars<572>;
  T573 = specialize TVars<573>;
  T574 = specialize TVars<574>;
  T575 = specialize TVars<575>;
  T576 = specialize TVars<576>;
  T577 = specialize TVars<577>;
  T578 = specialize TVars<578>;
  T579 = specialize TVars<579>;
  T580 = specialize TVars<580>;
  T581 = specialize TVars<581>;
  T582 = specialize TVars<582>;
  T583 = specialize TVars<583>;
  T584 = specialize TVars<584>;
  T585 = specialize TVars<585>;
  T586 = specialize TVars<586>;
  T587 = specialize TVars<587>;
  T588 = specialize TVars<588>;
  T589 = specialize TVars<589>;
  T590 = specialize TVars<590>;
  T591 = specialize TVars<591>;
  T592 = specialize TVars<592>;
  T593 = specialize TVars<593>;
  T594 = specialize TVars<594>;
  T595 = specialize TVars<595>;
  T596 = specialize TVars<596>;
  T597 = specialize TVars<597>;
  T598 = specialize TVars<598>;
  T599 = specialize TVars<599>;
  T600 = specialize TVars<600>;
  T601 = specialize TVars<601>;
  T602 = specialize TVars<602>;
  T603 = specialize TVars<603>;
  T604 = specialize TVars<604>;
  T605 = specialize TVars<605>;
  T606 = specialize TVars<606>;
  T607 = specialize TVars<607>;
  T608 = specialize TVars<608>;
  T609 = specialize TVars<609>;
  T610 = specialize TVars<610>;
  T611 = specialize TVars<611>;
  T612 = specialize TVars<612>;
  T613 = specialize TVars<613>;
  T614 = specialize TVars<614>;
  T615 = specialize TVars<615>;
  T616 = specialize TVars<616>;
  T617 = specialize TVars<617>;
  T618 = specialize TVars<618>;
  T619 = specialize TVars<619>;
  T620 = specialize TVars<620>;
  T621 = specialize TVars<621>;
  T622 = specialize TVars<622>;
  T623 = specialize TVars<623>;
  T624 = specialize TVars<624>;
  T625 = specialize TVars<625>;
  T626 = specialize TVars<626>;
  T627 = specialize TVars<627>;
  T628 = specialize TVars<628>;
  T629 = specialize TVars<629>;
  T630 = specialize TVars<630>;
  T631 = specialize TVars<631>;
  T632 = specialize TVars<632>;
  T633 = specialize TVars<633>;
  T634 = specialize TVars<634>;
  T635 = specialize TVars<635>;
  T636 = specialize TVars<636>;
  T637 = specialize TVars<637>;
  T638 = specialize TVars<638>;
  T639 = specialize TVars<639>;
  T640 = specialize TVars<640>;
  T641 = specialize TVars<641>;
  T642 = specialize TVars<642>;
  T643 = specialize TVars<643>;
  T644 = specialize TVars<644>;
  T645 = specialize TVars<645>;
  T646 = specialize TVars<646>;
  T647 = specialize TVars<647>;
  T648 = specialize TVars<648>;
  T649 = specialize TVars<649>;
  T650 = specialize TVars<650>;
  T651 = specialize TVars<651>;
  T652 = specialize TVars<652>;
  T653 = specialize TVars<653>;
  T654 = specialize TVars<654>;
  T655 = specialize TVars<655>;
  T656 = specialize TVars<656>;
  T657 = specialize TVars<657>;
  T658 = specialize TVars<658>;
  T659 = specialize TVars<659>;
  T660 = specialize TVars<660>;
  T661 = specialize TVars<661>;
  T662 = specialize TVars<662>;
  T663 = specialize TVars<663>;
  T664 = specialize TVars<664>;
  T665 = specialize TVars<665>;
  T666 = specialize TVars<666>;
  T667 = specialize TVars<667>;
  T668 = specialize TVars<668>;
  T669 = specialize TVars<669>;
  T670 = specialize TVars<670>;
  T671 = specialize TVars<671>;
  T672 = specialize TVars<672>;
  T673 = specialize TVars<673>;
  T674 = specialize TVars<674>;
  T675 = specialize TVars<675>;
  T676 = specialize TVars<676>;
  T677 = specialize TVars<677>;
  T678 = specialize TVars<678>;
  T679 = specialize TVars<679>;
  T680 = specialize TVars<680>;
  T681 = specialize TVars<681>;
  T682 = specialize TVars<682>;
  T683 = specialize TVars<683>;
  T684 = specialize TVars<684>;
  T685 = specialize TVars<685>;
  T686 = specialize TVars<686>;
  T687 = specialize TVars<687>;
  T688 = specialize TVars<688>;
  T689 = specialize TVars<689>;
  T690 = specialize TVars<690>;
  T691 = specialize TVars<691>;
  T692 = specialize TVars<692>;
  T693 = specialize TVars<693>;
  T694 = specialize TVars<694>;
  T695 = specialize TVars<695>;
  T696 = specialize TVars<696>;
  T697 = specialize TVars<697>;
  T698 = specialize TVars<698>;
  T699 = specialize TVars<699>;
  T700 = specialize TVars<700>;

const
  Classes: array[1..700] of TBaseClass = (
    T001, T002, T003, T004, T005, T006, T007, T008, T009, T010,
    T011, T012, T013, T014, T015, T016, T017, T018, T019, T020,
    T021, T022, T023, T024, T025, T026, T027, T028, T029, T030,
    T031, T032, T033, T034, T035, T036, T037, T038, T039, T040,
    T041, T042, T043, T044, T045, T046, T047, T048, T049, T050,
    T051, T052, T053, T054, T055, T056, T057, T058, T059, T060,
    T061, T062, T063, T064, T065, T066, T067, T068, T069, T070,
    T071, T072, T073, T074, T075, T076, T077, T078, T079, T080,
    T081, T082, T083, T084, T085, T086, T087, T088, T089, T090,
    T091, T092, T093, T094, T095, T096, T097, T098, T099, T100,
    T101, T102, T103, T104, T105, T106, T107, T108, T109, T110,
    T111, T112, T113, T114, T115, T116, T117, T118, T119, T120,
    T121, T122, T123, T124, T125, T126, T127, T128, T129, T130,
    T131, T132, T133, T134, T135, T136, T137, T138, T139, T140,
    T141, T142, T143, T144, T145, T146, T147, T148, T149, T150,
    T151, T152, T153, T154, T155, T156, T157, T158, T159, T160,
    T161, T162, T163, T164, T165, T166, T167, T168, T169, T170,
    T171, T172, T173, T174, T175, T176, T177, T178, T179, T180,
    T181, T182, T183, T184, T185, T186, T187, T188, T189, T190,
    T191, T192, T193, T194, T195, T196, T197, T198, T199, T200,
    T201, T202, T203, T204, T205, T206, T207, T208, T209, T210,
    T211, T212, T213, T214, T215, T216, T217, T218, T219, T220,
    T221, T222, T223, T224, T225, T226, T227, T228, T229, T230,
    T231, T232, T233, T234, T235, T236, T237, T238, T239, T240,
    T241, T242, T243, T244, T245, T246, T247, T248, T249, T250,
    T251, T252, T253, T254, T255, T256, T257, T258, T259, T260,
    T261, T262, T263, T264, T265, T266, T267, T268, T269, T270,
    T271, T272, T273, T274, T275, T276, T277, T278, T279, T280,
    T281, T282, T283, T284, T285, T286, T287, T288, T289, T290,
    T291, T292, T293, T294, T295, T296, T297, T298, T299, T300,
    T301, T302, T303, T304, T305, T306, T307, T308, T309, T310,
    T311, T312, T313, T314, T315, T316, T317, T318, T319, T320,
    T321, T322, T323, T324, T325, T326, T327, T328, T329, T330,
    T331, T332, T333, T334, T335, T336, T337, T338, T339, T340,
    T341, T342, T343, T344, T345, T346, T347, T348, T349, T350,
    T351, T352, T353, T354, T355, T356, T357, T358, T359, T360,
    T361, T362, T363, T364, T365, T366, T367, T368, T369, T370,
    T371, T372, T373, T374, T375, T376, T377, T378, T379, T380,
    T381, T382, T383, T384, T385, T386, T387, T388, T389, T390,
    T391, T392, T393, T394, T395, T396, T397, T398, T399, T400,
    T401, T402, T403, T404, T405, T406, T407, T408, T409, T410,
    T411, T412, T413, T414, T415, T416, T417, T418, T419, T420,
    T421, T422, T423, T424, T425, T426, T427, T428, T429, T430,
    T431, T432, T433, T434, T435, T436, T437, T438, T439, T440,
    T441, T442, T443, T444, T445, T446, T447, T448, T449, T450,
    T451, T452, T453, T454, T455, T456, T457, T458, T459, T460,
    T461, T462, T463, T464, T465, T466, T467, T468, T469, T470,
    T471, T472, T473, T474, T475, T476, T477, T478, T479, T480,
    T481, T482, T483, T484, T485, T486, T487, T488, T489, T490,
    T491, T492, T493, T494, T495, T496, T497, T498, T499, T500,
    T501, T502, T503, T504, T505, T506, T507, T508, T509, T510,
    T511, T512, T513, T514, T515, T516, T517, T518, T519, T520,
    T521, T522, T523, T524, T525, T526, T527, T528, T529, T530,
    T531, T532, T533, T534, T535, T536, T537, T538, T539, T540,
    T541, T542, T543, T544, T545, T546, T547, T548, T549, T550,
    T551, T552, T553, T554, T555, T556, T557, T558, T559, T560,
    T561, T562, T563, T564, T565, T566, T567, T568, T569, T570,
    T571, T572, T573, T574, T575, T576, T577, T578, T579, T580,
    T581, T582, T583, T584, T585, T586, T587, T588, T589, T590,
    T591, T592, T593, T594, T595, T596, T597, T598, T599, T600,
    T601, T602, T603, T604, T605, T606, T607, T608, T609, T610,
    T611, T612, T613, T614, T615, T616, T617, T618, T619, T620,
    T621, T622, T623, T624, T625, T626, T627, T628, T629, T630,
    T631, T632, T633, T634, T635, T636, T637, T638, T639, T640,
    T641, T642, T643, T644, T645, T646, T647, T648, T649, T650,
    T651, T652, T653, T654, T655, T656, T657, T658, T659, T660,
    T661, T662, T663, T664, T665, T666, T667, T668, T669, T670,
    T671, T672, T673, T674, T675, T676, T677, T678, T679, T680,
    T681, T682, T683, T684, T685, T686, T687, T688, T689, T690,
    T691, T692, T693, T694, T695, T696, T697, T698, T699, T700);

var
  i: longint;
begin
  for i:=low(Classes) to high(Classes) do
    Classes[i].Fill;
  for i:=low(Classes) to high(Classes) do
    if not Classes[i].Check then
      halt(1);
end.
