unit utestsha3;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fphashutils, fpsha3;

type

  { TTestSHA3 }

  TTestSHA3 = class(TTestCase)
  private
    procedure CheckSHA3(aKind: TSHA3Kind; const aName: String; const aData: TBytes; const aExpected: String);
    procedure CheckShake(aKind: TShakeKind; const aName: String; const aData: TBytes; aOutLen: Integer;
      const aExpected: String);
  published
    procedure TestKeccakPermutation;
    procedure TestSHA3_224;
    procedure TestSHA3_256;
    procedure TestSHA3_384;
    procedure TestSHA3_512;
    procedure TestRateBoundaries;
    procedure TestMillionA;
    procedure TestIncremental;
    procedure TestShake;
    procedure TestShakeRateBoundaries;
    procedure TestShakeIncrementalSqueeze;
    procedure TestShakeIncrementalAbsorb;
    procedure TestEmptyOutput;
    procedure TestAbsorbAfterSqueeze;
    procedure TestNegativeLength;
    procedure TestNotInitialized;
    procedure TestFinalClears;
    procedure TestInvalidRate;
  end;

implementation

const
  SHA3_224_Empty = '6b4e03423667dbb73b6e15454f0eb1abd4597f9a1b078e3f5b5a6bc7';
  SHA3_224_Abc = 'e642824c3f8cf24ad09234ee7d3c766fc9a3a5168d0c94ad73b46fdf';
  SHA3_224_M448 = '8a24108b154ada21c9fd5574494479ba5c7e7ab76ef264ead0fcce33';
  SHA3_224_M896 = '543e6868e1666c1a643630df77367ae5a62a85070a51c14cbf665cbc';
  SHA3_224_A3 = '9376816aba503f72f96ce7eb65ac095deee3be4bf9bbc2a1cb7e11e0';
  SHA3_224_Len143 = '173f9a33363959f396f98143846cdcf196c4b53b790ab7e87896dbef';
  SHA3_224_Len144 = '9f86e9419fb4b658c051ca35aaa2dca71c64797be6af09cbb466ae5d';
  SHA3_224_Len145 = 'a147c15d032f4f45c3b2dbb44e7a886e6826834cfc78d9310d592e19';
  SHA3_224_Len288 = '86a557b612cd9379dd4dd3253d801c6543c3ef6398c0c7b6ed36d423';
  SHA3_256_Empty = 'a7ffc6f8bf1ed76651c14756a061d662f580ff4de43b49fa82d80a4b80f8434a';
  SHA3_256_Abc = '3a985da74fe225b2045c172d6bd390bd855f086e3e9d525b46bfe24511431532';
  SHA3_256_M448 = '41c0dba2a9d6240849100376a8235e2c82e1b9998a999e21db32dd97496d3376';
  SHA3_256_M896 = '916f6061fe879741ca6469b43971dfdb28b1a32dc36cb3254e812be27aad1d18';
  SHA3_256_A3 = '79f38adec5c20307a98ef76e8324afbfd46cfd81b22e3973c65fa1bd9de31787';
  SHA3_256_Len135 = 'd9dcf1f98e49a79b0643a9e68fef48079ff8777c5e7e7f93469ded65f192ac71';
  SHA3_256_Len136 = '743bd32e775ac7387a57d4d574c89ddef5ebcb08bb5cc6b88c55a27b5035cc45';
  SHA3_256_Len137 = '01d47e8d6dce6e3dcbf1baa6f845b6ace4ef74bd17da8176ecc49bc35dbe5d21';
  SHA3_256_Len272 = 'ddeb5151c079739970e780e6257d0c4d52d83bf82c6aa8d47d5195530b5d5f4b';
  SHA3_384_Empty = '0c63a75b845e4f7d01107d852e4c2485c51a50aaaa94fc61995e71bbee983a2ac3713831264adb47fb6bd1e058d5f004';
  SHA3_384_Abc = 'ec01498288516fc926459f58e2c6ad8df9b473cb0fc08c2596da7cf0e49be4b298d88cea927ac7f539f1edf228376d25';
  SHA3_384_M448 = '991c665755eb3a4b6bbdfb75c78a492e8c56a22c5c4d7e429bfdbc32b9d4ad5aa04a1f076e62fea19eef51acd0657c22';
  SHA3_384_M896 = '79407d3b5916b59c3e30b09822974791c313fb9ecc849e406f23592d04f625dc8c709b98b43b3852b337216179aa7fc7';
  SHA3_384_A3 = '1881de2ca7e41ef95dc4732b8f5f002b189cc1e42b74168ed1732649ce1dbcdd76197a31fd55ee989f2d7050dd473e8f';
  SHA3_384_Len103 = '278a05f99eb8cce92583ed5cc7f0f1db39e15c6fe7eec3470d8faac66606dd9415eff75920fd39e03e08452c74aa3d76';
  SHA3_384_Len104 = 'f89b2364b91de0445508314c65afc20664d0a3e01544d4e13e87d798ec341b07f146a3e71a5c1919e8061f733a8ffe4a';
  SHA3_384_Len105 = 'aa637e2b76610e009335ce271afd9348f499e85239d86c220077827ab29d9975a0479d7a0ffa95bded7c3446b5bcd0b0';
  SHA3_384_Len208 = 'b71df14a34242424bda2f34c51ba6c1909cdd4c87b249c3e2882ad2f0a4bdac003722e7fc044266521f4de87e467a77a';
  SHA3_512_Empty = 'a69f73cca23a9ac5c8b567dc185a756e97c982164fe25859e0d1dcc1475c80a615b2123af1f5f94c11e3e9402c3ac558'
    +'f500199d95b6d3e301758586281dcd26';
  SHA3_512_Abc = 'b751850b1a57168a5693cd924b6b096e08f621827444f70d884f5d0240d2712e10e116e9192af3c91a7ec57647e39340'
    +'57340b4cf408d5a56592f8274eec53f0';
  SHA3_512_M448 = '04a371e84ecfb5b8b77cb48610fca8182dd457ce6f326a0fd3d7ec2f1e91636dee691fbe0c985302ba1b0d8dc78c0863'
    +'46b533b49c030d99a27daf1139d6e75e';
  SHA3_512_M896 = 'afebb2ef542e6579c50cad06d2e578f9f8dd6881d7dc824d26360feebf18a4fa73e3261122948efcfd492e74e82e2189'
    +'ed0fb440d187f382270cb455f21dd185';
  SHA3_512_A3 = 'e76dfad22084a8b1467fcf2ffa58361bec7628edf5f3fdc0e4805dc48caeeca81b7c13c30adf52a3659584739a2df46b'
    +'e589c51ca1a4a8416df6545a1ce8ba00';
  SHA3_512_Len71 = 'a02d5795bffd44cb0ac3cc3401ae89056b8017242eaf7e802033e974672ce7945811760c3b0d9578bc51bf90c364636a'
    +'c87cda9b4f3e45620ea9c030421e9d86';
  SHA3_512_Len72 = '2ec0da5ff440c192d33033c4257eb39dcbd27edd7e41b5ac8db9daf13db501a2ef938151aaddd82f600335654f77512c'
    +'bcc926ec5abb05b79282ec716d685618';
  SHA3_512_Len73 = 'd26d1f9fc91b1d6c31405cc4a546f246fa7777f698d956c26a15170bccdd696aab3ee2e0597ee6f33bc7ac0336b1e4bf'
    +'a0cc4355ab9faf8111cf27312640fd65';
  SHA3_512_Len144 = 'c6b8908e7b60f09ed38ffaf0ff9d6f3edd53ce3140076fc947bd3962c79c64d845d80b48f63b076dd7f4f0c360eb952d'
    +'c940c99ed09a6fbdeabb51035b18e41d';
  SHA3_256_MillionA = '5c8875ae474a3634ba4fd55ec85bffd661f32aca75c6d699d0cdcb6c115891c1';
  Shake128_Empty = '7f9c2ba4e88f827d616045507605853ed73b8093f6efbc88eb1a6eacfa66ef26';
  Shake128_A3 = '131ab8d2b594946b9c81333f9bb6e0ce75c3b93104fa3469d3917457385da037cf232ef7164a6d1eb448c8908186ad85'
    +'2d3f85a5cf28da1ab6fe3438171978467f1c05d58c7ef38c284c41f6c2221a76f12ab1c04082660250802294fb871802'
    +'13fdef5b0ecb7df50ca1f8555be14d32e10f6edcde892c09424b29f597afc270c904556bfcb47a7d40778d390923642b'
    +'3cbd0579e60908d5a000c1d08b98ef933f806445bf87f8b009ba9e94f7266122ed7ac24e5e266c42a82fa1bbefb7b8db'
    +'0066e16a85e0493f07df4809aec084a593748ac3dde5a6d7aae1e8b6e5352b2d71efbb47d4caeed5e6d633805d2d323e'
    +'6fd81b4684b93a2677d45e7421c2c6aea259b855a698fd7d13477a1fe53e5a4a6197dbec5ce95f505b520bcd9570c4a8'
    +'265a7e01f89c0c002c59bfec6cd4a5c109258953ee5ee70cd577ee217af21fa70178f0946c9bf6ca8751793479f6b537'
    +'737e40b6ed28511d8a2d7e73eb75f8daac912ff906e0ab955b083bac45a8e5e9b744c8506f37e9b4e749a184b30f43eb'
    +'188d855f1b70d71ff3e50c537ac1b0f8974f0fe1a6ad295ba42f6aec74d123a7abedde6e2c0711cab36be5acb1a5a11a'
    +'4b1db08ba6982efccd716929a7741cfc63aa4435e0b69a9063e880795c3dc5ef3272e11c497a91acf699fefee206227a'
    +'44c9fb359fd56ac0a9a75a743cff6862f17d7259ab075216c0699511643b6439';
  Shake128_Len167 = 'bb961bb015521037905f9baf69ce60dd3ba73f6ead09a559c8d8a85e10753bca';
  Shake128_Len168 = 'd4f73f3b6c4b72d05f45ed1f80b5774409f9cf336fc202bffa42ac38a6d3fbee';
  Shake128_Len169 = '30454dd0f630ab1bb8fada554060d54012efdbb8e782d013f83a16af1282ca81';
  Shake128_Len336 = 'bcac93c8c1c863cf4dde7427a5ff18bab6095ee9ef873057365539a4b34d9f23';
  Shake256_Empty = '46b9dd2b0ba88d13233b3feb743eeb243fcd52ea62b81b82b50c27646ed5762fd75dc4ddd8c0f200cb05019d67b592f6'
    +'fc821c49479ab48640292eacb3b7c4be';
  Shake256_A3 = 'cd8a920ed141aa0407a22d59288652e9d9f1a7ee0c1e7c1ca699424da84a904d2d700caae7396ece96604440577da4f3'
    +'aa22aeb8857f961c4cd8e06f0ae6610b1048a7f64e1074cd629e85ad7566048efc4fb500b486a3309a8f26724c0ed628'
    +'001a1099422468de726f1061d99eb9e93604d5aa7467d4b1bd6484582a384317d7f47d750b8f5499512bb85a226c4243'
    +'556e696f6bd072c5aa2d9b69730244b56853d16970ad817e213e470618178001c9fb56c54fefa5fee67d2da524bb3b0b'
    +'61ef0e9114a92cdbb6cccb98615cfe76e3510dd88d1cc28ff99287512f24bfafa1a76877b6f37198e3a641c68a7c42d4'
    +'5fa7acc10dae5f3cefb7b735f12d4e589f7a456e78c0f5e4c4471fffa5e4fa0514ae974d8c2648513b5db494cea84715'
    +'6d277ad0e141c24c7839064cd08851bc2e7ca109fd4e251c35bb0a04fb05b364ff8c4d8b59bc303e25328c09a882e952'
    +'518e1a8ae0ff265d61c465896973d7490499dc639fb8502b39456791b1b6ec5bcc5d9ac36a6df622a070d43fed781f5f'
    +'149f7b62675e7d1a4d6dec48c1c7164586eae06a51208c0b791244d307726505c3ad4b26b6822377257aa152037560a7'
    +'39714a3ca79bd605547c9b78dd1f596f2d4f1791bc689a0e9b799a37339c04275733740143ef5d2b58b96a363d4e0807'
    +'6a1a9d7846436e4dca5728b6f760eef0ca92bf0be5615e96959d767197a0beeb';
  Shake256_Len135 = '0213fc98352f009fafdf8ee1ea36391485a85aa6f6c07a5cd81266d21eb17f9af3e3a6aa4a5e03793be3a4da4ba01c43'
    +'8b689164fc6bebb290eb372bfecd569d';
  Shake256_Len136 = 'c00f43811e5b4a38e14e3c06d8a5ce34115a19cd604ce5bac6c3823b76046d5c6b149f173bef3089dbfe66774f9723bc'
    +'344ecbaa7e9674df4ceb8558811423c5';
  Shake256_Len137 = '3c983983487bcbe74feba53b35bb1e05812379cb4116d9761f78d2ce3177866edc88e750bfaf43bd31ccd052078d9740'
    +'6fbfca21145c09c8d9bd1e81cd443e31';
  Shake256_Len272 = 'fbb7df100461f5db3224c3b715603b5a52f92bd0f761d9361d4aa0613d47033bc8d8f05b01b30fe0cb993f1d67031226'
    +'e657bcd1ac47b91c40cbbe31818a1f0d';
  M448 = 'abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq';
  M896 = 'abcdefghbcdefghicdefghijdefghijkefghijklfghijklmghijklmnhijklmnoijklmnopjklmnopqklmnopqrlmnopqrsmnopqrst'
        +'nopqrstu';


// Lower case hex of aBytes
function Hex(const aBytes: TBytes): String;

begin
  Result:=LowerCase(BytesToHexStr(aBytes));
end;


// Bytes of the AnsiString aText
function TextBytes(const aText: AnsiString): TBytes;

begin
  Result:=nil;
  SetLength(Result,Length(aText));
  if Length(aText)>0 then
    Move(aText[1],Result[0],Length(aText));
end;


// aCount bytes with value aValue
function FilledBytes(aCount: Integer; aValue: Byte): TBytes;

begin
  Result:=nil;
  SetLength(Result,aCount);
  if aCount>0 then
    FillChar(Result[0],aCount,aValue);
end;


// aCount bytes (I*7+3) mod 256
function PatternBytes(aCount: Integer): TBytes;

var
  I: Integer;

begin
  Result:=nil;
  SetLength(Result,aCount);
  for I:=0 to aCount-1 do
    Result[I]:=Byte(I*7+3);
end;


{ TTestSHA3 }

procedure TTestSHA3.CheckSHA3(aKind: TSHA3Kind; const aName: String; const aData: TBytes; const aExpected: String);

begin
  AssertEquals(aName+' digest',aExpected,Hex(TSHA3.Digest(aKind,aData)));
end;


procedure TTestSHA3.CheckShake(aKind: TShakeKind; const aName: String; const aData: TBytes; aOutLen: Integer;
  const aExpected: String);

begin
  AssertEquals(aName+' output',aExpected,Hex(TShake.Digest(aKind,aData,aOutLen)));
end;


procedure TTestSHA3.TestKeccakPermutation;

var
  lState: TKeccakState;

begin
  FillChar(lState,SizeOf(lState),0);
  KeccakF1600(lState);
  AssertEquals('Lane 0 of the permuted zero state',QWord($F1258F7940E1DDE7),lState[0]);
  AssertEquals('Lane 1 of the permuted zero state',QWord($84D5CCF933C0478A),lState[1]);
end;


procedure TTestSHA3.TestSHA3_224;

begin
  CheckSHA3(sha3_224,'SHA3-224 of the empty string',nil,SHA3_224_Empty);
  CheckSHA3(sha3_224,'SHA3-224 of abc',TextBytes('abc'),SHA3_224_Abc);
  CheckSHA3(sha3_224,'SHA3-224 of the 448-bit message',TextBytes(M448),SHA3_224_M448);
  CheckSHA3(sha3_224,'SHA3-224 of the 896-bit message',TextBytes(M896),SHA3_224_M896);
  CheckSHA3(sha3_224,'SHA3-224 of 200 bytes A3',FilledBytes(200,$A3),SHA3_224_A3);
end;


procedure TTestSHA3.TestSHA3_256;

begin
  CheckSHA3(sha3_256,'SHA3-256 of the empty string',nil,SHA3_256_Empty);
  CheckSHA3(sha3_256,'SHA3-256 of abc',TextBytes('abc'),SHA3_256_Abc);
  CheckSHA3(sha3_256,'SHA3-256 of the 448-bit message',TextBytes(M448),SHA3_256_M448);
  CheckSHA3(sha3_256,'SHA3-256 of the 896-bit message',TextBytes(M896),SHA3_256_M896);
  CheckSHA3(sha3_256,'SHA3-256 of 200 bytes A3',FilledBytes(200,$A3),SHA3_256_A3);
end;


procedure TTestSHA3.TestSHA3_384;

begin
  CheckSHA3(sha3_384,'SHA3-384 of the empty string',nil,SHA3_384_Empty);
  CheckSHA3(sha3_384,'SHA3-384 of abc',TextBytes('abc'),SHA3_384_Abc);
  CheckSHA3(sha3_384,'SHA3-384 of the 448-bit message',TextBytes(M448),SHA3_384_M448);
  CheckSHA3(sha3_384,'SHA3-384 of the 896-bit message',TextBytes(M896),SHA3_384_M896);
  CheckSHA3(sha3_384,'SHA3-384 of 200 bytes A3',FilledBytes(200,$A3),SHA3_384_A3);
end;


procedure TTestSHA3.TestSHA3_512;

begin
  CheckSHA3(sha3_512,'SHA3-512 of the empty string',nil,SHA3_512_Empty);
  CheckSHA3(sha3_512,'SHA3-512 of abc',TextBytes('abc'),SHA3_512_Abc);
  CheckSHA3(sha3_512,'SHA3-512 of the 448-bit message',TextBytes(M448),SHA3_512_M448);
  CheckSHA3(sha3_512,'SHA3-512 of the 896-bit message',TextBytes(M896),SHA3_512_M896);
  CheckSHA3(sha3_512,'SHA3-512 of 200 bytes A3',FilledBytes(200,$A3),SHA3_512_A3);
end;


procedure TTestSHA3.TestRateBoundaries;

begin
  CheckSHA3(sha3_224,'SHA3-224 of rate-1 bytes',PatternBytes(143),SHA3_224_Len143);
  CheckSHA3(sha3_224,'SHA3-224 of rate bytes',PatternBytes(144),SHA3_224_Len144);
  CheckSHA3(sha3_224,'SHA3-224 of rate+1 bytes',PatternBytes(145),SHA3_224_Len145);
  CheckSHA3(sha3_224,'SHA3-224 of 2*rate bytes',PatternBytes(288),SHA3_224_Len288);
  CheckSHA3(sha3_256,'SHA3-256 of rate-1 bytes',PatternBytes(135),SHA3_256_Len135);
  CheckSHA3(sha3_256,'SHA3-256 of rate bytes',PatternBytes(136),SHA3_256_Len136);
  CheckSHA3(sha3_256,'SHA3-256 of rate+1 bytes',PatternBytes(137),SHA3_256_Len137);
  CheckSHA3(sha3_256,'SHA3-256 of 2*rate bytes',PatternBytes(272),SHA3_256_Len272);
  CheckSHA3(sha3_384,'SHA3-384 of rate-1 bytes',PatternBytes(103),SHA3_384_Len103);
  CheckSHA3(sha3_384,'SHA3-384 of rate bytes',PatternBytes(104),SHA3_384_Len104);
  CheckSHA3(sha3_384,'SHA3-384 of rate+1 bytes',PatternBytes(105),SHA3_384_Len105);
  CheckSHA3(sha3_384,'SHA3-384 of 2*rate bytes',PatternBytes(208),SHA3_384_Len208);
  CheckSHA3(sha3_512,'SHA3-512 of rate-1 bytes',PatternBytes(71),SHA3_512_Len71);
  CheckSHA3(sha3_512,'SHA3-512 of rate bytes',PatternBytes(72),SHA3_512_Len72);
  CheckSHA3(sha3_512,'SHA3-512 of rate+1 bytes',PatternBytes(73),SHA3_512_Len73);
  CheckSHA3(sha3_512,'SHA3-512 of 2*rate bytes',PatternBytes(144),SHA3_512_Len144);
end;


procedure TTestSHA3.TestMillionA;

var
  lHash: TSHA3;
  lChunk: TBytes;
  I: Integer;

begin
  lChunk:=FilledBytes(1000,Ord('a'));
  lHash.Init(sha3_256);
  for I:=1 to 1000 do
    lHash.Update(lChunk);
  AssertEquals('SHA3-256 of one million a',SHA3_256_MillionA,Hex(lHash.Final));
end;


procedure TTestSHA3.TestIncremental;

const
  Chunks: array[0..9] of Integer = (1, 7, 71, 72, 73, 103, 135, 136, 137, 500);

var
  lKind: TSHA3Kind;
  lHash: TSHA3;
  lData: TBytes;
  lExpected: String;
  I, lPos, lCount: Integer;

begin
  lData:=PatternBytes(500);
  for lKind in TSHA3Kind do
    begin
    lExpected:=Hex(TSHA3.Digest(lKind,lData));
    for I:=Low(Chunks) to High(Chunks) do
      begin
      lHash.Init(lKind);
      lPos:=0;
      while lPos<Length(lData) do
        begin
        lCount:=Chunks[I];
        if lCount>Length(lData)-lPos then
          lCount:=Length(lData)-lPos;
        lHash.Update(@lData[lPos],lCount);
        Inc(lPos,lCount);
        end;
      AssertEquals(Format('Kind %d in chunks of %d equals the one-shot digest',[Ord(lKind),Chunks[I]]),
        lExpected,Hex(lHash.Final));
      end;
    end;
end;


procedure TTestSHA3.TestShake;

begin
  CheckShake(shake128,'SHAKE128 of the empty string',nil,32,Shake128_Empty);
  CheckShake(shake256,'SHAKE256 of the empty string',nil,64,Shake256_Empty);
  CheckShake(shake128,'SHAKE128 of 200 bytes A3, 512 bytes',FilledBytes(200,$A3),512,Shake128_A3);
  CheckShake(shake256,'SHAKE256 of 200 bytes A3, 512 bytes',FilledBytes(200,$A3),512,Shake256_A3);
  AssertEquals('Shorter SHAKE128 output is a prefix',Copy(Shake128_A3,1,20),
    Hex(TShake.Digest(shake128,FilledBytes(200,$A3),10)));
end;


procedure TTestSHA3.TestShakeRateBoundaries;

begin
  CheckShake(shake128,'SHAKE128 of rate-1 bytes',PatternBytes(167),32,Shake128_Len167);
  CheckShake(shake128,'SHAKE128 of rate bytes',PatternBytes(168),32,Shake128_Len168);
  CheckShake(shake128,'SHAKE128 of rate+1 bytes',PatternBytes(169),32,Shake128_Len169);
  CheckShake(shake128,'SHAKE128 of 2*rate bytes',PatternBytes(336),32,Shake128_Len336);
  CheckShake(shake256,'SHAKE256 of rate-1 bytes',PatternBytes(135),64,Shake256_Len135);
  CheckShake(shake256,'SHAKE256 of rate bytes',PatternBytes(136),64,Shake256_Len136);
  CheckShake(shake256,'SHAKE256 of rate+1 bytes',PatternBytes(137),64,Shake256_Len137);
  CheckShake(shake256,'SHAKE256 of 2*rate bytes',PatternBytes(272),64,Shake256_Len272);
end;


procedure TTestSHA3.TestShakeIncrementalSqueeze;

const
  Pieces: array[0..6] of Integer = (1, 166, 168, 169, 8, 0, 0);

var
  lShake: TShake;
  lOut: TBytes;
  I, lPos: Integer;

begin
  lOut:=nil;
  SetLength(lOut,512);
  lShake.Init(shake128);
  lShake.Absorb(FilledBytes(200,$A3));
  lPos:=0;
  for I:=Low(Pieces) to High(Pieces) do
    begin
    lShake.Squeeze(@lOut[lPos],Pieces[I]);
    Inc(lPos,Pieces[I]);
    end;
  lShake.Squeeze(@lOut[lPos],512-lPos);
  AssertEquals('SHAKE128 squeezed in pieces equals the one-shot output',Shake128_A3,Hex(lOut));
  lShake.Init(shake256);
  lShake.Absorb(FilledBytes(200,$A3));
  lPos:=0;
  while lPos<512 do
    begin
    lShake.Squeeze(@lOut[lPos],1);
    Inc(lPos);
    end;
  AssertEquals('SHAKE256 squeezed byte by byte equals the one-shot output',Shake256_A3,Hex(lOut));
  lShake.Init(shake256);
  lShake.Absorb(FilledBytes(200,$A3));
  lShake.Squeeze(@lOut[0],136);
  lShake.Squeeze(@lOut[136],136);
  lShake.Squeeze(@lOut[272],240);
  AssertEquals('SHAKE256 squeezed in whole blocks equals the one-shot output',Shake256_A3,Hex(lOut));
end;


procedure TTestSHA3.TestShakeIncrementalAbsorb;

var
  lShake: TShake;
  lData: TBytes;
  I: Integer;

begin
  lData:=PatternBytes(336);
  lShake.Init(shake128);
  for I:=0 to Length(lData)-1 do
    lShake.Absorb(@lData[I],1);
  AssertEquals('SHAKE128 absorbed byte by byte',Shake128_Len336,Hex(lShake.Squeeze(32)));
  lShake.Init(shake128);
  lShake.Absorb(@lData[0],100);
  lShake.Absorb(@lData[100],236);
  AssertEquals('SHAKE128 absorbed across a block boundary',Shake128_Len336,Hex(lShake.Squeeze(32)));
  lShake.Clear;
end;


procedure TTestSHA3.TestEmptyOutput;

var
  lShake: TShake;

begin
  AssertEquals('SHAKE128 with no output',0,Length(TShake.Digest(shake128,TextBytes('abc'),0)));
  lShake.Init(shake128);
  lShake.Squeeze(nil,0);
  AssertEquals('Output after an empty squeeze',Shake128_Empty,Hex(lShake.Squeeze(32)));
end;


procedure TTestSHA3.TestAbsorbAfterSqueeze;

var
  lShake: TShake;
  lRaised: Boolean;

begin
  lShake.Init(shake256);
  lShake.Squeeze(1);
  lRaised:=False;
  try
    lShake.Absorb(TextBytes('abc'));
  except
    on E: ESHA3 do
      lRaised:=True;
  end;
  AssertTrue('Absorb after Squeeze raises ESHA3',lRaised);
end;


procedure TTestSHA3.TestNegativeLength;

var
  lHash: TSHA3;
  lShake: TShake;
  lRaised: Boolean;

begin
  lHash.Init(sha3_256);
  lRaised:=False;
  try
    lHash.Update(nil,-1);
  except
    on E: ESHA3 do
      lRaised:=True;
  end;
  AssertTrue('Update with a negative length raises ESHA3',lRaised);
  lShake.Init(shake128);
  lRaised:=False;
  try
    lShake.Squeeze(-5);
  except
    on E: ESHA3 do
      lRaised:=True;
  end;
  AssertTrue('Squeeze with a negative length raises ESHA3',lRaised);
end;


procedure TTestSHA3.TestNotInitialized;

var
  lShake: TShake;
  lRaised: Boolean;

begin
  lShake.Init(shake128);
  lShake.Clear;
  lRaised:=False;
  try
    lShake.Absorb(TextBytes('abc'));
  except
    on E: ESHA3 do
      lRaised:=True;
  end;
  AssertTrue('Absorb after Clear raises ESHA3',lRaised);
end;


procedure TTestSHA3.TestFinalClears;

var
  lHash: TSHA3;
  lRaised: Boolean;

begin
  lHash.Init(sha3_512);
  AssertEquals('SHA3-512 digest size',64,lHash.DigestSize);
  lHash.Update(TextBytes('abc'));
  AssertEquals('SHA3-512 of abc in steps',SHA3_512_Abc,Hex(lHash.Final));
  lRaised:=False;
  try
    lHash.Update(TextBytes('abc'));
  except
    on E: ESHA3 do
      lRaised:=True;
  end;
  AssertTrue('Update after Final raises ESHA3',lRaised);
  lHash.Init(sha3_512);
  AssertEquals('SHA3-512 of the empty string after a new Init',SHA3_512_Empty,Hex(lHash.Final));
end;


procedure TTestSHA3.TestInvalidRate;

const
  Rates: array[0..4] of Integer = (0, 7, 12, 200, 256);

var
  lSponge: TKeccakSponge;
  lRate: Integer;
  lRaised: Boolean;

begin
  for lRate in Rates do
    begin
    lRaised:=False;
    try
      lSponge.Init(lRate,$06);
    except
      on E: ESHA3 do
        lRaised:=True;
    end;
    AssertTrue(Format('Rate %d raises ESHA3',[lRate]),lRaised);
    end;
  lSponge.Init(Shake128Rate,$1F);
  AssertEquals('Rate of a valid sponge',Shake128Rate,lSponge.Rate);
end;


initialization
  RegisterTest(TTestSHA3);
end.
