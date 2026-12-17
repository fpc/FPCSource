unit utestmlkem;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fphashutils, fpsha3, fpmlkem;

type

  { TTestMLKem }

  TTestMLKem = class(TTestCase)
  private
    procedure CheckReference(aIndex: Integer; const aSeed, aM, aEKHash, aDKHash, aCTHash, aSecret,
      aReject: String);
  published
    procedure TestOpenSSLReference;
    procedure TestUnluckySample;
    procedure TestStrcmp;
    procedure TestAccumulated;
    procedure TestRoundTrip;
    procedure TestImplicitRejection;
    procedure TestModulus;
    procedure TestSizes;
    procedure TestDecapsKeyHash;
    procedure TestWipeKey;
  end;

implementation

const
  // ML-KEM-768 values from OpenSSL 3.5.8: key pair from the seed d || z, encapsulation with the message m,
  // decapsulation of the ciphertext with its first byte changed.
  Ref1Seed = '000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f'
    +'303132333435363738393a3b3c3d3e3f';
  Ref1M = '404142434445464748494a4b4c4d4e4f505152535455565758595a5b5c5d5e5f';
  Ref1EKHash = 'a24e16d8f8f9383a95b77050f4d9fd2f5733eec1d63ef3c23ebf9918173669a7';
  Ref1DKHash = '1149f17c3c4ac6ab1e3e2d9d8bd0171355ac0fa31bb8855c48ceade874c0864b';
  Ref1CTHash = 'b4cfbd24cef67afd3764276c6980e0f88f8e9ca57f59b7f12fe1a9c1e72f4710';
  Ref1Secret = '9cddd089ffe70e3996e76f7c8d06746df34d07e8657bc0fcf2bb0e1c3084aea1';
  Ref1Reject = 'dcfc80c6db46ff7028e3a4398651c063ae7a42c107a6dc8cb07141861698ab92';
  Ref2Seed = 'ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff'
    +'ffffffffffffffffffffffffffffffff';
  Ref2M = '0000000000000000000000000000000000000000000000000000000000000000';
  Ref2EKHash = '60e00b9acb3bfb391eb3493e6547715bfee49debcb272ec3629254d1f574fb8d';
  Ref2DKHash = 'f9dec5faab2bf62212e6f3b4431576e562a8478f17717f735e3843a482b6b67a';
  Ref2CTHash = 'aa7e683ad2a07bb019267e0970de474888d5d0448b67240a36ee84b124ab39b4';
  Ref2Secret = 'ad1a3f8e8432a07ab02fad7bf1e916478a87565990e6999c2494b6b42657058e';
  Ref2Reject = '5efe6b2f4aca80b5b3dcf69d0f629027d3b9c83b008ae2649870e47f10a56d54';
  Ref3Seed = '34a4b16c402fbd257c3f573db2024947821456fa52c3bebe8aa3c97a87cdcacc565afa21a4b73f6eb364fcaa0d719cc5'
    +'6657902ce1d3ddc5a1209a6ce6fad2a6';
  Ref3M = '18d6e0d7b12e16bc1fa0fbb8d13d6e452e0da5ff05e130cb727ef93d161b077a';
  Ref3EKHash = 'df061b0ddba9deaa81be0b0dae68f8149e9159b8f33fa7928061970e1c797dcb';
  Ref3DKHash = 'ab4ce21628b16c1b929752c916caa313f91641381113eff065965fd58379ffcd';
  Ref3CTHash = 'cf0065ca04b5961a03aaa988de88d2d3ef7d128331c6a18f3d8e386044a91309';
  Ref3Secret = 'cb058fbf173cda8b9cac26c902745e9409a073650fd5862328a5266d673fe572';
  Ref3Reject = '7ca349d54b45a55dda8c04a85a42b9aeb32d32dd92c615fb4148c48582b0992e';
  // Seed d whose matrix entry (1, 0) needs 540 bytes of SHAKE128 output (four blocks) in SampleNTT; ek, dk and
  // c as SHA3-256 hashes, values from OpenSSL 3.5.8.
  UnluckyD = 'cdf5000000000000000000000000000000000000000000000000000000000000';
  UnluckyZ = '5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a';
  UnluckyM = 'a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5a5';
  UnluckyK = 'f902b5d659273cba73e44049e22a16b879bcc6aaefcb7515b4ceb2b7a290b0a4';
  UnluckyEKHash = 'fb19ea62d01803e52496de7517edd1661d01753eeedb8e04110d94c5028aed5c';
  UnluckyDKHash = 'f0398773097b29b86e94bd37d00c59a06d0485e6cc90203d3436912ea1c487cd';
  UnluckyCTHash = '7c18151581063b1b1d690c094ec53fb901356fe65a84b6455088fe8c47f6721c';
  // C2SP/CCTV ML-KEM-768 vector: a ciphertext whose re-encryption differs after a zero byte.
  StrcmpDK = '8c65b853a6bdcaa8966106bd29f7aee2e386efb5a0b0c6605562577bcab1ef330fd04625e86a1957408586da127291ab'
    +'9e245fb52b044d2a201b5c0db9d806cc39ac9819aa66f59db5c816c2ac0d0e2a846130ab01786bb0e459c66776931124'
    +'2f49a2db96223128a33f05b4f28291df7c414b659b2354385d3036324c100c49af75e3c393a1b840d8084fc2afdcd134'
    +'352954af8c9f95707cacb6b58c881d145682b4772213061a35b15cfe7a620a71bcd48a11e5f5b430ab3a8350407a6546'
    +'42209fe005319187081c434826c54dd1947e4ae1a65d5a918b17b167271920283f4738ba3ba7425727c88f87b5b9193d'
    +'61baca86947b8c2b65ab619edff5364c58ab9363ccbf17ccfa440690e30db4acb04cb7a676babda48122283c56fc267b'
    +'44c0c3d4ac9e04b79442f216721a7718612781801b0e909cd2a3b29dbbb770b58f07c3be33f1b4e58857c8d858f7227a'
    +'dd741c85da3f205241f2e74054d540eb980dfc6b6051024297ba751aabbf3a44b499d1b116f6aff65c59aa794e31d4bb'
    +'407abd904055198271ea4909f50b3cad87c65de09ecfe40398c195248633d220867cb01a5034438cf604d403c0d2f593'
    +'6030a4afec94cc17bb009b40aa09c3f2fa3711811d6f1709714347bf05a28434a6cedc5baa0072e253ca7230357ad971'
    +'5b9139cfcb46793544c0952041d4b41f105c578a3de183a1f0093ee2f07070d180730a203899a81101217862cfb8e395'
    +'4368584695afc37a9d52901e66fb981455710456b8196b9bd677762c021392d0865eeb640f1539cf6ca1a08a7e520467'
    +'6b311ac1392843193dfcab93f8d17c7350beeb1900518a4db3224766d2cb1ff42cbe189055c4449e97ce3bd2a80e745a'
    +'574021c72234cc87b4991802427c0ce6c59c950218c96ca3409414267c006b8b7cbdd49dc2710ddb246f06207b59a9be'
    +'e1118d18e379e2458c44d64b978b6d94972a177a17bbeb2085c683c4095b9176b61e8a6f3de251ada307f46c56ef3a7d'
    +'22b477633a3f1fd52dfa9904f61b0264184c0f24816cc3339b0a0d1182abd972ad77729a4d5016f101bad4c02b44b1c1'
    +'c912bb2f963efb788aa336c491518f09f40b72ea8292328252f186d0719cba3a8528a8059c574cf874313f4a41ef63ae'
    +'4cd630ba8b7485b0ce3b3898e62b9e7cb9be5a4c0c74919692a8996f4a09f95a0e8537325527c75df6b9b367c14c6867'
    +'817a19c468a14da728b9dc4f2877369c7b10cc5972d71810d3719aade06f187533674c4026b767b6f75611027ca88681'
    +'16211e953c00ac401f5940a1f17b0ac8c1450e02c580e77a2f23a3acb11b8e53295a546bf5f40f87fac6a42bb200ed0a'
    +'053c89556050e21c65f7290f68b2670381cc06d8aff43c962d122987c0ab57934dfc167ec8eb07546891eebaab442709'
    +'7958bd19ca5650f42bac5890f781540f790501e63686d71c82f4c9ba739974fa0886ab4e325673b3a1413f5aa63870b2'
    +'2d052596841cbb89a59c58087b09208d876d9587c492c268bc80129f860bc9e2218a060d299342cc44b25d26b7726a1a'
    +'22d8c657d582162c2b99a41b1666a4870b88f032ba09318596cbbb9b8711622b436f68508734532b70ba414b6ffaf695'
    +'ebe8c1e120215deaae438a2abc183cc50cbe397a5c00bd1498da324b9a159a30957ae32835781c52743d72876c860c1d'
    +'cce37e0c0c8ff3c2b36acb52ffab61dbb40cbe4b7a7e755a12d01ae7b95129f50cd7d494e290913d30013f99a4a15c2f'
    +'cc5a03e1702e8575937cf752c3831150c95b51d3676a08c070c454eff93c37947b14bc564594be715a7dea960c0250cb'
    +'4d219036556c94f2cca7191db03c443970339d92cabc6601cfb31e7d46a94994af8bdb790e468b79491a237bc397f700'
    +'00181299828f164799c7225000fa6ab542a2da301d7e0a105f80886f0c79f1a4bf85a0a33d21ac13008d259cc0a54520'
    +'c48b438afc3b28379975c18b40e0b28ba6227674820990bac4f3c99f1c4932c59cfe726bfbb967a7227ce9a00cce9b06'
    +'47264d73d5c935161108549b5636caee3cb6ca47136a125372918d8bcc2994f23ddc1646948b288cb5707b4934d28cc7'
    +'19d0a98b323d05a5a444bbb47ee09aa8a0cf1e7b6eae14b5740987cb629cafb74144727d21a230ed456d8ed41f11eabd'
    +'23623b51b520aae80a0807baaabba3fa755a9e12a92be7715c7c98ac6527b9e1a74c20abe1966c0f9c2086892e3e172c'
    +'23ca9d63e73e8c085f2852c12e6a475b7218864a8da5503940a195b5b621ce085b3f7a398f99cfe10a1fd45178a49729'
    +'64024f5f2242b0d60c53bb06f8db30e806529b786c1a571241c55de0114e4f2a27090321b2e5b0bf5c95b2611b379025'
    +'b1ca664bd4ab1c86049efc236e2b903e7cc80c1751ab946f3ec001a857926a2604e5ac3e0316912ed5606b08bfa9e82c'
    +'b5e54a6d3a4978e1c32833a0c8f0102ab916d4979a840432df700192cb9efa3096abc446ae938432276f7d3b12237cc0'
    +'67387d4d31a0d8109bd2a51c69d8a0840b38ec474d8405038219969859540f938156802e729a9a7335378cf10ffd3389'
    +'56dbbd6a7380d8376b7239260e3b8f9f3769c720c7e1969ec7097b18746db674c0ea724e5443909a8b5ed4a5c9a418cc'
    +'f937634afc06feb832367b8c0d44135771bc14107f2a589816077536aa6cf25b3c11b969bcfa78270ca74a1a38c03566'
    +'fb87810722276b691b8f51bb93184662b868a9159945771d40a23c750821c5e5530ed6a4df38ce27381448893cce9928'
    +'f67691ea7b705dea7b15c89b9d0a19380987c22046a1a62df9480d6790b3ff4823851173c3330e92e8c10b021b12a31d'
    +'36f2953ca9c1a6c510799634f637837ae12e7c52b435daac2cf451556809be3504c1b191d0b6aad9502258a1541c4c95'
    +'986b7c2a0aa22d0b180350aeca7c840d298ff1b59b974b816eb38fcaa7b805e07167e34c25236658c56624f03073414d'
    +'6c794b24b19985c123aec7aa017c19202894905a11d484a829955382d992506333966c1428098be4ec9702681805d261'
    +'93ab935d9077153b7b52012d38e522d8c1b1f23a3014629db6d6c747449bf5412fedc015236a3ea003bd9c5296d67547'
    +'ec4c1c107166f50263df890c531088e9d557e8e62b373c21d0c724b1f732c1dc202a34c6ae342087942c8034a45717bc'
    +'70920cab1853552432d430b0021a51d0834876ba52205598a61372c6d48a18e841f6db19eb5ba57f86087c350eae351d'
    +'4ba38678fc9420cb08e2d862b424ff2d56098fd50890b85d1130c97b1555ed7ebece6dac6d2ab22846bbab3a9a19e98f'
    +'697cc6e08263641689dbbe1c3a1405d10ee38e793ff2c756df34322bf6853bd5867f32980974824b3e0df89b4237881e';
  StrcmpC = '00c77baf0a8c8a66376873139cbd94b7a528efab474501a1019d065ffca8641361251af7fe361a1c1cd2570ac64f67fa'
    +'37379828a825ffc5d75044adfec86818652b3157cbfef80bcb6d70cabc16e0b8deb4e6f992c8373490725189118fc0df'
    +'53a24531896a4a873e55f994bb9e685d98f38d0e6b0e13c13c3c2fbf919db5eaac31149a78d835a83b5c0122610746ba'
    +'6587dd54e25383f19c019bab1c3f4393801ae4723675ad2489ef0e340ed199ce5868db18a805eb750c49e715826b6b4c'
    +'017f50b829a976bc7aec666663ce62f131e0fd5c7087f66326308877f4950885f807f46745b1f003f7d74c08c638c293'
    +'cabba2edd2c1e2004a791557641a87aec932c0e54615c859065fa0be7cfcbfea6695533117874c55939fc3c919d5326e'
    +'ec4fad95aaf2a01c66312e35d35369005d98560bd7a7763db0511ccd8f72ae59a8f0890167bb8428a2928b4a850561cb'
    +'8588d629c8dd789d075c1b93e6a6d0f474515a20dafd55588b66e5067fa1f66df8351b4f589dd0115bd07b8c4d7acf18'
    +'6afd75879d8ffbbe555959df6e2ae0d5c5d0f922a4439f9255d524c53906d0997a7df7a57f79e77363ca5c2df8db2c34'
    +'8fd7f2b75a5c7714f634d902060e260a4677544c452f9e90f4c5629a7adb230aea7176df1d67690bcc7de74580d7db70'
    +'7284dfc371498bb7e0167966f1afc97acb195c04a2622555e138016b3ecf085ca0f3e75f8442168ff5c97998cb9f6894'
    +'4d10efbac2e9591b89179a1a045cc719d2c6216239376213d4e1284295e524c952fe1aa7787b473b82dead91dd4b724d'
    +'a82275e28a763b4de06fee9b1a8eab3967033cd9fc24dfe9a124362de988eae7369801d9339026e5fd958183eaf2173c'
    +'e9bcffaeb2b42c5bd096c2ff86a18865809ff2d49c7fc942a1675fced4961637c997f27378ddab949e548f692f0f0179'
    +'b714d1a1c36b798c1a73af883553c9d04878e5927e13036a1d44837fb7d533a26aef429c40625a813ebfa041c48a5582'
    +'e76e5c894ccefdcfdab1866ea64fbbedcd309cdcff8477d0ff00d342930e88a6393099f165659e4e90cd156543027be5'
    +'1393df7cddfaf965bc8863c295b9a6af043e9ea7166443fd62d837528acca6f1b983037a6ad8f51f4f1f47f8034823cd'
    +'679565ccd59cfc428092ffd2c7bc88d414f6a9e3b71e9f8ae2b5151a54245b5f89f8ef841e18b87b1b205cc8bb1247d4'
    +'f00119f3fa35d31f62b9e4efb08781cadcde489895bcf29447ccf9da2142a52a8709e3e46de387b27d0d974b708d8de6'
    +'4bd1863098595088d88f757338df744c549f4ee84f3d877c461497d5dd01efa0dbc46a1e8255001f50051f4a6b4a7b7e'
    +'0a6dab50f59edf89ef11c14e8ef09a488ce7288e2cda39b0f36a5b004362e5aae833175785a3463470c982a6f995a08e'
    +'0afad65225e3eb7da2d3cf4fcfe25fddbf67888230866feb6eb5f7c18b38158bcdd94d8d656e7fcf9e45ac23b8e9ed56'
    +'cb5397858e29856c5c7ee4cb440c3c92e52b455bc2466f2d0df8f231260ce733';
  StrcmpK = '3776199a4a9dc4c731891e6b45da7b9324972df6f6cf61c99699f60e374bb561';
  // Accumulated ML-KEM-768 test of Go's crypto/mlkem: SHAKE128 of the results of 10 000 seeded key pairs.
  Accumulated10000 = '8a518cc63da366322a8e7a818c7a0d63483cb3528d34a4cf42f35d5ad73f22fc';
  Q = 3329;


// Lower case hex of aBytes
function Hex(const aBytes: TBytes): String;

begin
  Result:=LowerCase(BytesToHexStr(aBytes));
end;


// Lower case hex of aLen bytes at aData
function HexOf(aData: PByte; aLen: Integer): String;

var
  lBytes: TBytes;

begin
  lBytes:=nil;
  SetLength(lBytes,aLen);
  if aLen>0 then
    Move(aData^,lBytes[0],aLen);
  Result:=Hex(lBytes);
end;


// Lower case hex of the SHA3-256 hash of aBytes
function HashHex(const aBytes: TBytes): String;

begin
  Result:=Hex(TSHA3.Digest(sha3_256,aBytes));
end;


// Seed from the 32 bytes at aOffset of the hex string aHex
function SeedFromHex(const aHex: String; aOffset: Integer = 0): TMLKemSeed;

var
  lBytes: TBytes;

begin
  lBytes:=HexStrToBytes(aHex);
  Move(lBytes[aOffset],Result[0],MLKemSeedSize);
end;


// Sets the 12-bit coefficient aIndex (0..767) of the encapsulation key aKey to aValue
procedure SetCoefficient(var aKey: TBytes; aIndex: Integer; aValue: Word);

var
  lPos: Integer;

begin
  lPos:=384*(aIndex div 256)+3*((aIndex mod 256) div 2);
  if (aIndex mod 2)=0 then
    begin
    aKey[lPos]:=Byte(aValue);
    aKey[lPos+1]:=(aKey[lPos+1] and $F0) or Byte(aValue shr 8);
    end
  else
    begin
    aKey[lPos+1]:=(aKey[lPos+1] and $0F) or Byte((aValue and $0F) shl 4);
    aKey[lPos+2]:=Byte(aValue shr 4);
    end;
end;


// True when EncapsulateWithSeed raises EMLKem for aKey
function EncapsRaises(const aKey: TBytes): Boolean;

var
  lCT: TBytes;
  lSecret: TMLKemSharedSecret;
  lM: TMLKemSeed;

begin
  FillChar(lM,SizeOf(lM),0);
  Result:=False;
  try
    TMLKem768.EncapsulateWithSeed(aKey,lM,lCT,lSecret);
  except
    on E: EMLKem do
      Result:=True;
  end;
end;


// True when Decapsulate raises EMLKem for aKey and aCiphertext
function DecapsRaises(const aKey, aCiphertext: TBytes): Boolean;

var
  lSecret: TMLKemSharedSecret;

begin
  Result:=False;
  try
    TMLKem768.Decapsulate(aKey,aCiphertext,lSecret);
  except
    on E: EMLKem do
      Result:=True;
  end;
end;


{ TTestMLKem }

procedure TTestMLKem.CheckReference(aIndex: Integer; const aSeed, aM, aEKHash, aDKHash, aCTHash, aSecret,
  aReject: String);

var
  lEK, lDK, lCT: TBytes;
  lSecret, lDecaps: TMLKemSharedSecret;
  lPrefix: String;

begin
  lPrefix:=Format('Reference %d: ',[aIndex]);
  TMLKem768.KeyPairFromSeed(SeedFromHex(aSeed),SeedFromHex(aSeed,32),lEK,lDK);
  AssertEquals(lPrefix+'encapsulation key equal to OpenSSL',aEKHash,HashHex(lEK));
  AssertEquals(lPrefix+'decapsulation key equal to OpenSSL',aDKHash,HashHex(lDK));
  TMLKem768.EncapsulateWithSeed(lEK,SeedFromHex(aM),lCT,lSecret);
  AssertEquals(lPrefix+'ciphertext equal to OpenSSL',aCTHash,HashHex(lCT));
  AssertEquals(lPrefix+'encapsulated secret equal to OpenSSL',aSecret,HexOf(@lSecret[0],32));
  TMLKem768.Decapsulate(lDK,lCT,lDecaps);
  AssertEquals(lPrefix+'decapsulated secret',aSecret,HexOf(@lDecaps[0],32));
  lCT[0]:=lCT[0] xor 1;
  TMLKem768.Decapsulate(lDK,lCT,lDecaps);
  AssertEquals(lPrefix+'implicit rejection secret equal to OpenSSL',aReject,HexOf(@lDecaps[0],32));
end;


procedure TTestMLKem.TestOpenSSLReference;

begin
  CheckReference(1,Ref1Seed,Ref1M,Ref1EKHash,Ref1DKHash,Ref1CTHash,Ref1Secret,Ref1Reject);
  CheckReference(2,Ref2Seed,Ref2M,Ref2EKHash,Ref2DKHash,Ref2CTHash,Ref2Secret,Ref2Reject);
  CheckReference(3,Ref3Seed,Ref3M,Ref3EKHash,Ref3DKHash,Ref3CTHash,Ref3Secret,Ref3Reject);
end;


procedure TTestMLKem.TestUnluckySample;

var
  lEK, lDK, lCT: TBytes;
  lSecret, lDecaps: TMLKemSharedSecret;

begin
  TMLKem768.KeyPairFromSeed(SeedFromHex(UnluckyD),SeedFromHex(UnluckyZ),lEK,lDK);
  AssertEquals('Unlucky encapsulation key',UnluckyEKHash,HashHex(lEK));
  AssertEquals('Unlucky decapsulation key',UnluckyDKHash,HashHex(lDK));
  TMLKem768.EncapsulateWithSeed(lEK,SeedFromHex(UnluckyM),lCT,lSecret);
  AssertEquals('Unlucky ciphertext',UnluckyCTHash,HashHex(lCT));
  AssertEquals('Unlucky shared secret',UnluckyK,HexOf(@lSecret[0],32));
  TMLKem768.Decapsulate(lDK,lCT,lDecaps);
  AssertEquals('Unlucky decapsulated secret',UnluckyK,HexOf(@lDecaps[0],32));
end;


procedure TTestMLKem.TestStrcmp;

var
  lSecret: TMLKemSharedSecret;

begin
  TMLKem768.Decapsulate(HexStrToBytes(StrcmpDK),HexStrToBytes(StrcmpC),lSecret);
  AssertEquals('Implicit rejection secret of the strcmp ciphertext',StrcmpK,HexOf(@lSecret[0],32));
end;


procedure TTestMLKem.TestAccumulated;

var
  lRng, lAcc: TShake;
  lD, lZ, lM: TMLKemSeed;
  lEK, lDK, lCT, lRandomCT: TBytes;
  lSecret, lDecaps: TMLKemSharedSecret;
  I: Integer;

begin
  lRng.Init(shake128);
  lAcc.Init(shake128);
  lRandomCT:=nil;
  SetLength(lRandomCT,MLKem768CiphertextSize);
  for I:=1 to 10000 do
    begin
    lRng.Squeeze(@lD[0],SizeOf(lD));
    lRng.Squeeze(@lZ[0],SizeOf(lZ));
    lRng.Squeeze(@lM[0],SizeOf(lM));
    lRng.Squeeze(@lRandomCT[0],MLKem768CiphertextSize);
    TMLKem768.KeyPairFromSeed(lD,lZ,lEK,lDK);
    lAcc.Absorb(lEK);
    TMLKem768.EncapsulateWithSeed(lEK,lM,lCT,lSecret);
    lAcc.Absorb(lCT);
    lAcc.Absorb(@lSecret[0],SizeOf(lSecret));
    TMLKem768.Decapsulate(lDK,lCT,lDecaps);
    if not CompareMem(@lSecret[0],@lDecaps[0],SizeOf(lSecret)) then
      Fail(Format('Decapsulated secret differs in iteration %d',[I]));
    TMLKem768.Decapsulate(lDK,lRandomCT,lDecaps);
    lAcc.Absorb(@lDecaps[0],SizeOf(lDecaps));
    end;
  AssertEquals('Accumulated digest of 10 000 iterations',Accumulated10000,Hex(lAcc.Squeeze(32)));
end;


procedure TTestMLKem.TestRoundTrip;

var
  lEK, lDK, lCT, lPreviousEK: TBytes;
  lSecret, lDecaps: TMLKemSharedSecret;
  I: Integer;

begin
  lPreviousEK:=nil;
  for I:=1 to 20 do
    begin
    TMLKem768.GenerateKeyPair(lEK,lDK);
    AssertEquals('Encapsulation key size',MLKem768EncapsKeySize,Length(lEK));
    AssertEquals('Decapsulation key size',MLKem768DecapsKeySize,Length(lDK));
    AssertTrue('Generated encapsulation key is valid',TMLKem768.CheckEncapsKey(lEK));
    AssertFalse('Each generated key pair differs',(lPreviousEK<>nil) and (Hex(lPreviousEK)=Hex(lEK)));
    TMLKem768.Encapsulate(lEK,lCT,lSecret);
    AssertEquals('Ciphertext size',MLKem768CiphertextSize,Length(lCT));
    TMLKem768.Decapsulate(lDK,lCT,lDecaps);
    AssertEquals(Format('Round trip %d gives the same secret',[I]),HexOf(@lSecret[0],32),HexOf(@lDecaps[0],32));
    lPreviousEK:=lEK;
    end;
end;


procedure TTestMLKem.TestImplicitRejection;

var
  lEK, lDK, lCT, lInput: TBytes;
  lSecret, lDecaps: TMLKemSharedSecret;
  lPos: Integer;

begin
  TMLKem768.KeyPairFromSeed(SeedFromHex(Ref3Seed),SeedFromHex(Ref3Seed,32),lEK,lDK);
  TMLKem768.EncapsulateWithSeed(lEK,SeedFromHex(Ref3M),lCT,lSecret);
  for lPos in [0, 319, 320, 959, 960, 1087] do
    begin
    lCT[lPos]:=lCT[lPos] xor $80;
    TMLKem768.Decapsulate(lDK,lCT,lDecaps);
    lInput:=Concat(Copy(lDK,MLKem768DecapsKeySize-32,32),lCT);
    AssertEquals(Format('Ciphertext changed at byte %d gives SHAKE256(z || c)',[lPos]),
      Hex(TShake.Digest(shake256,lInput,32)),HexOf(@lDecaps[0],32));
    AssertFalse(Format('Ciphertext changed at byte %d does not give the shared secret',[lPos]),
      CompareMem(@lSecret[0],@lDecaps[0],32));
    lCT[lPos]:=lCT[lPos] xor $80;
    end;
  TMLKem768.Decapsulate(lDK,lCT,lDecaps);
  AssertEquals('Restored ciphertext gives the shared secret',HexOf(@lSecret[0],32),HexOf(@lDecaps[0],32));
end;


procedure TTestMLKem.TestModulus;

var
  lEK, lDK, lKey: TBytes;
  lPos, lPoly: Integer;
  lValue: Word;

begin
  TMLKem768.KeyPairFromSeed(SeedFromHex(Ref1Seed),SeedFromHex(Ref1Seed,32),lEK,lDK);
  for lPoly:=0 to 2 do
    for lPos in [0, 255] do
      for lValue in [Q, 4095] do
        begin
        lKey:=Copy(lEK);
        SetCoefficient(lKey,256*lPoly+lPos,lValue);
        AssertFalse(Format('Coefficient %d of polynomial %d set to %d is invalid',[lPos,lPoly,lValue]),
          TMLKem768.CheckEncapsKey(lKey));
        AssertTrue(Format('Encapsulation with coefficient %d of polynomial %d set to %d raises',
          [lPos,lPoly,lValue]),EncapsRaises(lKey));
        end;
  for lPos:=0 to 767 do
    begin
    lKey:=Copy(lEK);
    lValue:=Q+(lPos mod (4096-Q));
    SetCoefficient(lKey,lPos,lValue);
    AssertFalse(Format('Coefficient %d set to %d is invalid',[lPos,lValue]),TMLKem768.CheckEncapsKey(lKey));
    AssertTrue(Format('Encapsulation with coefficient %d set to %d raises',[lPos,lValue]),EncapsRaises(lKey));
    lKey:=Copy(lEK);
    SetCoefficient(lKey,lPos,Q-1);
    AssertTrue(Format('Coefficient %d set to q-1 is valid',[lPos]),TMLKem768.CheckEncapsKey(lKey));
    end;
  AssertTrue('Unchanged key is valid',TMLKem768.CheckEncapsKey(lEK));
end;


procedure TTestMLKem.TestSizes;

var
  lEK, lDK, lCT: TBytes;
  lSecret: TMLKemSharedSecret;

begin
  TMLKem768.KeyPairFromSeed(SeedFromHex(Ref2Seed),SeedFromHex(Ref2Seed,32),lEK,lDK);
  TMLKem768.EncapsulateWithSeed(lEK,SeedFromHex(Ref2M),lCT,lSecret);
  AssertFalse('Short encapsulation key is invalid',TMLKem768.CheckEncapsKey(Copy(lEK,0,1183)));
  AssertFalse('Empty encapsulation key is invalid',TMLKem768.CheckEncapsKey(nil));
  AssertTrue('Encapsulation with a short key raises',EncapsRaises(Copy(lEK,0,1183)));
  AssertTrue('Encapsulation with a long key raises',EncapsRaises(Concat(lEK,[0])));
  AssertTrue('Decapsulation with a short key raises',DecapsRaises(Copy(lDK,0,2399),lCT));
  AssertTrue('Decapsulation with a long key raises',DecapsRaises(Concat(lDK,[0]),lCT));
  AssertTrue('Decapsulation of a short ciphertext raises',DecapsRaises(lDK,Copy(lCT,0,1087)));
  AssertTrue('Decapsulation of a long ciphertext raises',DecapsRaises(lDK,Concat(lCT,[0])));
  AssertTrue('Decapsulation of an empty ciphertext raises',DecapsRaises(lDK,nil));
end;


procedure TTestMLKem.TestDecapsKeyHash;

var
  lEK, lDK, lCT: TBytes;
  lSecret: TMLKemSharedSecret;

begin
  TMLKem768.KeyPairFromSeed(SeedFromHex(Ref2Seed),SeedFromHex(Ref2Seed,32),lEK,lDK);
  TMLKem768.EncapsulateWithSeed(lEK,SeedFromHex(Ref2M),lCT,lSecret);
  lDK[1152]:=lDK[1152] xor 1;
  AssertTrue('Changed encapsulation key inside the decapsulation key raises',DecapsRaises(lDK,lCT));
  lDK[1152]:=lDK[1152] xor 1;
  lDK[2336]:=lDK[2336] xor 1;
  AssertTrue('Changed key hash inside the decapsulation key raises',DecapsRaises(lDK,lCT));
  lDK[2336]:=lDK[2336] xor 1;
  AssertFalse('Restored decapsulation key is accepted',DecapsRaises(lDK,lCT));
end;


procedure TTestMLKem.TestWipeKey;

var
  lEK, lDK, lAlias, lEmpty: TBytes;
  I: Integer;

begin
  TMLKem768.KeyPairFromSeed(SeedFromHex(Ref1Seed),SeedFromHex(Ref1Seed,32),lEK,lDK);
  lAlias:=lDK;
  TMLKem768.WipeKey(lDK);
  AssertTrue('Wiped key is nil',lDK=nil);
  AssertEquals('Other reference keeps the length',MLKem768DecapsKeySize,Length(lAlias));
  for I:=0 to Length(lAlias)-1 do
    AssertEquals(Format('Byte %d of the wiped key is zero',[I]),0,lAlias[I]);
  lEmpty:=nil;
  TMLKem768.WipeKey(lEmpty);
  AssertTrue('Wiping an empty key leaves it nil',lEmpty=nil);
end;


initialization
  RegisterTest(TTestMLKem);
end.
