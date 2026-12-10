#include <metal_stdlib>
using namespace metal;
struct volume_vertex_out {
  float4 position [[position]];
};
vertex volume_vertex_out volume_vertex(
    uint vid [[vertex_id]],
    device const float* buffer0 [[buffer(0)]],
    device const float* buffer1 [[buffer(1)]]) {
  volume_vertex_out o;
  uint sb=0u;
  uint r3=3u,r6=1u,r9=2u;
  float r12=as_type<float>(0x3f800000u);
  uint r4=(uint((long(vid)))*r3);
  float r5=buffer0[r4*1+0];
  float r8=buffer0[((r4+r6))*1+0];
  float r11=buffer0[((r4+r9))*1+0];
  float r21=fma(r12,(buffer1[r3*1+0]),(fma(r11,(buffer1[r9*1+0]),(fma(r8,(buffer1[r6*1+0]),((r5*(buffer1[(0u)*1+0]))))))));
  float r33=fma(r12,(buffer1[(7u)*1+0]),(fma(r11,(buffer1[(6u)*1+0]),(fma(r8,(buffer1[(5u)*1+0]),((r5*(buffer1[(4u)*1+0]))))))));
  float r45=fma(r12,(buffer1[(11u)*1+0]),(fma(r11,(buffer1[(10u)*1+0]),(fma(r8,(buffer1[(9u)*1+0]),((r5*(buffer1[(8u)*1+0]))))))));
  float r57=fma(r12,(buffer1[(15u)*1+0]),(fma(r11,(buffer1[(14u)*1+0]),(fma(r8,(buffer1[(13u)*1+0]),((r5*(buffer1[(12u)*1+0]))))))));
  o.position.x=r21;
  o.position.y=r33;
  o.position.z=r45;
  o.position.w=r57;
  return o;
}
fragment float4 volume_fragment(
    volume_vertex_out in [[stage_in]],
    texture2d<float> texture3 [[texture(3)]],
    sampler sampler4 [[sampler(4)]],
    texture2d<float> texture5 [[texture(5)]],
    device const float* buffer1 [[buffer(1)]],
    device const float* buffer2 [[buffer(2)]]) {
  float4 colour;
  uint sb=0u;
  float r10=as_type<float>(0x3f800000u),r17=as_type<float>(0x40000000u),r24=as_type<float>(0x0u),r74=as_type<float>(0x2b8cbcccu),r76=0.0f,r77=0.0f,r78=0.0f,r92=0.0f,r93=0.0f,r94=0.0f,r116=as_type<float>(0x3f800000u),r118=as_type<float>(0x0u);
  float r136=as_type<float>(0x437f0000u),r147=as_type<float>(0x43800000u),r154=0.0f,r156=as_type<float>(0x3f800000u),r206=0.0f,r207=0.0f,r208=0.0f,r209=0.0f,r220=0.0f,r222=0.0f,r275=0.0f,r276=0.0f;
  float r277=0.0f,r302=0.0f,r303=0.0f,r304=0.0f,r305=as_type<float>(0x0u),r311=0.0f,r333=0.0f,r338=0.0f,r339=0.0f,r347=0.0f,r348=0.0f,r355=0.0f;
  float r360=0.0f,r361=0.0f,r369=0.0f,r370=0.0f,r377=0.0f,r382=0.0f,r383=0.0f,r391=0.0f,r392=0.0f,r400=0.0f,r413=0.0f,r416=as_type<float>(0x0u);
  float r417=0.0f,r418=0.0f;
  uint r422=1u;
  float r423=0.0f;
  uint r424=512u;
  long r426=0;
  float r434=as_type<float>(0x3f000000u),r435=0.0f,r448=0.0f,r489=as_type<float>(0x3da2f983u);
  uint r496=0u;
  float r497=0.0f;
  uint r498=16u;
  long r500=0;
  float r505=0.0f,r506=as_type<float>(0x0u),r507=as_type<float>(0x3f800000u);
  int r508=0;
  float r509=0,r510=0,r511=0,r512=0,r513=0,r514=0,r1448=0.0f,r1452=as_type<float>(0x4020a3d7u),r1453=as_type<float>(0x3cf5c28fu),r1456=as_type<float>(0x401b851fu),r1457=as_type<float>(0x3f170a3du),r1459=as_type<float>(0x3e0f5c29u);
  float r1462=as_type<float>(0x0u),r1464=as_type<float>(0x3f800000u),r1466=as_type<float>(0x3ee8ba2eu),r1467=0.0f,r1476=0.0f,r1485=0.0f,r1490=0.0f,r1493=0.0f,r1495=0.0f,r1498=0.0f,r1499=0.0f,r1500=0.0f;
  float r1501=0.0f,r1502=0.0f,r1503=0.0f,r1504=0.0f,r1505=0.0f,r1506=0.0f,r1507=0.0f,r1508=0.0f;
  float r2=in.position.x;
  float r3=in.position.y;
  float r19=((((((max((buffer1[(105u)*1+0]),r10))==0.0f?0.0f:((r2-(buffer1[(103u)*1+0])))/(max((buffer1[(105u)*1+0]),r10))))*r17))-r10);
  float r23=(r10-(((((max((buffer1[(106u)*1+0]),r10))==0.0f?0.0f:((r3-(buffer1[(104u)*1+0])))/(max((buffer1[(106u)*1+0]),r10))))*r17)));
  float r27=buffer1[(51u)*1+0];
  float r29=buffer1[(50u)*1+0];
  float r34=fma(r23,(buffer1[(49u)*1+0]),((r19*(buffer1[(48u)*1+0]))));
  float r36=fma(r10,r27,(fma(r24,r29,r34)));
  float r39=buffer1[(55u)*1+0];
  float r41=buffer1[(54u)*1+0];
  float r46=fma(r23,(buffer1[(53u)*1+0]),((r19*(buffer1[(52u)*1+0]))));
  float r48=fma(r10,r39,(fma(r24,r41,r46)));
  float r51=buffer1[(59u)*1+0];
  float r53=buffer1[(58u)*1+0];
  float r58=fma(r23,(buffer1[(57u)*1+0]),((r19*(buffer1[(56u)*1+0]))));
  float r60=fma(r10,r51,(fma(r24,r53,r58)));
  float r63=buffer1[(63u)*1+0];
  float r65=buffer1[(62u)*1+0];
  float r70=fma(r23,(buffer1[(61u)*1+0]),((r19*(buffer1[(60u)*1+0]))));
  float r72=fma(r10,r63,(fma(r24,r65,r70)));
  float r75=((fabs(r72))>r74);
  if(r75!=0.0f) {
    r76=(r72==0.0f?0.0f:r36/r72);
    r77=(r72==0.0f?0.0f:r48/r72);
    r78=(r72==0.0f?0.0f:r60/r72);
  }
  float r79=(r75!=0.0f?r76:r36);
  float r80=(r75!=0.0f?r77:r48);
  float r81=(r75!=0.0f?r78:r60);
  float r83=fma(r10,r27,(fma(r10,r29,r34)));
  float r85=fma(r10,r39,(fma(r10,r41,r46)));
  float r87=fma(r10,r51,(fma(r10,r53,r58)));
  float r89=fma(r10,r63,(fma(r10,r65,r70)));
  float r91=((fabs(r89))>r74);
  if(r91!=0.0f) {
    r92=(r89==0.0f?0.0f:r83/r89);
    r93=(r89==0.0f?0.0f:r85/r89);
    r94=(r89==0.0f?0.0f:r87/r89);
  }
  float r98=(((r91!=0.0f?r92:r83))-r79);
  float r99=(((r91!=0.0f?r93:r85))-r80);
  float r100=(((r91!=0.0f?r94:r87))-r81);
  float r106=rsqrt(fabs((max((fma(r100,r100,(fma(r99,r99,((r98*r98)))))),(as_type<float>(0x179abe15u))))));
  float r107=(r98*r106);
  float r108=(r99*r106);
  float r109=(r100*r106);
  float r113=((buffer1[(90u)*1+0])>(as_type<float>(0x3f000000u)));
  if(r113!=0.0f) {
    long r124=long(floor(r2));
    float r125=floor(r2);
    float r127=min((float((max(r124,0L)))),(max((((buffer1[(107u)*1+0])-r116)),r118)));
    long r128=long(floor(r3));
    float r129=floor(r3);
    float r131=min((float((max(r128,0L)))),(max((((buffer1[(108u)*1+0])-r116)),r118)));
    float r137=((texture5.read(uint2(r127,r131)).x)*r136);
    long r138=long(round(r137));
    float r140=((texture5.read(uint2(r127,r131)).y)*r136);
    long r141=long(round(r140));
    float r142=round(r140);
    float r143=((texture5.read(uint2(r127,r131)).z)*r136);
    float r152=((as_type<float>(0x4b7fffffu))==0.0f?0.0f:(((fma((round(r137)),(as_type<float>(0x47800000u)),(float((r141*256L)))))+(round(r143))))/(as_type<float>(0x4b7fffffu)));
    r154=(r152<(as_type<float>(0x3f7fffefu)));
    if(r154!=0.0f) {
      float r167=fma(r156,(buffer1[(51u)*1+0]),(fma(r152,(buffer1[(50u)*1+0]),(fma(r23,(buffer1[(49u)*1+0]),((r19*(buffer1[(48u)*1+0]))))))));
      float r179=fma(r156,(buffer1[(55u)*1+0]),(fma(r152,(buffer1[(54u)*1+0]),(fma(r23,(buffer1[(53u)*1+0]),((r19*(buffer1[(52u)*1+0]))))))));
      float r191=fma(r156,(buffer1[(59u)*1+0]),(fma(r152,(buffer1[(58u)*1+0]),(fma(r23,(buffer1[(57u)*1+0]),((r19*(buffer1[(56u)*1+0]))))))));
      float r203=fma(r156,(buffer1[(63u)*1+0]),(fma(r152,(buffer1[(62u)*1+0]),(fma(r23,(buffer1[(61u)*1+0]),((r19*(buffer1[(60u)*1+0]))))))));
      r206=((fabs(r203))>(as_type<float>(0x2b8cbcccu)));
      if(r206!=0.0f) {
        r207=(r203==0.0f?0.0f:r167/r203);
        r208=(r203==0.0f?0.0f:r179/r203);
        r209=(r203==0.0f?0.0f:r191/r203);
      }
      r220=max((fma(((((r206!=0.0f?r209:r191))-r81)),r109,(fma(((((r206!=0.0f?r208:r179))-r80)),r108,((((((r206!=0.0f?r207:r167))-r79))*r107)))))),(as_type<float>(0x0u)));
    }
    r222=(r154!=0.0f?r220:(as_type<float>(0x7149f2cau)));
  }
  float r224=(r113!=0.0f?r222:(as_type<float>(0x7149f2cau)));
  float r227=buffer1[(35u)*1+0];
  float r229=buffer1[(34u)*1+0];
  float r231=buffer1[(33u)*1+0];
  float r232=buffer1[(32u)*1+0];
  float r236=fma(r10,r227,(fma(r81,r229,(fma(r80,r231,((r79*r232)))))));
  float r239=buffer1[(39u)*1+0];
  float r241=buffer1[(38u)*1+0];
  float r243=buffer1[(37u)*1+0];
  float r244=buffer1[(36u)*1+0];
  float r248=fma(r10,r239,(fma(r81,r241,(fma(r80,r243,((r79*r244)))))));
  float r251=buffer1[(43u)*1+0];
  float r253=buffer1[(42u)*1+0];
  float r255=buffer1[(41u)*1+0];
  float r256=buffer1[(40u)*1+0];
  float r260=fma(r10,r251,(fma(r81,r253,(fma(r80,r255,((r79*r256)))))));
  float r272=fma(r10,(buffer1[(47u)*1+0]),(fma(r81,(buffer1[(46u)*1+0]),(fma(r80,(buffer1[(45u)*1+0]),((r79*(buffer1[(44u)*1+0]))))))));
  float r274=((fabs(r272))>r74);
  if(r274!=0.0f) {
    r275=(r272==0.0f?0.0f:r236/r272);
    r276=(r272==0.0f?0.0f:r248/r272);
    r277=(r272==0.0f?0.0f:r260/r272);
  }
  float r278=(r274!=0.0f?r275:r236);
  float r279=(r274!=0.0f?r276:r248);
  float r280=(r274!=0.0f?r277:r260);
  float r284=fma(r24,r227,(fma(r109,r229,(fma(r108,r231,((r107*r232)))))));
  float r288=fma(r24,r239,(fma(r109,r241,(fma(r108,r243,((r107*r244)))))));
  float r292=fma(r24,r251,(fma(r109,r253,(fma(r108,r255,((r107*r256)))))));
  float r300=sqrt(fabs((fma(r292,r292,(fma(r288,r288,((r284*r284))))))));
  float r301=(r300>r74);
  if(r301!=0.0f) {
    r302=(r300==0.0f?0.0f:r284/r300);
    r303=(r300==0.0f?0.0f:r288/r300);
    r304=(r300==0.0f?0.0f:r292/r300);
  }
  float r307=(r301!=0.0f?r302:r305);
  float r308=(r301!=0.0f?r303:r305);
  float r309=(r301!=0.0f?r304:(as_type<float>(0xbf800000u)));
  if(r301!=0.0f) {
    r311=(r300==0.0f?0.0f:(as_type<float>(0x3f800000u))/r300);
  }
  float r315=buffer1[(64u)*1+0];
  float r317=buffer1[(65u)*1+0];
  float r319=buffer1[(66u)*1+0];
  float r326=(r315+(buffer1[(68u)*1+0]));
  float r327=(r317+(buffer1[(69u)*1+0]));
  float r328=(r319+(buffer1[(70u)*1+0]));
  float r330=((fabs(r307))<r74);
  if(r330!=0.0f) {
    r333=(((r278>=r315))!=0.0f&&((r278<=r326))!=0.0f);
    r338=(r333!=0.0f?(as_type<float>(0xf149f2cau)):(as_type<float>(0x3f800000u)));
    r339=(r333!=0.0f?(as_type<float>(0x7149f2cau)):(as_type<float>(0xbf800000u)));
  }
  if(r330==0.0f) {
    float r341=(r307==0.0f?0.0f:(as_type<float>(0x3f800000u))/r307);
    float r343=(((r315-r278))*r341);
    float r345=(((r326-r278))*r341);
    float r346=(r343<=r345);
    r347=(r346!=0.0f?r343:r345);
    r348=(r346!=0.0f?r345:r343);
  }
  float r352=((fabs(r308))<r74);
  if(r352!=0.0f) {
    r355=(((r279>=r317))!=0.0f&&((r279<=r327))!=0.0f);
    r360=(r355!=0.0f?(as_type<float>(0xf149f2cau)):(as_type<float>(0x3f800000u)));
    r361=(r355!=0.0f?(as_type<float>(0x7149f2cau)):(as_type<float>(0xbf800000u)));
  }
  if(r352==0.0f) {
    float r363=(r308==0.0f?0.0f:(as_type<float>(0x3f800000u))/r308);
    float r365=(((r317-r279))*r363);
    float r367=(((r327-r279))*r363);
    float r368=(r365<=r367);
    r369=(r368!=0.0f?r365:r367);
    r370=(r368!=0.0f?r367:r365);
  }
  float r374=((fabs(r309))<r74);
  if(r374!=0.0f) {
    r377=(((r280>=r319))!=0.0f&&((r280<=r328))!=0.0f);
    r382=(r377!=0.0f?(as_type<float>(0xf149f2cau)):(as_type<float>(0x3f800000u)));
    r383=(r377!=0.0f?(as_type<float>(0x7149f2cau)):(as_type<float>(0xbf800000u)));
  }
  if(r374==0.0f) {
    float r385=(r309==0.0f?0.0f:(as_type<float>(0x3f800000u))/r309);
    float r387=(((r319-r280))*r385);
    float r389=(((r328-r280))*r385);
    float r390=(r387<=r389);
    r391=(r390!=0.0f?r387:r389);
    r392=(r390!=0.0f?r389:r387);
  }
  float r397=max((max(((r330!=0.0f?r338:r347)),(max(((r352!=0.0f?r360:r369)),((r374!=0.0f?r382:r391)))))),r24);
  float r399=(r224<(as_type<float>(0x6fa18f08u)));
  if(r399!=0.0f) {
    r400=(r224*r300);
  }
  float r405=min((min(((r330!=0.0f?r339:r348)),(min(((r352!=0.0f?r361:r370)),((r374!=0.0f?r383:r392)))))),((r399!=0.0f?r400:(as_type<float>(0x7149f2cau)))));
  float r407=buffer1[(89u)*1+0];
  float r408=(r405<=r397);
  if(r408!=0.0f) {
    r413=(((r407>(as_type<float>(0x3f000000u))))!=0.0f&&((r407<(as_type<float>(0x3fc00000u))))!=0.0f);
    r417=(r413!=0.0f?(as_type<float>(0x3f800000u)):r416);
    r418=(r413!=0.0f?(as_type<float>(0x0u)):r416);
  }
  if(r408==0.0f) {
    long r421=long((buffer1[(79u)*1+0]));
    r423=(r421<long(r422)?1.0f:0.0f);
    if(r423==0.0f) {
      r426=(((r421>long(r424)?1.0f:0.0f))!=0.0f?long(r424):r421);
    }
    long r427=(r423!=0.0f?long(r422):r426);
    float r430=((float(r427))==0.0f?0.0f:((r405-r397))/(float(r427)));
    float r431=(r430*((r301!=0.0f?r311:(as_type<float>(0x3f800000u)))));
    r435=((buffer1[(91u)*1+0])>r434);
    if(r435!=0.0f) {
      float r441=((((as_type<float>(0x3d897143u))*r2))+(((as_type<float>(0x3bbf4590u))*r3)));
      long r442=long(floor(r441));
      float r445=((as_type<float>(0x4253ee82u))*((r441-(floor(r441)))));
      r448=(r445-(floor(r445)));
    }
    float r450=(r435!=0.0f?r448:(as_type<float>(0x3f000000u)));
    float r452=buffer1[(67u)*1+0];
    float r460=buffer1[(80u)*1+0];
    float r462=buffer1[(81u)*1+0];
    float r464=buffer1[(82u)*1+0];
    float r465=((buffer1[(76u)*1+0])+r460);
    float r466=((buffer1[(77u)*1+0])+r462);
    float r467=((buffer1[(78u)*1+0])+r464);
    float r469=buffer1[(71u)*1+0];
    float r471=buffer1[(84u)*1+0];
    float r473=buffer1[(85u)*1+0];
    float r475=buffer1[(86u)*1+0];
    float r477=buffer1[(87u)*1+0];
    float r479=buffer1[(88u)*1+0];
    float r482=((buffer1[(95u)*1+0])>r434);
    float r490=((buffer1[(96u)*1+0])*r489);
    float r491=((buffer1[(97u)*1+0])*r489);
    float r492=((buffer1[(98u)*1+0])*r489);
    long r495=long((buffer1[(75u)*1+0]));
    r497=(r495<long(r496)?1.0f:0.0f);
    if(r497==0.0f) {
      r500=(((r495>long(r498)?1.0f:0.0f))!=0.0f?long(r498):r495);
    }
    long r501=(r497!=0.0f?long(r496):r500);
    r505=(((r407>r434))!=0.0f&&((r407<(as_type<float>(0x3fc00000u))))!=0.0f);
    bool over508=r427>long(r496) && ulong(r427-long(r496))>4096uL;
    sb|=over508?1u:0u;
    r509=r506;
    r510=r506;
    r511=r506;
    r512=r507;
    r513=r507;
    r514=r507;
    for(r508=long(r496);r508<(over508?long(r496):r427);r508++){
  float r515=as_type<float>(0x3c23d70au),r520=0.0f,r556=as_type<float>(0x3f000000u),r558=as_type<float>(0x0u),r560=as_type<float>(0x3f800000u);
  uint r580=1u;
  float r582=0.0f;
  uint r583=1u;
  long r584=0;
  float r626=0.0f,r631=0.0f,r636=0.0f,r640=as_type<float>(0xbf800000u),r644=0.0f,r648=0.0f,r652=0.0f,r657=as_type<float>(0x3f800000u),r707=0.0f,r708=0.0f,r709=0.0f,r710=0.0f;
  uint r714=0u;
  int r715=0;
  float r716=0,r717=0,r718=0,r1362=as_type<float>(0xbf800000u),r1365=as_type<float>(0x3727c5acu),r1366=0.0f,r1370=0.0f,r1376=0.0f,r1381=0.0f,r1385=0.0f,r1391=0.0f,r1396=0.0f;
  float r1400=0.0f,r1406=0.0f,r1408=0.0f,r1409=0.0f,r1410=0.0f,r1411=0.0f,r1412=0.0f,r1413=0.0f,r1414=0.0f,r1415=0.0f,r1416=0.0f,r1417=0.0f;
  float r1418=0.0f,r1419=0.0f,r1420=0.0f,r1421=0.0f,r1422=0.0f,r1423=0.0f,r1424=0.0f,r1425=0.0f,r1426=0.0f,r1427=0.0f,r1428=0.0f,r1429=0.0f;
  float r1430=0.0f,r1431=0.0f;
  if(r408==0.0f) {
    r520=(((r512<r515))!=0.0f&&((((r513<r515))!=0.0f&&((r514<r515))!=0.0f))!=0.0f);
    if(r520==0.0f) {
      float r524=(r397+(((((float(r508))+r450))*r430)));
      float r525=fma(r524,r307,r278);
      float r526=fma(r524,r308,r279);
      float r527=fma(r524,r309,r280);
      float r541=buffer1[(72u)*1+0];
      float r543=buffer1[(73u)*1+0];
      float r545=buffer1[(74u)*1+0];
      long r548=long((buffer1[(99u)*1+0]));
      float r550=buffer1[(101u)*1+0];
      float r552=buffer1[(102u)*1+0];
      float r562=min((max((((((buffer1[(68u)*1+0])==0.0f?0.0f:((((r525-(buffer1[(64u)*1+0])))*r541))/(buffer1[(68u)*1+0])))-r556)),r558)),((r541-r560)));
      float r569=min((max((((((buffer1[(69u)*1+0])==0.0f?0.0f:((((r526-(buffer1[(65u)*1+0])))*r543))/(buffer1[(69u)*1+0])))-r556)),r558)),((r543-r560)));
      float r576=min((max((((((buffer1[(70u)*1+0])==0.0f?0.0f:((((r527-(buffer1[(66u)*1+0])))*r545))/(buffer1[(70u)*1+0])))-r556)),r558)),((r545-r560)));
      long r577=long(floor(r576));
      long r578=r577;
      long r579=long(r545);
      long r581=as_type<long>(ulong(r578)+ulong(long(r580)));
      r582=(r581<r579?1.0f:0.0f);
      if(r582==0.0f) {
        r584=as_type<long>(ulong(r579)-ulong(long(r583)));
      }
      long r585=(r582!=0.0f?r581:r584);
      float r587=(r576-(float(r578)));
      long r588=(r548==0||r548==-1?0:r578%r548);
      sb|=(r548==0)?2u:0u;
      long r590=(r548==0?0:r548==-1?as_type<long>(0ul-ulong(r578)):r578/r548);
      sb|=(r548==0)?2u:0u;
      long r592=(r548==0||r548==-1?0:r585%r548);
      sb|=(r548==0)?2u:0u;
      long r594=(r548==0?0:r548==-1?as_type<long>(0ul-ulong(r585)):r585/r548);
      sb|=(r548==0)?2u:0u;
      float r599=(r550==0.0f?0.0f:(((((((float(r588))*r541))+r562))+r556))/r550);
      float r603=(r552==0.0f?0.0f:(((((((float(r590))*r543))+r569))+r556))/r552);
      float r607=(r550==0.0f?0.0f:(((((((float(r592))*r541))+r562))+r556))/r550);
      float r611=(r552==0.0f?0.0f:(((((((float(r594))*r543))+r569))+r556))/r552);
      float r612=texture3.sample(sampler4,float2(r599,r603)).x;
      float r613=texture3.sample(sampler4,float2(r599,r603)).y;
      float r625=((max((fma(r587,(((texture3.sample(sampler4,float2(r607,r611)).x)-r612)),r612)),r558))*r452);
      r626=(r477>r558);
      if(r626!=0.0f) {
        r631=((max(((((r482!=0.0f?(fma(r587,(((texture3.sample(sampler4,float2(r607,r611)).y)-r613)),r613)):r625))-r479)),(as_type<float>(0x0u))))*r477);
      }
      float r633=(r626!=0.0f?r631:(as_type<float>(0x0u)));
      r636=(((r625<=r558))!=0.0f&&((r633<=r558))!=0.0f);
      if(r636==0.0f) {
        float r637=(r465*r625);
        float r638=(r466*r625);
        float r639=(r467*r625);
        if(r505!=0.0f) {
          r644=(r512*(exp(((((r640*r637))*r431)))));
          r648=(r513*(exp(((((r640*r638))*r431)))));
          r652=(r514*(exp(((((r640*r639))*r431)))));
        }
        if(r505==0.0f) {
          float r668=fma(r657,(buffer1[(19u)*1+0]),(fma(r527,(buffer1[(18u)*1+0]),(fma(r526,(buffer1[(17u)*1+0]),((r525*(buffer1[(16u)*1+0]))))))));
          float r680=fma(r657,(buffer1[(23u)*1+0]),(fma(r527,(buffer1[(22u)*1+0]),(fma(r526,(buffer1[(21u)*1+0]),((r525*(buffer1[(20u)*1+0]))))))));
          float r692=fma(r657,(buffer1[(27u)*1+0]),(fma(r527,(buffer1[(26u)*1+0]),(fma(r526,(buffer1[(25u)*1+0]),((r525*(buffer1[(24u)*1+0]))))))));
          float r704=fma(r657,(buffer1[(31u)*1+0]),(fma(r527,(buffer1[(30u)*1+0]),(fma(r526,(buffer1[(29u)*1+0]),((r525*(buffer1[(28u)*1+0]))))))));
          r707=((fabs(r704))>(as_type<float>(0x2b8cbcccu)));
          if(r707!=0.0f) {
            r708=(r704==0.0f?0.0f:r668/r704);
            r709=(r704==0.0f?0.0f:r680/r704);
            r710=(r704==0.0f?0.0f:r692/r704);
          }
          float r711=(r707!=0.0f?r708:r668);
          float r712=(r707!=0.0f?r709:r680);
          float r713=(r707!=0.0f?r710:r692);
          bool over715=r501>long(r714) && ulong(r501-long(r714))>4096uL;
          sb|=over715?1u:0u;
          r716=r490;
          r717=r491;
          r718=r492;
          for(r715=long(r714);r715<(over715?long(r714):r501);r715++){
  uint r719=20u,r724=8u,r727=1u,r732=2u;
  float r735=as_type<float>(0x3f000000u),r736=0.0f,r737=as_type<float>(0xbf800000u),r747=0.0f,r748=0.0f,r749=0.0f,r751=0.0f,r759=as_type<float>(0x0u),r760=0.0f,r761=0.0f,r762=0.0f,r763=0.0f;
  float r764=as_type<float>(0x0u),r765=0.0f,r766=0.0f,r767=0.0f,r768=as_type<float>(0x3fc00000u);
  uint r770=9u,r774=2u,r778=1u;
  float r784=0.0f,r785=0.0f,r788=as_type<float>(0xbf800000u),r810=0.0f;
  uint r811=13u;
  float r814=0.0f;
  uint r818=14u;
  float r821=0.0f,r823=0.0f,r824=0.0f,r826=0.0f;
  uint r827=9u,r830=1u,r833=2u;
  float r839=as_type<float>(0x179abe15u),r847=0.0f,r848=as_type<float>(0x0u),r850=as_type<float>(0x0u),r855=as_type<float>(0xbf800000u);
  uint r882=14u;
  float r892=as_type<float>(0x0u);
  uint r893=0u;
  int r894=0;
  float r895=0,r896=0,r897=0,r898=0,r985=0.0f,r990=0.0f,r997=0.0f,r998=0.0f,r999=0.0f,r1000=as_type<float>(0x0u),r1001=0.0f,r1002=0.0f;
  float r1003=0.0f;
  uint r1004=9u,r1007=1u,r1010=2u,r1013=12u,r1020=15u;
  float r1027=as_type<float>(0x0u);
  uint r1028=0u,r1029=0;
  float r1030=0,r1031=0,r1032=0,r1033=0,r1094=0.0f,r1099=0.0f,r1106=0.0f,r1107=0.0f,r1108=0.0f,r1109=as_type<float>(0x0u),r1110=0.0f,r1111=0.0f;
  float r1112=0.0f,r1113=0.0f,r1114=0.0f,r1115=0.0f,r1116=0.0f,r1117=0.0f,r1118=0.0f,r1119=0.0f,r1120=0.0f;
  uint r1125=4u;
  float r1136=as_type<float>(0x3f800000u);
  uint r1174=3u;
  float r1180=as_type<float>(0x0u),r1205=0.0f;
  uint r1206=1u,r1207=0u;
  float r1210=0.0f;
  uint r1211=1u,r1212=0u;
  float r1215=0.0f;
  uint r1216=1u,r1217=0u;
  float r1345=0.0f,r1346=0.0f,r1347=0.0f;
  if(r408==0.0f) {
    if(r520==0.0f) {
      if(r636==0.0f) {
        if(r505==0.0f) {
          uint r720=(uint(r715)*r719);
          uint r722=((128u)+r720);
          float r723=buffer1[r722*1+0];
          float r726=buffer1[((r722+r724))*1+0];
          uint r728=(r722+r727);
          float r729=buffer1[r728*1+0];
          float r731=buffer1[((r728+r727))*1+0];
          float r734=buffer1[((r728+r732))*1+0];
          r736=(r723<r735);
          if(r736!=0.0f) {
            float r738=(r729*r737);
            float r739=(r731*r737);
            float r740=(r734*r737);
            float r746=rsqrt(fabs((max((fma(r740,r740,(fma(r739,r739,((r738*r738)))))),(as_type<float>(0x179abe15u))))));
            r747=(r738*r746);
            r748=(r739*r746);
            r749=(r740*r746);
          }
          if(r736==0.0f) {
            r751=(r723<(as_type<float>(0x40200000u)));
            if(r751!=0.0f) {
              float r752=(r729-r711);
              float r753=(r731-r712);
              float r754=(r734-r713);
              float r758=sqrt(fabs((fma(r754,r754,(fma(r753,r753,((r752*r752))))))));
              r760=(r758>r759);
              if(r760!=0.0f) {
                r761=(r758==0.0f?0.0f:r752/r758);
                r762=(r758==0.0f?0.0f:r753/r758);
                r763=(r758==0.0f?0.0f:r754/r758);
              }
              r765=(r760!=0.0f?r761:r764);
              r766=(r760!=0.0f?r762:r764);
              r767=(r760!=0.0f?r763:r764);
              uint r772=(((r723<r768))!=0.0f?r770:(15u));
              uint r773=(r722+r772);
              float r783=fma((((buffer1[((r773+r774))*1+0])*r758)),r758,(fma((buffer1[((r773+r778))*1+0]),r758,(buffer1[r773*1+0]))));
              r784=(r783>r759);
              if(r784!=0.0f) {
                r785=(r783==0.0f?0.0f:r726/r783);
              }
              float r787=(r784!=0.0f?r785:(as_type<float>(0x0u)));
              uint r792=(r722+r770);
              float r793=buffer1[r792*1+0];
              float r795=buffer1[((r792+r778))*1+0];
              float r797=buffer1[((r792+r774))*1+0];
              float r803=rsqrt(fabs((max((fma(r797,r797,(fma(r795,r795,((r793*r793)))))),(as_type<float>(0x179abe15u))))));
              float r809=fma(((r767*r788)),((r797*r803)),(fma(((r766*r788)),((r795*r803)),((((r765*r788))*((r793*r803)))))));
              r810=(r723>=r768);
              if(r810!=0.0f) {
                r814=(r809<(buffer1[((r722+r811))*1+0]));
                if(r814==0.0f) {
                  r821=pow(fabs((max(r809,(as_type<float>(0x0u))))),(buffer1[((r722+r818))*1+0]));
                }
                r823=(r787*((r814!=0.0f?(as_type<float>(0x0u)):r821)));
              }
              r824=(r810!=0.0f?r823:r787);
            }
            if(r751==0.0f) {
              r826=(r723<(as_type<float>(0x40600000u)));
              if(r826!=0.0f) {
                uint r828=(r722+r827);
                float r829=buffer1[r828*1+0];
                float r832=buffer1[((r828+r830))*1+0];
                float r835=buffer1[((r828+r833))*1+0];
                float r841=rsqrt(fabs((max((fma(r835,r835,(fma(r832,r832,((r829*r829)))))),r839))));
                float r842=(r829*r841);
                float r843=(r832*r841);
                float r844=(r835*r841);
                r847=((fabs(r844))<(as_type<float>(0x3f7fbe77u)));
                float r852=(r847!=0.0f?r848:r850);
                float r853=(r847!=0.0f?r848:(as_type<float>(0x3f800000u)));
                float r854=(r847!=0.0f?(as_type<float>(0x3f800000u)):r850);
                float r858=fma(r853,r844,((r855*((r854*r843)))));
                float r861=fma(r854,r842,((r855*((r852*r844)))));
                float r864=fma(r852,r843,((r855*((r853*r842)))));
                float r869=rsqrt(fabs((max((fma(r864,r864,(fma(r861,r861,((r858*r858)))))),r839))));
                float r870=(r858*r869);
                float r871=(r861*r869);
                float r872=(r864*r869);
                float r875=fma(r843,r872,((r855*((r844*r871)))));
                float r878=fma(r844,r870,((r855*((r842*r872)))));
                float r881=fma(r842,r871,((r855*((r843*r870)))));
                long r886=long(round((sqrt(fabs((buffer1[((r722+r882))*1+0]))))));
                long r887=r886;
                long r889=(((r887<long(r830)?1.0f:0.0f))!=0.0f?long(r830):r887);
                long r890=as_type<long>(ulong(r889)*ulong(r889));
                float r891=float(r890);
                bool over894=r889>long(r893) && ulong(r889-long(r893))>4096uL;
                sb|=over894?1u:0u;
                r895=r892;
                r896=r892;
                r897=r892;
                r898=r892;
                for(r894=long(r893);r894<(over894?long(r893):r889);r894++){
  uint r899=0u;
  int r900=0;
  float r901=0,r902=0,r903=0,r904=0,r977=0.0f,r978=0.0f,r979=0.0f,r980=0.0f;
  if(r408==0.0f) {
    if(r520==0.0f) {
      if(r636==0.0f) {
        if(r505==0.0f) {
          if(r736==0.0f) {
            if(r751==0.0f) {
              if(r826!=0.0f) {
                bool over900=r889>long(r899) && ulong(r889-long(r899))>4096uL;
                sb|=over900?1u:0u;
                r901=r895;
                r902=r896;
                r903=r897;
                r904=r898;
                for(r900=long(r899);r900<(over900?long(r899):r889);r900++){
  float r906=as_type<float>(0x3f000000u);
  uint r915=12u,r919=13u;
  float r937=0.0f,r941=as_type<float>(0xbf800000u),r948=as_type<float>(0x0u);
  uint r950=15u,r952=2u,r956=1u;
  float r962=0.0f,r965=0.0f,r968=0.0f,r969=0.0f,r970=0.0f,r971=0.0f,r972=0.0f,r973=0.0f,r974=0.0f,r975=0.0f;
  if(r408==0.0f) {
    if(r520==0.0f) {
      if(r636==0.0f) {
        if(r505==0.0f) {
          if(r736==0.0f) {
            if(r751==0.0f) {
              if(r826!=0.0f) {
                float r908=float(r889);
                float r918=(((((r908==0.0f?0.0f:(((float(r900))+r906))/r908))-r906))*(buffer1[((r722+r915))*1+0]));
                float r922=(((((r908==0.0f?0.0f:(((float(r894))+r906))/r908))-r906))*(buffer1[((r722+r919))*1+0]));
                float r929=((fma(r922,r875,(fma(r918,r870,r729))))-r711);
                float r930=((fma(r922,r878,(fma(r918,r871,r731))))-r712);
                float r931=((fma(r922,r881,(fma(r918,r872,r734))))-r713);
                float r935=sqrt(fabs((fma(r931,r931,(fma(r930,r930,((r929*r929))))))));
                r937=(r935>(as_type<float>(0x0u)));
                if(r937!=0.0f) {
                  float r938=(r935==0.0f?0.0f:r929/r935);
                  float r939=(r935==0.0f?0.0f:r930/r935);
                  float r940=(r935==0.0f?0.0f:r931/r935);
                  uint r951=(r722+r950);
                  float r961=fma((((buffer1[((r951+r952))*1+0])*r935)),r935,(fma((buffer1[((r951+r956))*1+0]),r935,(buffer1[r951*1+0]))));
                  r962=(r961>r948);
                  if(r962!=0.0f) {
                    r965=(((r891*r961))==0.0f?0.0f:((r726*(max((fma(r844,((r940*r941)),(fma(r843,((r939*r941)),((r842*((r938*r941)))))))),r948))))/((r891*r961)));
                  }
                  float r967=(r962!=0.0f?r965:(as_type<float>(0x0u)));
                  r968=fma(r938,r967,r901);
                  r969=fma(r939,r967,r902);
                  r970=fma(r940,r967,r903);
                  r971=(r904+r967);
                }
                r972=(r937!=0.0f?r968:r901);
                r973=(r937!=0.0f?r969:r902);
                r974=(r937!=0.0f?r970:r903);
                r975=(r937!=0.0f?r971:r904);
              }
            }
          }
        }
      }
    }
  }
  float next900_0=r972;
  float next900_1=r973;
  float next900_2=r974;
  float next900_3=r975;
  r901=next900_0;
  r902=next900_1;
  r903=next900_2;
  r904=next900_3;
                }
                r977=r901;
                r978=r902;
                r979=r903;
                r980=r904;
              }
            }
          }
        }
      }
    }
  }
  float next894_0=r977;
  float next894_1=r978;
  float next894_2=r979;
  float next894_3=r980;
  r895=next894_0;
  r896=next894_1;
  r897=next894_2;
  r898=next894_3;
                }
                float r982=r895;
                float r983=r896;
                float r984=r897;
                r985=r898;
                r990=((sqrt(fabs((fma(r984,r984,(fma(r983,r983,((r982*r982)))))))))>r892);
                if(r990!=0.0f) {
                  float r996=rsqrt(fabs((max((fma(r984,r984,(fma(r983,r983,((r982*r982)))))),(as_type<float>(0x179abe15u))))));
                  r997=(r982*r996);
                  r998=(r983*r996);
                  r999=(r984*r996);
                }
                r1001=(r990!=0.0f?r997:r1000);
                r1002=(r990!=0.0f?r998:r1000);
                r1003=(r990!=0.0f?r999:r1000);
              }
              if(r826==0.0f) {
                uint r1005=(r722+r1004);
                float r1006=buffer1[r1005*1+0];
                float r1009=buffer1[((r1005+r1007))*1+0];
                float r1012=buffer1[((r1005+r1010))*1+0];
                uint r1014=(r722+r1013);
                float r1015=buffer1[r1014*1+0];
                float r1017=buffer1[((r1014+r1007))*1+0];
                float r1019=buffer1[((r1014+r1010))*1+0];
                uint r1021=(r722+r1020);
                float r1022=buffer1[r1021*1+0];
                float r1024=buffer1[((r1021+r1007))*1+0];
                float r1026=buffer1[((r1021+r1010))*1+0];
                bool over1029=long(r1010)>long(r1028) && ulong(long(r1010)-long(r1028))>4096uL;
                sb|=over1029?1u:0u;
                r1030=r1027;
                r1031=r1027;
                r1032=r1027;
                r1033=r1027;
                for(r1029=r1028;r1029<(over1029?r1028:r1010);r1029++){
  uint r1034=0u,r1035=2u,r1036=0;
  float r1037=0,r1038=0,r1039=0,r1040=0,r1086=0.0f,r1087=0.0f,r1088=0.0f,r1089=0.0f;
  if(r408==0.0f) {
    if(r520==0.0f) {
      if(r636==0.0f) {
        if(r505==0.0f) {
          if(r736==0.0f) {
            if(r751==0.0f) {
              if(r826==0.0f) {
                bool over1036=long(r1035)>long(r1034) && ulong(long(r1035)-long(r1034))>4096uL;
                sb|=over1036?1u:0u;
                r1037=r1030;
                r1038=r1031;
                r1039=r1032;
                r1040=r1033;
                for(r1036=r1034;r1036<(over1036?r1034:r1035);r1036++){
  float r1042=as_type<float>(0x3f000000u),r1059=0.0f,r1064=as_type<float>(0xbf800000u),r1077=0.0f,r1078=0.0f,r1079=0.0f,r1080=0.0f,r1081=0.0f,r1082=0.0f,r1083=0.0f,r1084=0.0f;
  if(r408==0.0f) {
    if(r520==0.0f) {
      if(r636==0.0f) {
        if(r505==0.0f) {
          if(r736==0.0f) {
            if(r751==0.0f) {
              if(r826==0.0f) {
                float r1043=((float(r1036))-r1042);
                float r1045=((float(r1029))-r1042);
                float r1052=((fma(r1045,r1015,(fma(r1043,r1006,r729))))-r711);
                float r1053=((fma(r1045,r1017,(fma(r1043,r1009,r731))))-r712);
                float r1054=((fma(r1045,r1019,(fma(r1043,r1012,r734))))-r713);
                float r1057=fma(r1054,r1054,(fma(r1053,r1053,((r1052*r1052)))));
                r1059=(r1057>(as_type<float>(0x0u)));
                if(r1059!=0.0f) {
                  float r1060=rsqrt(fabs(r1057));
                  float r1061=(r1052*r1060);
                  float r1062=(r1053*r1060);
                  float r1063=(r1054*r1060);
                  float r1076=((((as_type<float>(0x40800000u))*r1057))==0.0f?0.0f:((r726*(max((fma(r1026,((r1063*r1064)),(fma(r1024,((r1062*r1064)),((r1022*((r1061*r1064)))))))),(as_type<float>(0x0u))))))/(((as_type<float>(0x40800000u))*r1057)));
                  r1077=fma(r1061,r1076,r1037);
                  r1078=fma(r1062,r1076,r1038);
                  r1079=fma(r1063,r1076,r1039);
                  r1080=(r1040+r1076);
                }
                r1081=(r1059!=0.0f?r1077:r1037);
                r1082=(r1059!=0.0f?r1078:r1038);
                r1083=(r1059!=0.0f?r1079:r1039);
                r1084=(r1059!=0.0f?r1080:r1040);
              }
            }
          }
        }
      }
    }
  }
  float next1036_0=r1081;
  float next1036_1=r1082;
  float next1036_2=r1083;
  float next1036_3=r1084;
  r1037=next1036_0;
  r1038=next1036_1;
  r1039=next1036_2;
  r1040=next1036_3;
                }
                r1086=r1037;
                r1087=r1038;
                r1088=r1039;
                r1089=r1040;
              }
            }
          }
        }
      }
    }
  }
  float next1029_0=r1086;
  float next1029_1=r1087;
  float next1029_2=r1088;
  float next1029_3=r1089;
  r1030=next1029_0;
  r1031=next1029_1;
  r1032=next1029_2;
  r1033=next1029_3;
                }
                float r1091=r1030;
                float r1092=r1031;
                float r1093=r1032;
                r1094=r1033;
                r1099=((sqrt(fabs((fma(r1093,r1093,(fma(r1092,r1092,((r1091*r1091)))))))))>r1027);
                if(r1099!=0.0f) {
                  float r1105=rsqrt(fabs((max((fma(r1093,r1093,(fma(r1092,r1092,((r1091*r1091)))))),(as_type<float>(0x179abe15u))))));
                  r1106=(r1091*r1105);
                  r1107=(r1092*r1105);
                  r1108=(r1093*r1105);
                }
                r1110=(r1099!=0.0f?r1106:r1109);
                r1111=(r1099!=0.0f?r1107:r1109);
                r1112=(r1099!=0.0f?r1108:r1109);
              }
              r1113=(r826!=0.0f?r1001:r1110);
              r1114=(r826!=0.0f?r1002:r1111);
              r1115=(r826!=0.0f?r1003:r1112);
              r1116=(r826!=0.0f?r985:r1094);
            }
            r1117=(r751!=0.0f?r765:r1113);
            r1118=(r751!=0.0f?r766:r1114);
            r1119=(r751!=0.0f?r767:r1115);
            r1120=(r751!=0.0f?r824:r1116);
          }
          uint r1126=(r722+r1125);
          float r1135=(r469*r469);
          float r1143=max(((((r1136+r1135))-(((((as_type<float>(0x40000000u))*r469))*(fma(r109,((r736!=0.0f?r749:r1119)),(fma(r108,((r736!=0.0f?r748:r1118)),((r107*((r736!=0.0f?r747:r1117)))))))))))),(as_type<float>(0x358637bdu)));
          float r1163=buffer1[(72u)*1+0];
          float r1165=buffer1[(73u)*1+0];
          float r1167=buffer1[(74u)*1+0];
          long r1168=long(r1163);
          long r1169=long(r1165);
          long r1170=long(r1167);
          uint r1171=(uint(r1169)*uint(r1170));
          uint r1172=(uint(r1168)*r1171);
          uint r1175=(((uint(r715)*r1172))*r1174);
          float r1183=min((max((((((buffer1[(68u)*1+0])==0.0f?0.0f:((((r525-(buffer1[(64u)*1+0])))*r1163))/(buffer1[(68u)*1+0])))-r735)),r1180)),((r1163-r1136)));
          float r1190=min((max((((((buffer1[(69u)*1+0])==0.0f?0.0f:((((r526-(buffer1[(65u)*1+0])))*r1165))/(buffer1[(69u)*1+0])))-r735)),r1180)),((r1165-r1136)));
          float r1197=min((max((((((buffer1[(70u)*1+0])==0.0f?0.0f:((((r527-(buffer1[(66u)*1+0])))*r1167))/(buffer1[(70u)*1+0])))-r735)),r1180)),((r1167-r1136)));
          long r1198=long(floor(r1183));
          long r1199=r1198;
          long r1200=long(floor(r1190));
          long r1201=r1200;
          long r1202=long(floor(r1197));
          long r1203=r1202;
          long r1204=as_type<long>(ulong(r1199)+ulong(long(r727)));
          r1205=(r1204<r1168?1.0f:0.0f);
          if(r1205==0.0f) {
            r1207=(uint(r1168)-r1206);
          }
          uint r1208=(r1205!=0.0f?uint(r1204):r1207);
          long r1209=as_type<long>(ulong(r1201)+ulong(long(r727)));
          r1210=(r1209<r1169?1.0f:0.0f);
          if(r1210==0.0f) {
            r1212=(uint(r1169)-r1211);
          }
          uint r1213=(r1210!=0.0f?uint(r1209):r1212);
          long r1214=as_type<long>(ulong(r1203)+ulong(long(r727)));
          r1215=(r1214<r1170?1.0f:0.0f);
          if(r1215==0.0f) {
            r1217=(uint(r1170)-r1216);
          }
          uint r1218=(r1215!=0.0f?uint(r1214):r1217);
          float r1220=(r1183-(float(r1199)));
          float r1222=(r1190-(float(r1201)));
          float r1224=(r1197-(float(r1203)));
          uint r1225=(uint(r1169)*uint(r1203));
          uint r1226=(uint(r1201)+r1225);
          uint r1227=(uint(r1168)*r1226);
          uint r1229=(((uint(r1199)+r1227))*r1174);
          uint r1230=(r1175+r1229);
          float r1231=buffer2[r1230*1+0];
          float r1233=buffer2[((r1230+r727))*1+0];
          float r1235=buffer2[((r1230+r732))*1+0];
          uint r1237=(((r1208+r1227))*r1174);
          uint r1238=(r1175+r1237);
          float r1247=fma(r1220,(((buffer2[r1238*1+0])-r1231)),r1231);
          float r1248=fma(r1220,(((buffer2[((r1238+r727))*1+0])-r1233)),r1233);
          float r1249=fma(r1220,(((buffer2[((r1238+r732))*1+0])-r1235)),r1235);
          uint r1250=(r1213+r1225);
          uint r1251=(uint(r1168)*r1250);
          uint r1253=(((uint(r1199)+r1251))*r1174);
          uint r1254=(r1175+r1253);
          float r1255=buffer2[r1254*1+0];
          float r1257=buffer2[((r1254+r727))*1+0];
          float r1259=buffer2[((r1254+r732))*1+0];
          uint r1261=(((r1208+r1251))*r1174);
          uint r1262=(r1175+r1261);
          uint r1274=(uint(r1169)*r1218);
          uint r1275=(uint(r1201)+r1274);
          uint r1276=(uint(r1168)*r1275);
          uint r1278=(((uint(r1199)+r1276))*r1174);
          uint r1279=(r1175+r1278);
          float r1280=buffer2[r1279*1+0];
          float r1282=buffer2[((r1279+r727))*1+0];
          float r1284=buffer2[((r1279+r732))*1+0];
          uint r1286=(((r1208+r1276))*r1174);
          uint r1287=(r1175+r1286);
          float r1296=fma(r1220,(((buffer2[r1287*1+0])-r1280)),r1280);
          float r1297=fma(r1220,(((buffer2[((r1287+r727))*1+0])-r1282)),r1282);
          float r1298=fma(r1220,(((buffer2[((r1287+r732))*1+0])-r1284)),r1284);
          uint r1299=(r1213+r1274);
          uint r1300=(uint(r1168)*r1299);
          uint r1302=(((uint(r1199)+r1300))*r1174);
          uint r1303=(r1175+r1302);
          float r1304=buffer2[r1303*1+0];
          float r1306=buffer2[((r1303+r727))*1+0];
          float r1308=buffer2[((r1303+r732))*1+0];
          uint r1310=(((r1208+r1300))*r1174);
          uint r1311=(r1175+r1310);
          float r1326=fma(r1222,(((fma(r1220,(((buffer2[r1262*1+0])-r1255)),r1255))-r1247)),r1247);
          float r1327=fma(r1222,(((fma(r1220,(((buffer2[((r1262+r727))*1+0])-r1257)),r1257))-r1248)),r1248);
          float r1328=fma(r1222,(((fma(r1220,(((buffer2[((r1262+r732))*1+0])-r1259)),r1259))-r1249)),r1249);
          float r1341=(((r736!=0.0f?r726:r1120))*(((((((as_type<float>(0x41490fdbu))*r1143))*(sqrt(fabs(r1143)))))==0.0f?0.0f:((r1136-r1135))/(((((as_type<float>(0x41490fdbu))*r1143))*(sqrt(fabs(r1143))))))));
          r1345=fma((((buffer1[r1126*1+0])*(fma(r1224,(((fma(r1222,(((fma(r1220,(((buffer2[r1311*1+0])-r1304)),r1304))-r1296)),r1296))-r1326)),r1326)))),r1341,r716);
          r1346=fma((((buffer1[((r1126+r727))*1+0])*(fma(r1224,(((fma(r1222,(((fma(r1220,(((buffer2[((r1311+r727))*1+0])-r1306)),r1306))-r1297)),r1297))-r1327)),r1327)))),r1341,r717);
          r1347=fma((((buffer1[((r1126+r732))*1+0])*(fma(r1224,(((fma(r1222,(((fma(r1220,(((buffer2[((r1311+r732))*1+0])-r1308)),r1308))-r1298)),r1298))-r1328)),r1328)))),r1341,r718);
        }
      }
    }
  }
  float next715_0=r1345;
  float next715_1=r1346;
  float next715_2=r1347;
  r716=next715_0;
  r717=next715_1;
  r718=next715_2;
          }
          float r1358=(((r471*r633))+((((r460*r625))*(r716))));
          float r1359=(((r473*r633))+((((r462*r625))*(r717))));
          float r1360=(((r475*r633))+((((r464*r625))*(r718))));
          float r1361=(r637*r431);
          float r1364=exp(((r1362*r1361)));
          r1366=(r1361>r1365);
          if(r1366!=0.0f) {
            r1370=(r637==0.0f?0.0f:((r1358*(((as_type<float>(0x3f800000u))-r1364))))/r637);
          }
          if(r1366==0.0f) {
            r1376=(((r1358*r431))*(((as_type<float>(0x3f800000u))-(((as_type<float>(0x3f000000u))*r1361)))));
          }
          float r1378=(r638*r431);
          float r1380=exp(((r1362*r1378)));
          r1381=(r1378>r1365);
          if(r1381!=0.0f) {
            r1385=(r638==0.0f?0.0f:((r1359*(((as_type<float>(0x3f800000u))-r1380))))/r638);
          }
          if(r1381==0.0f) {
            r1391=(((r1359*r431))*(((as_type<float>(0x3f800000u))-(((as_type<float>(0x3f000000u))*r1378)))));
          }
          float r1393=(r639*r431);
          float r1395=exp(((r1362*r1393)));
          r1396=(r1393>r1365);
          if(r1396!=0.0f) {
            r1400=(r639==0.0f?0.0f:((r1360*(((as_type<float>(0x3f800000u))-r1395))))/r639);
          }
          if(r1396==0.0f) {
            r1406=(((r1360*r431))*(((as_type<float>(0x3f800000u))-(((as_type<float>(0x3f000000u))*r1393)))));
          }
          r1408=fma(r512,((r1366!=0.0f?r1370:r1376)),r509);
          r1409=fma(r513,((r1381!=0.0f?r1385:r1391)),r510);
          r1410=fma(r514,((r1396!=0.0f?r1400:r1406)),r511);
          r1411=(r512*r1364);
          r1412=(r513*r1380);
          r1413=(r514*r1395);
        }
        r1414=(r505!=0.0f?r509:r1408);
        r1415=(r505!=0.0f?r510:r1409);
        r1416=(r505!=0.0f?r511:r1410);
        r1417=(r505!=0.0f?r644:r1411);
        r1418=(r505!=0.0f?r648:r1412);
        r1419=(r505!=0.0f?r652:r1413);
      }
      r1420=(r636!=0.0f?r509:r1414);
      r1421=(r636!=0.0f?r510:r1415);
      r1422=(r636!=0.0f?r511:r1416);
      r1423=(r636!=0.0f?r512:r1417);
      r1424=(r636!=0.0f?r513:r1418);
      r1425=(r636!=0.0f?r514:r1419);
    }
    r1426=(r520!=0.0f?r509:r1420);
    r1427=(r520!=0.0f?r510:r1421);
    r1428=(r520!=0.0f?r511:r1422);
    r1429=(r520!=0.0f?r512:r1423);
    r1430=(r520!=0.0f?r513:r1424);
    r1431=(r520!=0.0f?r514:r1425);
  }
  float next508_0=r1426;
  float next508_1=r1427;
  float next508_2=r1428;
  float next508_3=r1429;
  float next508_4=r1430;
  float next508_5=r1431;
  r509=next508_0;
  r510=next508_1;
  r511=next508_2;
  r512=next508_3;
  r513=next508_4;
  r514=next508_5;
    }
    float r1433=r509;
    float r1434=r510;
    float r1435=r511;
    float r1436=r512;
    float r1437=r513;
    float r1438=r514;
    float r1445=min((max(((r507-(((as_type<float>(0x40400000u))==0.0f?0.0f:((((r1436+r1437))+r1438))/(as_type<float>(0x40400000u)))))),r506)),r507);
    r1448=((buffer1[(109u)*1+0])>r434);
    if(r1448!=0.0f) {
      float r1450=buffer1[(110u)*1+0];
      float r1451=(r1433*r1450);
      r1467=pow(fabs((min((max((((fma(r1451,(fma(r1456,r1451,r1457)),r1459))==0.0f?0.0f:((r1451*(fma(r1452,r1451,r1453))))/(fma(r1451,(fma(r1456,r1451,r1457)),r1459)))),r1462)),r1464))),r1466);
      float r1468=(r1434*r1450);
      r1476=pow(fabs((min((max((((fma(r1468,(fma(r1456,r1468,r1457)),r1459))==0.0f?0.0f:((r1468*(fma(r1452,r1468,r1453))))/(fma(r1468,(fma(r1456,r1468,r1457)),r1459)))),r1462)),r1464))),r1466);
      float r1477=(r1435*r1450);
      r1485=pow(fabs((min((max((((fma(r1477,(fma(r1456,r1477,r1457)),r1459))==0.0f?0.0f:((r1477*(fma(r1452,r1477,r1453))))/(fma(r1477,(fma(r1456,r1477,r1457)),r1459)))),r1462)),r1464))),r1466);
    }
    float r1486=(r1448!=0.0f?r1467:r1433);
    float r1487=(r1448!=0.0f?r1476:r1434);
    float r1488=(r1448!=0.0f?r1485:r1435);
    if(r505==0.0f) {
      r1490=(r407>(as_type<float>(0x3fc00000u)));
      if(r1490==0.0f) {
        r1493=(r1445>(as_type<float>(0x3727c5acu)));
        if(r1493!=0.0f) {
          r1495=(r1445==0.0f?0.0f:(as_type<float>(0x3f800000u))/r1445);
        }
        float r1497=(r1493!=0.0f?r1495:(as_type<float>(0x0u)));
        r1498=(r1486*r1497);
        r1499=(r1487*r1497);
        r1500=(r1488*r1497);
      }
      r1501=(r1490!=0.0f?r1486:r1498);
      r1502=(r1490!=0.0f?r1487:r1499);
      r1503=(r1490!=0.0f?r1488:r1500);
      r1504=(r1490!=0.0f?(as_type<float>(0x0u)):r1445);
    }
    r1505=(r505!=0.0f?r1436:r1501);
    r1506=(r505!=0.0f?r1437:r1502);
    r1507=(r505!=0.0f?r1438:r1503);
    r1508=(r505!=0.0f?r1445:r1504);
  }
  float r1509=(r408!=0.0f?r417:r1505);
  float r1510=(r408!=0.0f?r417:r1506);
  float r1511=(r408!=0.0f?r417:r1507);
  float r1512=(r408!=0.0f?r418:r1508);
  colour.x=r1509;
  colour.y=r1510;
  colour.z=r1511;
  colour.w=r1512;
  return colour;
}
