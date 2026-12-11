#include <metal_stdlib>
using namespace metal;
struct scene3_vertex_out {
  float4 position [[position]];
  float4 color;
  float2 uv;
  float3 world;
  float3 normal;
};
vertex scene3_vertex_out scene3_vertex(
    uint vid [[vertex_id]],
    uint iid [[instance_id]],
    device const float* buffer0 [[buffer(0)]],
    device const float* buffer1 [[buffer(1)]],
    device const float* buffer2 [[buffer(2)]],
    device const float* buffer3 [[buffer(3)]],
    device const float* buffer4 [[buffer(4)]],
    device const uint* buffer5 [[buffer(5)]]) {
  scene3_vertex_out o;
  uint sb=0u;
  float r9=as_type<float>(0x3f000000u);
  uint r11=3u,r16=1u,r19=2u;
  float r22=as_type<float>(0x3f800000u),r26=0.0f,r27=0.0f;
  uint r28=1u;
  float r30=0.0f;
  uint r31=2u;
  float r33=0.0f,r35=as_type<float>(0x0u),r37=0.0f,r38=0.0f,r39=0.0f,r40=0.0f;
  uint r41=3u;
  float r43=0.0f;
  uint r44=4u;
  float r46=0.0f;
  uint r47=5u;
  float r49=0.0f;
  uint r59=48u,r61=3u,r64=2u,r67=1u;
  float r74=0.0f;
  uint r75=4u;
  float r87=0.0f;
  uint r88=8u;
  float r100=0.0f;
  uint r101=12u;
  float r113=0.0f,r125=0.0f,r137=0.0f,r149=0.0f,r161=0.0f;
  uint r166=16u;
  float r178=0.0f,r190=0.0f,r202=0.0f,r226=0.0f,r238=0.0f,r250=0.0f;
  uint r267=32u;
  float r279=0.0f,r291=0.0f,r303=0.0f,r327=0.0f,r339=0.0f,r351=0.0f;
  uint r373=0u;
  float r375=as_type<float>(0x3f800000u),r377=0.0f,r379=as_type<float>(0x3f800000u),r380=as_type<float>(0x0u),r383=as_type<float>(0x43800000u),r385=as_type<float>(0x437f0000u),r387=as_type<float>(0x3f000000u),r393=0.0f;
  uint r394=1u;
  long r395=0;
  float r400=0.0f;
  uint r401=1u;
  long r402=0;
  uint r404=24u,r406=1u;
  float r418=0.0f;
  uint r419=1u;
  long r420=0;
  float r425=0.0f;
  uint r426=1u;
  long r427=0;
  uint r429=16u,r431=2u;
  float r443=0.0f;
  uint r444=1u;
  long r445=0;
  float r450=0.0f;
  uint r451=1u;
  long r452=0;
  uint r454=8u;
  float r457=0.0f;
  uint r458=3u;
  float r469=as_type<float>(0x3f000000u),r475=0.0f;
  uint r476=1u;
  long r477=0;
  float r482=0.0f;
  uint r483=1u;
  long r484=0,r485=0;
  uint r486=255u;
  float r494=0.0f,r498=0.0f,r502=0.0f,r505=0.0f;
  uint r507=24u,r509=255u;
  float r512=as_type<float>(0x437f0000u),r513=0.0f;
  uint r514=16u;
  float r518=0.0f;
  uint r519=8u;
  float r523=0.0f,r526=0.0f,r527=0.0f,r528=0.0f,r529=0.0f,r530=0.0f,r537=as_type<float>(0x0u);
  uint r538=1u;
  float r540=0.0f;
  uint r541=2u;
  float r543=0.0f;
  long r0=long(vid);
  float r10=((buffer2[(79u)*1+0])>r9);
  uint r13=(r10!=0.0f?r11:(6u));
  uint r14=(uint(r0)*r13);
  float r15=buffer0[r14*1+0];
  float r18=buffer0[((r14+r16))*1+0];
  float r21=buffer0[((r14+r19))*1+0];
  if(r10!=0.0f) {
    r26=((buffer2[(80u)*1+0])>(as_type<float>(0x3f000000u)));
    if(r26!=0.0f) {
      r27=buffer1[r14*1+0];
      r30=buffer1[((r14+r28))*1+0];
      r33=buffer1[((r14+r31))*1+0];
    }
    r37=(r26!=0.0f?r27:r35);
    r38=(r26!=0.0f?r30:r35);
    r39=(r26!=0.0f?r33:(as_type<float>(0x3f800000u)));
    r40=(r26!=0.0f?(as_type<float>(0x0u)):r35);
  }
  if(r10==0.0f) {
    r43=buffer0[((r14+r41))*1+0];
    r46=buffer0[((r14+r44))*1+0];
    r49=buffer0[((r14+r47))*1+0];
  }
  float r51=(r10!=0.0f?r37:r43);
  float r52=(r10!=0.0f?r38:r46);
  float r53=(r10!=0.0f?r39:r49);
  float r54=(r10!=0.0f?r40:(as_type<float>(0x0u)));
  float r57=((buffer2[(83u)*1+0])>r9);
  uint r60=(uint((long(iid)))*r59);
  if(r57!=0.0f) {
    r74=fma(r22,(buffer3[((r60+r61))*1+0]),(fma(r21,(buffer3[((r60+r64))*1+0]),(fma(r18,(buffer3[((r60+r67))*1+0]),((r15*(buffer3[r60*1+0]))))))));
    uint r76=(r60+r75);
    r87=fma(r22,(buffer3[((r76+r61))*1+0]),(fma(r21,(buffer3[((r76+r64))*1+0]),(fma(r18,(buffer3[((r76+r67))*1+0]),((r15*(buffer3[r76*1+0]))))))));
    uint r89=(r60+r88);
    r100=fma(r22,(buffer3[((r89+r61))*1+0]),(fma(r21,(buffer3[((r89+r64))*1+0]),(fma(r18,(buffer3[((r89+r67))*1+0]),((r15*(buffer3[r89*1+0]))))))));
    uint r102=(r60+r101);
    r113=fma(r22,(buffer3[((r102+r61))*1+0]),(fma(r21,(buffer3[((r102+r64))*1+0]),(fma(r18,(buffer3[((r102+r67))*1+0]),((r15*(buffer3[r102*1+0]))))))));
  }
  if(r57==0.0f) {
    r125=fma(r22,(buffer2[(3u)*1+0]),(fma(r21,(buffer2[(2u)*1+0]),(fma(r18,(buffer2[(1u)*1+0]),((r15*(buffer2[(0u)*1+0]))))))));
    r137=fma(r22,(buffer2[(7u)*1+0]),(fma(r21,(buffer2[(6u)*1+0]),(fma(r18,(buffer2[(5u)*1+0]),((r15*(buffer2[(4u)*1+0]))))))));
    r149=fma(r22,(buffer2[(11u)*1+0]),(fma(r21,(buffer2[(10u)*1+0]),(fma(r18,(buffer2[(9u)*1+0]),((r15*(buffer2[(8u)*1+0]))))))));
    r161=fma(r22,(buffer2[(15u)*1+0]),(fma(r21,(buffer2[(14u)*1+0]),(fma(r18,(buffer2[(13u)*1+0]),((r15*(buffer2[(12u)*1+0]))))))));
  }
  float r162=(r57!=0.0f?r74:r125);
  float r163=(r57!=0.0f?r87:r137);
  float r164=(r57!=0.0f?r100:r149);
  float r165=(r57!=0.0f?r113:r161);
  if(r57!=0.0f) {
    uint r167=(r60+r166);
    r178=fma(r22,(buffer3[((r167+r61))*1+0]),(fma(r21,(buffer3[((r167+r64))*1+0]),(fma(r18,(buffer3[((r167+r67))*1+0]),((r15*(buffer3[r167*1+0]))))))));
    uint r179=(r167+r75);
    r190=fma(r22,(buffer3[((r179+r61))*1+0]),(fma(r21,(buffer3[((r179+r64))*1+0]),(fma(r18,(buffer3[((r179+r67))*1+0]),((r15*(buffer3[r179*1+0]))))))));
    uint r191=(r167+r88);
    r202=fma(r22,(buffer3[((r191+r61))*1+0]),(fma(r21,(buffer3[((r191+r64))*1+0]),(fma(r18,(buffer3[((r191+r67))*1+0]),((r15*(buffer3[r191*1+0]))))))));
  }
  if(r57==0.0f) {
    r226=fma(r22,(buffer2[(19u)*1+0]),(fma(r21,(buffer2[(18u)*1+0]),(fma(r18,(buffer2[(17u)*1+0]),((r15*(buffer2[(16u)*1+0]))))))));
    r238=fma(r22,(buffer2[(23u)*1+0]),(fma(r21,(buffer2[(22u)*1+0]),(fma(r18,(buffer2[(21u)*1+0]),((r15*(buffer2[(20u)*1+0]))))))));
    r250=fma(r22,(buffer2[(27u)*1+0]),(fma(r21,(buffer2[(26u)*1+0]),(fma(r18,(buffer2[(25u)*1+0]),((r15*(buffer2[(24u)*1+0]))))))));
  }
  float r263=(r57!=0.0f?r178:r226);
  float r264=(r57!=0.0f?r190:r238);
  float r265=(r57!=0.0f?r202:r250);
  if(r57!=0.0f) {
    uint r268=(r60+r267);
    r279=fma(r54,(buffer3[((r268+r61))*1+0]),(fma(r53,(buffer3[((r268+r64))*1+0]),(fma(r52,(buffer3[((r268+r67))*1+0]),((r51*(buffer3[r268*1+0]))))))));
    uint r280=(r268+r75);
    r291=fma(r54,(buffer3[((r280+r61))*1+0]),(fma(r53,(buffer3[((r280+r64))*1+0]),(fma(r52,(buffer3[((r280+r67))*1+0]),((r51*(buffer3[r280*1+0]))))))));
    uint r292=(r268+r88);
    r303=fma(r54,(buffer3[((r292+r61))*1+0]),(fma(r53,(buffer3[((r292+r64))*1+0]),(fma(r52,(buffer3[((r292+r67))*1+0]),((r51*(buffer3[r292*1+0]))))))));
  }
  if(r57==0.0f) {
    r327=fma(r54,(buffer2[(35u)*1+0]),(fma(r53,(buffer2[(34u)*1+0]),(fma(r52,(buffer2[(33u)*1+0]),((r51*(buffer2[(32u)*1+0]))))))));
    r339=fma(r54,(buffer2[(39u)*1+0]),(fma(r53,(buffer2[(38u)*1+0]),(fma(r52,(buffer2[(37u)*1+0]),((r51*(buffer2[(36u)*1+0]))))))));
    r351=fma(r54,(buffer2[(43u)*1+0]),(fma(r53,(buffer2[(42u)*1+0]),(fma(r52,(buffer2[(41u)*1+0]),((r51*(buffer2[(40u)*1+0]))))))));
  }
  float r364=(r57!=0.0f?r279:r327);
  float r365=(r57!=0.0f?r291:r339);
  float r366=(r57!=0.0f?r303:r351);
  uint r368=(uint(r0)*r11);
  long r371=long((buffer2[(81u)*1+0]));
  uint r372=(uint(r0)*uint(r371));
  float r374=(r371<long(r373)?1.0f:0.0f);
  if(r374==0.0f) {
    r377=(r371>long((0u))?1.0f:0.0f);
    if(r377!=0.0f) {
      float r382=min(r379,(max(r380,(buffer4[r372*1+0]))));
      float r384=(r382*r383);
      float r388=(((r382*r385))+r387);
      long r389=long(floor(r388));
      r393=(((r384-(((floor(r388))-r387))))<r382);
      if(r393!=0.0f) {
        r395=as_type<long>(ulong(r389)-ulong(long(r394)));
      }
      long r396=(r393!=0.0f?r395:r389);
      r400=(((r384-(((float(r396))+r387))))>=r382);
      if(r400!=0.0f) {
        r402=as_type<long>(ulong(r396)+ulong(long(r401)));
      }
      long r405=as_type<long>(ulong(((r400!=0.0f?r402:r396)))<<(long(r404)&63));
      sb|=(r404>63u)?4u:0u;
      float r410=min(r379,(max(r380,(buffer4[((r372+r406))*1+0]))));
      float r411=(r410*r383);
      float r413=(((r410*r385))+r387);
      long r414=long(floor(r413));
      r418=(((r411-(((floor(r413))-r387))))<r410);
      if(r418!=0.0f) {
        r420=as_type<long>(ulong(r414)-ulong(long(r419)));
      }
      long r421=(r418!=0.0f?r420:r414);
      r425=(((r411-(((float(r421))+r387))))>=r410);
      if(r425!=0.0f) {
        r427=as_type<long>(ulong(r421)+ulong(long(r426)));
      }
      long r430=as_type<long>(ulong(((r425!=0.0f?r427:r421)))<<(long(r429)&63));
      sb|=(r429>63u)?4u:0u;
      float r435=min(r379,(max(r380,(buffer4[((r372+r431))*1+0]))));
      float r436=(r435*r383);
      float r438=(((r435*r385))+r387);
      long r439=long(floor(r438));
      r443=(((r436-(((floor(r438))-r387))))<r435);
      if(r443!=0.0f) {
        r445=as_type<long>(ulong(r439)-ulong(long(r444)));
      }
      long r446=(r443!=0.0f?r445:r439);
      r450=(((r436-(((float(r446))+r387))))>=r435);
      if(r450!=0.0f) {
        r452=as_type<long>(ulong(r446)+ulong(long(r451)));
      }
      long r455=as_type<long>(ulong(((r450!=0.0f?r452:r446)))<<(long(r454)&63));
      sb|=(r454>63u)?4u:0u;
      r457=(r371==long((4u))?1.0f:0.0f);
      if(r457!=0.0f) {
        float r464=min((as_type<float>(0x3f800000u)),(max((as_type<float>(0x0u)),(buffer4[((r372+r458))*1+0]))));
        float r466=(r464*(as_type<float>(0x43800000u)));
        float r470=(((r464*(as_type<float>(0x437f0000u))))+r469);
        long r471=long(floor(r470));
        r475=(((r466-(((floor(r470))-r469))))<r464);
        if(r475!=0.0f) {
          r477=as_type<long>(ulong(r471)-ulong(long(r476)));
        }
        long r478=(r475!=0.0f?r477:r471);
        r482=(((r466-(((float(r478))+r469))))>=r464);
        if(r482!=0.0f) {
          r484=as_type<long>(ulong(r478)+ulong(long(r483)));
        }
        r485=(r482!=0.0f?r484:r478);
      }
      long r487=(r457!=0.0f?r485:long(r486));
      long r488=(r455|r487);
      long r489=(r430|r488);
      long r490=(r405|r489);
      long r491=as_type<long>(ulong(r490)>>(long(r404)&63));
      sb|=(r404>63u)?4u:0u;
      r494=(r385==0.0f?0.0f:(float(((uint(r491)&r486))))/r385);
      long r495=as_type<long>(ulong(r490)>>(long(r429)&63));
      sb|=(r429>63u)?4u:0u;
      r498=(r385==0.0f?0.0f:(float(((uint(r495)&r486))))/r385);
      long r499=as_type<long>(ulong(r490)>>(long(r454)&63));
      sb|=(r454>63u)?4u:0u;
      r502=(r385==0.0f?0.0f:(float(((uint(r499)&r486))))/r385);
      r505=(r385==0.0f?0.0f:(float(((uint(r490)&r486))))/r385);
    }
    if(r377==0.0f) {
      long r506=long(buffer5[r368*1+0]);
      long r508=as_type<long>(ulong(r506)>>(long(r507)&63));
      sb|=(r507>63u)?4u:0u;
      r513=(r512==0.0f?0.0f:(float(((uint(r508)&r509))))/r512);
      long r515=as_type<long>(ulong(r506)>>(long(r514)&63));
      sb|=(r514>63u)?4u:0u;
      r518=(r512==0.0f?0.0f:(float(((uint(r515)&r509))))/r512);
      long r520=as_type<long>(ulong(r506)>>(long(r519)&63));
      sb|=(r519>63u)?4u:0u;
      r523=(r512==0.0f?0.0f:(float(((uint(r520)&r509))))/r512);
      r526=(r512==0.0f?0.0f:(float(((uint(r506)&r509))))/r512);
    }
    r527=(r377!=0.0f?r494:r513);
    r528=(r377!=0.0f?r498:r518);
    r529=(r377!=0.0f?r502:r523);
    r530=(r377!=0.0f?r505:r526);
  }
  float r531=(r374!=0.0f?r375:r527);
  float r532=(r374!=0.0f?r375:r528);
  float r533=(r374!=0.0f?r375:r529);
  float r534=(r374!=0.0f?r375:r530);
  float r536=(((r371==long(r373)?1.0f:0.0f))==0.0f);
  if(r536==0.0f) {
    r540=buffer4[((r368+r538))*1+0];
    r543=buffer4[((r368+r541))*1+0];
  }
  float r544=(r536!=0.0f?r537:r540);
  float r545=(r536!=0.0f?r537:r543);
  float r549=rsqrt(fabs((fma(r366,r366,(fma(r365,r365,((r364*r364))))))));
  float r550=(r364*r549);
  float r551=(r365*r549);
  float r552=(r366*r549);
  o.position.x=r162;
  o.position.y=r163;
  o.position.z=r164;
  o.position.w=r165;
  o.color.x=r531;
  o.color.y=r532;
  o.color.z=r533;
  o.color.w=r534;
  o.uv.x=r544;
  o.uv.y=r545;
  o.world.x=r263;
  o.world.y=r264;
  o.world.z=r265;
  o.normal.x=r550;
  o.normal.y=r551;
  o.normal.z=r552;
  return o;
}
fragment float4 world_fragment(
    scene3_vertex_out in [[stage_in]],
    bool front [[front_facing]],
    texture2d<float> texture7 [[texture(7)]],
    sampler sampler8 [[sampler(8)]],
    texture2d<float> texture9 [[texture(9)]],
    sampler sampler10 [[sampler(10)]],
    texture2d<float> texture11 [[texture(11)]],
    sampler sampler12 [[sampler(12)]],
    texture2d<float> texture13 [[texture(13)]],
    device const float* buffer2 [[buffer(2)]],
    device const float* buffer6 [[buffer(6)]]) {
  float4 colour;
  uint sb=0u;
  float r22=as_type<float>(0x3f800000u),r23=0.0f,r24=0.0f,r25=0.0f,r26=0.0f,r42=as_type<float>(0x0u),r43=as_type<float>(0x3f800000u),r118=as_type<float>(0x3f000000u),r119=0.0f,r121=0.0f,r123=0.0f,r125=0.0f;
  float r126=as_type<float>(0xbf800000u),r139=0.0f,r140=0.0f,r141=0.0f,r149=as_type<float>(0x4020a3d7u),r150=as_type<float>(0x3cf5c28fu),r157=as_type<float>(0x401b851fu),r158=as_type<float>(0x3f170a3du),r162=as_type<float>(0x3e0f5c29u),r175=as_type<float>(0x3ee8ba2eu),r179=as_type<float>(0x437f0000u),r183=0.0f;
  float r187=0.0f,r191=0.0f,r195=0.0f,r202=0.0f,r203=0.0f,r204=0.0f,r214=as_type<float>(0x3f000000u),r218=0.0f,r219=as_type<float>(0xbf800000u),r220=0.0f,r221=0.0f,r222=0.0f;
  float r251=as_type<float>(0x400ccccdu),r257=as_type<float>(0x3cf5c28fu),r269=0.0f,r270=as_type<float>(0xbf800000u),r271=as_type<float>(0x3f800000u),r277=as_type<float>(0x3f851eb8u),r284=0.0f,r288=0.0f,r297=as_type<float>(0x3e4ccccdu),r299=as_type<float>(0x0u),r321=as_type<float>(0x40490fdbu),r330=0.0f;
  float r340=0.0f,r341=0.0f,r342=0.0f;
  uint r349=0u;
  float r355=as_type<float>(0x3e906ec1u),r365=as_type<float>(0x3efa2a2cu),r396=as_type<float>(0x3f8bd89du);
  uint r464=64u;
  float r492=0.0f,r493=as_type<float>(0x3f800000u),r545=as_type<float>(0x3f000000u),r553=as_type<float>(0x0u),r555=0.0f,r556=as_type<float>(0x0u),r560=as_type<float>(0x3f800000u),r568=0.0f,r569=0.0f,r587=as_type<float>(0x0u),r589=as_type<float>(0x3f800000u);
  uint r615=2u,r617=1u,r619=0u;
  int r620=0;
  float r621=0,r688=0.0f,r691=0.0f,r705=as_type<float>(0x38d1b717u),r722=0.0f,r724=0.0f,r731=as_type<float>(0x40490fdbu),r772=0.0f,r773=0.0f,r774=0.0f;
  int r783=0;
  float r784=0,r785=0,r786=0,r1509=as_type<float>(0x4020a3d7u),r1516=as_type<float>(0x401b851fu),r1517=as_type<float>(0x3f170a3du),r1521=as_type<float>(0x3e0f5c29u),r1534=as_type<float>(0x3ee8ba2eu),r1538=as_type<float>(0x437f0000u),r1542=0.0f,r1546=0.0f,r1550=0.0f;
  float r1551=0.0f,r1552=0.0f,r1553=0.0f,r1554=0.0f;
  float r15=buffer6[(27u)*1+0];
  float r17=buffer2[(75u)*1+0];
  float r19=(r17<(as_type<float>(0xbf000000u)));
  float r21=(r17<(as_type<float>(0xbfc00000u)));
  if(r21==0.0f) {
    r23=texture7.sample(sampler8,float2((in.uv.x),(in.uv.y))).x;
    r24=texture7.sample(sampler8,float2((in.uv.x),(in.uv.y))).y;
    r25=texture7.sample(sampler8,float2((in.uv.x),(in.uv.y))).z;
    r26=texture7.sample(sampler8,float2((in.uv.x),(in.uv.y))).w;
  }
  float r31=((in.color.x)*((r21!=0.0f?r22:r23)));
  float r32=((in.color.y)*((r21!=0.0f?r22:r24)));
  float r33=((in.color.z)*((r21!=0.0f?r22:r25)));
  float r41=((buffer2[(76u)*1+0])>(as_type<float>(0x3fc00000u)));
  if(r41!=0.0f) {
    float r46=buffer2[(87u)*1+0];
    float r48=buffer2[(86u)*1+0];
    float r53=fma((in.world.y),(buffer2[(85u)*1+0]),(((in.world.x)*(buffer2[(84u)*1+0]))));
    float r58=buffer2[(91u)*1+0];
    float r60=buffer2[(90u)*1+0];
    float r65=fma((in.world.y),(buffer2[(89u)*1+0]),(((in.world.x)*(buffer2[(88u)*1+0]))));
    float r70=buffer2[(95u)*1+0];
    float r72=buffer2[(94u)*1+0];
    float r77=fma((in.world.y),(buffer2[(93u)*1+0]),(((in.world.x)*(buffer2[(92u)*1+0]))));
    float r82=buffer2[(99u)*1+0];
    float r84=buffer2[(98u)*1+0];
    float r89=fma((in.world.y),(buffer2[(97u)*1+0]),(((in.world.x)*(buffer2[(96u)*1+0]))));
    float r91=fma(r43,r82,(fma(r42,r84,r89)));
    float r99=fma(r43,r82,(fma(r43,r84,r89)));
    float r106=(((r99==0.0f?0.0f:(fma(r43,r46,(fma(r43,r48,r53))))/r99))-((r91==0.0f?0.0f:(fma(r43,r46,(fma(r42,r48,r53))))/r91)));
    float r107=(((r99==0.0f?0.0f:(fma(r43,r58,(fma(r43,r60,r65))))/r99))-((r91==0.0f?0.0f:(fma(r43,r58,(fma(r42,r60,r65))))/r91)));
    float r108=(((r99==0.0f?0.0f:(fma(r43,r70,(fma(r43,r72,r77))))/r99))-((r91==0.0f?0.0f:(fma(r43,r70,(fma(r42,r72,r77))))/r91)));
    float r112=rsqrt(fabs((fma(r108,r108,(fma(r107,r107,((r106*r106))))))));
    r119=((buffer6[(35u)*1+0])>r118);
    if(r119!=0.0f) {
      r121=buffer6[(36u)*1+0];
      r123=buffer6[(37u)*1+0];
      r125=buffer6[(38u)*1+0];
    }
    if(r119==0.0f) {
      float r132=((((as_type<float>(0x40c90fdbu))==0.0f?0.0f:(atan2(((r106*r112)),((((r108*r112))*r126))))/(as_type<float>(0x40c90fdbu))))+(as_type<float>(0x3f000000u)));
      float r138=((as_type<float>(0x40490fdbu))==0.0f?0.0f:((fabs((min((max(((r107*r112)),r126)),(as_type<float>(0x3f800000u)))))>1.0f?as_type<float>(0x7fc00000u):acos((min((max(((r107*r112)),r126)),(as_type<float>(0x3f800000u)))))))/(as_type<float>(0x40490fdbu)));
      r139=texture7.sample(sampler8,float2(r132,r138)).x;
      r140=texture7.sample(sampler8,float2(r132,r138)).y;
      r141=texture7.sample(sampler8,float2(r132,r138)).z;
    }
    float r146=(((r119!=0.0f?r121:r139))*r15);
    float r147=(((r119!=0.0f?r123:r140))*r15);
    float r148=(((r119!=0.0f?r125:r141))*r15);
    float r180=fma((pow(fabs((min((max((((fma(r146,(fma(r157,r146,r158)),r162))==0.0f?0.0f:((r146*(fma(r149,r146,r150))))/(fma(r146,(fma(r157,r146,r158)),r162)))),r42)),r43))),r175)),r179,r118);
    long r181=long(r180);
    r183=(r179==0.0f?0.0f:(trunc(r180))/r179);
    float r184=fma((pow(fabs((min((max((((fma(r147,(fma(r157,r147,r158)),r162))==0.0f?0.0f:((r147*(fma(r149,r147,r150))))/(fma(r147,(fma(r157,r147,r158)),r162)))),r42)),r43))),r175)),r179,r118);
    long r185=long(r184);
    r187=(r179==0.0f?0.0f:(trunc(r184))/r179);
    float r188=fma((pow(fabs((min((max((((fma(r148,(fma(r157,r148,r158)),r162))==0.0f?0.0f:((r148*(fma(r149,r148,r150))))/(fma(r148,(fma(r157,r148,r158)),r162)))),r42)),r43))),r175)),r179,r118);
    long r189=long(r188);
    r191=(r179==0.0f?0.0f:(trunc(r188))/r179);
  }
  if(r41==0.0f) {
    r195=((buffer2[(76u)*1+0])>(as_type<float>(0x3f000000u)));
    if(r195!=0.0f) {
      r202=((buffer2[(64u)*1+0])*r31);
      r203=((buffer2[(65u)*1+0])*r32);
      r204=((buffer2[(66u)*1+0])*r33);
    }
    if(r195==0.0f) {
      float r208=rsqrt(fabs((fma((in.normal.z),(in.normal.z),(fma((in.normal.y),(in.normal.y),(((in.normal.x)*(in.normal.x)))))))));
      float r209=((in.normal.x)*r208);
      float r210=((in.normal.y)*r208);
      float r211=((in.normal.z)*r208);
      r218=((((buffer2[(74u)*1+0])>r214))!=0.0f&&((((front?1.0f:0.0f))==0.0f))!=0.0f);
      if(r218!=0.0f) {
        r220=(r209*r219);
        r221=(r210*r219);
        r222=(r211*r219);
      }
      float r223=(r218!=0.0f?r220:r209);
      float r224=(r218!=0.0f?r221:r210);
      float r225=(r218!=0.0f?r222:r211);
      float r232=((buffer2[(48u)*1+0])-(in.world.x));
      float r233=((buffer2[(49u)*1+0])-(in.world.y));
      float r234=((buffer2[(50u)*1+0])-(in.world.z));
      float r238=rsqrt(fabs((fma(r234,r234,(fma(r233,r233,((r232*r232))))))));
      float r239=(r232*r238);
      float r240=(r233*r238);
      float r241=(r234*r238);
      float r252=pow(fabs((((buffer2[(56u)*1+0])*r31))),r251);
      float r253=pow(fabs((((buffer2[(57u)*1+0])*r32))),r251);
      float r254=pow(fabs((((buffer2[(58u)*1+0])*r33))),r251);
      float r256=buffer2[(77u)*1+0];
      float r258=max(r256,r257);
      float r259=(r258*r258);
      float r260=(r259*r259);
      float r262=buffer2[(78u)*1+0];
      float r267=max((fma(r225,r241,(fma(r224,r240,((r223*r239)))))),(as_type<float>(0x38d1b717u)));
      r269=(((r19==0.0f))==0.0f);
      float r272=fma(r258,r270,r271);
      if(r269!=0.0f) {
        r284=exp((((as_type<float>(0xc0cdd645u))*r267)));
      }
      if(r269==0.0f) {
        r288=pow(fabs((as_type<float>(0x40000000u))),(((as_type<float>(0xc1147ae1u))*r267)));
      }
      float r292=fma((min(((r272*r272)),((r269!=0.0f?r284:r288)))),r272,(fma(r258,(as_type<float>(0xbce147aeu)),(as_type<float>(0x3d2e147bu)))));
      float r296=fma(r262,(fma((as_type<float>(0xbf851eb8u)),r292,(fma(r258,(as_type<float>(0xbf126e98u)),r277)))),(fma(r277,r292,(fma(r258,(as_type<float>(0x3cb43958u)),(as_type<float>(0xbd23d70au)))))));
      float r301=min((max(((r297==0.0f?0.0f:r256/r297)),r299)),r271);
      float r302=(r239*r270);
      float r303=(r240*r270);
      float r304=(r241*r270);
      float r309=((as_type<float>(0xc0000000u))*(fma(r225,r304,(fma(r224,r303,((r223*r302)))))));
      float r317=((((as_type<float>(0x40c90fdbu))==0.0f?0.0f:(atan2((fma(r309,r223,r302)),(((fma(r309,r225,r304))*r270))))/(as_type<float>(0x40c90fdbu))))+r214);
      float r322=(r321==0.0f?0.0f:((fabs((min((max((fma(r309,r224,r303)),r270)),r271)))>1.0f?as_type<float>(0x7fc00000u):acos((min((max((fma(r309,r224,r303)),r270)),r271)))))/r321);
      float r325=((max(r258,r297))*(as_type<float>(0x40a00000u)));
      float r326=texture9.sample(sampler10,float2(r317,r322),level(r325)).x;
      float r327=texture9.sample(sampler10,float2(r317,r322),level(r325)).y;
      float r328=texture9.sample(sampler10,float2(r317,r322),level(r325)).z;
      r330=(r301<r271);
      if(r330!=0.0f) {
        float r331=texture11.sample(sampler12,float2(r317,r322)).x;
        float r332=texture11.sample(sampler12,float2(r317,r322)).y;
        float r333=texture11.sample(sampler12,float2(r317,r322)).z;
        float r336=((as_type<float>(0xbf800000u))*r301);
        r340=fma(r301,r326,(fma(r336,r331,r331)));
        r341=fma(r301,r327,(fma(r336,r332,r332)));
        r342=fma(r301,r328,(fma(r336,r333,r333)));
      }
      float r366=(r365*r224);
      float r376=(r365*r225);
      float r386=(r365*r223);
      float r397=(r396*r223);
      float r398=(r397*r224);
      float r409=(((r396*r224))*r225);
      float r423=((as_type<float>(0x3ea17b0fu))*(fma((((as_type<float>(0x40400000u))*r225)),r225,r270)));
      float r433=(r397*r225);
      float r447=((as_type<float>(0x3f0bd89du))*(fma(r223,r223,((r270*((r224*r224)))))));
      float r457=(r271-r296);
      float r476=((fma(((((r321==0.0f?0.0f:r252/r321))*(max((fma((buffer6[(24u)*1+0]),r447,(fma((buffer6[(21u)*1+0]),r433,(fma((buffer6[(18u)*1+0]),r423,(fma((buffer6[(15u)*1+0]),r409,(fma((buffer6[(12u)*1+0]),r398,(fma((buffer6[(9u)*1+0]),r386,(fma((buffer6[(6u)*1+0]),r376,(fma((buffer6[(3u)*1+0]),r366,(fma((buffer6[r349*1+0]),r355,r299)))))))))))))))))),r299)))),r457,((((r330!=0.0f?r340:r326))*r296))))+(pow(fabs((((buffer2[r464*1+0])*r31))),r251)));
      float r477=((fma(((((r321==0.0f?0.0f:r253/r321))*(max((fma((buffer6[(25u)*1+0]),r447,(fma((buffer6[(22u)*1+0]),r433,(fma((buffer6[(19u)*1+0]),r423,(fma((buffer6[(16u)*1+0]),r409,(fma((buffer6[(13u)*1+0]),r398,(fma((buffer6[(10u)*1+0]),r386,(fma((buffer6[(7u)*1+0]),r376,(fma((buffer6[(4u)*1+0]),r366,(fma((buffer6[(1u)*1+0]),r355,r299)))))))))))))))))),r299)))),r457,((((r330!=0.0f?r341:r327))*r296))))+(pow(fabs((((buffer2[(65u)*1+0])*r32))),r251)));
      float r478=((fma(((((r321==0.0f?0.0f:r254/r321))*(max((fma((buffer6[(26u)*1+0]),r447,(fma((buffer6[(23u)*1+0]),r433,(fma((buffer6[(20u)*1+0]),r423,(fma((buffer6[(17u)*1+0]),r409,(fma((buffer6[(14u)*1+0]),r398,(fma((buffer6[(11u)*1+0]),r386,(fma((buffer6[(8u)*1+0]),r376,(fma((buffer6[(5u)*1+0]),r366,(fma((buffer6[(2u)*1+0]),r355,r299)))))))))))))))))),r299)))),r457,((((r330!=0.0f?r342:r328))*r296))))+(pow(fabs((((buffer2[(66u)*1+0])*r33))),r251)));
      float r480=buffer6[(28u)*1+0];
      float r482=buffer6[(29u)*1+0];
      float r484=buffer6[(30u)*1+0];
      float r487=fma(r225,r484,(fma(r224,r482,((r223*r480)))));
      r492=((((buffer6[(31u)*1+0])>r214))!=0.0f&&((r487>r299))!=0.0f);
      if(r492!=0.0f) {
        float r541=fma(r493,(buffer6[(55u)*1+0]),(fma((in.world.z),(buffer6[(54u)*1+0]),(fma((in.world.y),(buffer6[(53u)*1+0]),(((in.world.x)*(buffer6[(52u)*1+0]))))))));
        float r544=(r541==0.0f?0.0f:(fma(r493,(buffer6[(51u)*1+0]),(fma((in.world.z),(buffer6[(50u)*1+0]),(fma((in.world.y),(buffer6[(49u)*1+0]),(((in.world.x)*(buffer6[(48u)*1+0])))))))))/r541);
        float r546=fma(((r541==0.0f?0.0f:(fma(r493,(buffer6[(43u)*1+0]),(fma((in.world.z),(buffer6[(42u)*1+0]),(fma((in.world.y),(buffer6[(41u)*1+0]),(((in.world.x)*(buffer6[(40u)*1+0])))))))))/r541)),r545,r545);
        float r549=fma((((as_type<float>(0xbf800000u))*((r541==0.0f?0.0f:(fma(r493,(buffer6[(47u)*1+0]),(fma((in.world.z),(buffer6[(46u)*1+0]),(fma((in.world.y),(buffer6[(45u)*1+0]),(((in.world.x)*(buffer6[(44u)*1+0])))))))))/r541)))),r545,r545);
        r555=((((buffer6[(39u)*1+0])<r545))!=0.0f||((r541<=r553))!=0.0f);
        if(r555==0.0f) {
          r568=(((((((r546<r556))!=0.0f||((r549<r556))!=0.0f))!=0.0f||((((r546>r560))!=0.0f||((r549>r560))!=0.0f))!=0.0f))!=0.0f||((((r544<r556))!=0.0f||((r544>r560))!=0.0f))!=0.0f);
        }
        r569=(r555!=0.0f||r568!=0.0f);
        if(r569==0.0f) {
          float r574=rsqrt(fabs((fma((in.normal.z),(in.normal.z),(fma((in.normal.y),(in.normal.y),(((in.normal.x)*(in.normal.x)))))))));
          float r597=(r544-(fma((buffer6[(57u)*1+0]),((r589-(min((max((fma((((in.normal.z)*r574)),(buffer6[(30u)*1+0]),(fma((((in.normal.y)*r574)),(buffer6[(29u)*1+0]),(((((in.normal.x)*r574))*(buffer6[(28u)*1+0]))))))),r587)),r589)))),(buffer6[(56u)*1+0]))));
          float r599=buffer6[(60u)*1+0];
          long r600=long(r599);
          float r602=buffer6[(61u)*1+0];
          long r603=long(r602);
          long r606=long((buffer6[(59u)*1+0]));
          long r609=long(floor(((r546*(trunc(r599))))));
          long r610=r609;
          long r613=long(floor(((r549*(trunc(r602))))));
          long r614=r613;
          long r618=as_type<long>(ulong((as_type<long>(ulong(r606)*ulong(long(r615)))))+ulong(long(r617)));
          bool over620=r618>long(r619) && ulong(r618-long(r619))>4096uL;
          sb|=over620?1u:0u;
          r621=r587;
          for(r620=long(r619);r620<(over620?long(r619):r618);r620++){
  uint r622=0u;
  int r623=0;
  float r624=0,r678=0.0f;
  if(r41==0.0f) {
    if(r195==0.0f) {
      if(r492!=0.0f) {
        if(r569==0.0f) {
          bool over623=r618>long(r622) && ulong(r618-long(r622))>4096uL;
          sb|=over623?1u:0u;
          r624=r621;
          for(r623=long(r622);r623<(over623?long(r622):r618);r623++){
  uint r629=0u;
  float r636=0.0f,r641=0.0f,r648=as_type<float>(0x437f0000u),r659=as_type<float>(0x43800000u),r664=0.0f,r669=0.0f,r671=0.0f,r674=0.0f,r676=0.0f;
  if(r41==0.0f) {
    if(r195==0.0f) {
      if(r492!=0.0f) {
        if(r569==0.0f) {
          long r625=as_type<long>(ulong(r623)-ulong(r606));
          long r626=as_type<long>(ulong(r610)+ulong(r625));
          long r627=as_type<long>(ulong(r620)-ulong(r606));
          long r628=as_type<long>(ulong(r614)+ulong(r627));
          r636=(((((r626<long(r629)?1.0f:0.0f))!=0.0f||((r628<long(r629)?1.0f:0.0f))!=0.0f))!=0.0f||((((r626>=r600?1.0f:0.0f))!=0.0f||((r628>=r603?1.0f:0.0f))!=0.0f))!=0.0f);
          if(r636==0.0f) {
            r641=((buffer6[(39u)*1+0])>(as_type<float>(0x3fc00000u)));
            if(r641!=0.0f) {
              float r642=float(r626);
              float r643=float(r628);
              float r649=((texture13.read(uint2(r642,r643)).x)*r648);
              long r650=long(round(r649));
              float r652=((texture13.read(uint2(r642,r643)).y)*r648);
              long r653=long(round(r652));
              float r654=round(r652);
              float r655=((texture13.read(uint2(r642,r643)).z)*r648);
              r664=((as_type<float>(0x4b7fffffu))==0.0f?0.0f:(((fma((round(r649)),(as_type<float>(0x47800000u)),(float((r653*256L)))))+(round(r655))))/(as_type<float>(0x4b7fffffu)));
            }
            if(r641==0.0f) {
              uint r666=(((uint(r628)*uint(r600)))+uint(r626));
              r669=buffer6[(((64u)+r666))*1+0];
            }
            r671=(r597<=((r641!=0.0f?r664:r669)));
            r674=(r671!=0.0f?(as_type<float>(0x3f800000u)):(as_type<float>(0x0u)));
          }
          r676=(r624+((r636!=0.0f?(as_type<float>(0x3f800000u)):r674)));
        }
      }
    }
  }
  float next623_0=r676;
  r624=next623_0;
          }
          r678=r624;
        }
      }
    }
  }
  float next620_0=r678;
  r621=next620_0;
          }
          float r682=buffer6[(58u)*1+0];
          r688=(((r589-r682))+(((float((as_type<long>(ulong(r618)*ulong(r618)))))==0.0f?0.0f:((r682*(r621)))/(float((as_type<long>(ulong(r618)*ulong(r618))))))));
        }
        float r689=(r569!=0.0f?(as_type<float>(0x3f800000u)):r688);
        r691=(((r19==0.0f))==0.0f);
        float r692=(r480+r239);
        float r693=(r482+r240);
        float r694=(r484+r241);
        float r698=rsqrt(fabs((fma(r694,r694,(fma(r693,r693,((r692*r692))))))));
        float r699=(r692*r698);
        float r700=(r693*r698);
        float r701=(r694*r698);
        float r706=max((fma(r225,r484,(fma(r224,r482,((r223*r480)))))),r705);
        float r710=max((fma(r225,r241,(fma(r224,r240,((r223*r239)))))),r705);
        float r714=max((fma(r225,r701,(fma(r224,r700,((r223*r699)))))),r553);
        float r719=(r493-(max((fma(r241,r701,(fma(r240,r700,((r239*r699)))))),r705)));
        float r720=(r719*r719);
        if(r691!=0.0f) {
          r722=(r719*((r720*r720)));
        }
        if(r691==0.0f) {
          r724=pow(fabs(r719),(as_type<float>(0x40a00000u)));
        }
        float r727=fma(((r493-r262)),((r691!=0.0f?r722:r724)),r262);
        float r730=fma(((r714*r714)),((r260-r493)),r493);
        float r737=(r493-r260);
        float r749=(((r301*((((((r731*r730))*r730))==0.0f?0.0f:r260/((((r731*r730))*r730))))))*(((max(((((r706*(sqrt(fabs((fma(((r710*r710)),r737,r260)))))))+((r710*(sqrt(fabs((fma(((r706*r706)),r737,r260))))))))),(as_type<float>(0x358637bdu))))==0.0f?0.0f:r545/(max(((((r706*(sqrt(fabs((fma(((r710*r710)),r737,r260)))))))+((r710*(sqrt(fabs((fma(((r706*r706)),r737,r260))))))))),(as_type<float>(0x358637bdu)))))));
        float r750=(r493-r727);
        r772=fma((((((fma(r749,r727,((r731==0.0f?0.0f:((r252*r750))/r731))))*(buffer6[(32u)*1+0])))*r487)),r689,r476);
        r773=fma((((((fma(r749,r727,((r731==0.0f?0.0f:((r253*r750))/r731))))*(buffer6[(33u)*1+0])))*r487)),r689,r477);
        r774=fma((((((fma(r749,r727,((r731==0.0f?0.0f:((r254*r750))/r731))))*(buffer6[(34u)*1+0])))*r487)),r689,r478);
      }
      long r780=long((buffer2[(73u)*1+0]));
      long r782=(((r780<long(r464)?1.0f:0.0f))!=0.0f?r780:long(r464));
      bool over783=r782>long(r349) && ulong(r782-long(r349))>4096uL;
      sb|=over783?1u:0u;
      r784=((r492!=0.0f?r772:r476));
      r785=((r492!=0.0f?r773:r477));
      r786=((r492!=0.0f?r774:r478));
      for(r783=long(r349);r783<(over783?long(r349):r782);r783++){
  uint r787=20u;
  float r793=0.0f,r799=0.0f;
  uint r801=8u,r804=1u,r809=2u;
  float r813=0.0f,r814=as_type<float>(0xbf800000u),r822=0.0f,r823=0.0f,r824=0.0f,r826=0.0f,r834=as_type<float>(0x0u),r835=0.0f,r836=0.0f,r837=0.0f,r838=0.0f,r839=as_type<float>(0x0u);
  float r840=0.0f,r841=0.0f,r842=0.0f,r843=as_type<float>(0x3fc00000u);
  uint r845=9u,r849=2u,r853=1u;
  float r859=0.0f,r860=0.0f,r863=as_type<float>(0xbf800000u),r883=0.0f;
  uint r884=13u;
  float r887=0.0f;
  uint r891=14u;
  float r894=0.0f,r896=0.0f,r897=0.0f;
  uint r899=1u,r904=2u,r907=8u,r910=9u;
  float r926=0.0f,r927=as_type<float>(0x0u),r929=as_type<float>(0x0u),r934=as_type<float>(0xbf800000u);
  uint r960=14u;
  float r970=as_type<float>(0x0u);
  uint r971=0u;
  int r972=0;
  float r973=0,r974=0,r975=0,r976=0,r1066=0.0f,r1071=0.0f,r1076=0.0f,r1077=0.0f,r1078=0.0f,r1079=as_type<float>(0x0u),r1080=0.0f,r1081=0.0f;
  float r1082=0.0f,r1083=as_type<float>(0x0u);
  uint r1084=1u,r1089=2u,r1092=8u,r1095=9u;
  float r1111=0.0f,r1112=as_type<float>(0x0u),r1114=as_type<float>(0x0u),r1119=as_type<float>(0xbf800000u);
  uint r1145=14u,r1155=0u;
  int r1156=0;
  float r1157=0,r1158=0,r1159=0,r1160=0,r1249=0.0f,r1254=0.0f,r1259=0.0f,r1260=0.0f,r1261=0.0f,r1262=as_type<float>(0x0u),r1263=0.0f,r1264=0.0f;
  float r1265=0.0f,r1266=0.0f,r1267=0.0f,r1268=0.0f,r1269=0.0f,r1270=0.0f,r1271=0.0f,r1272=0.0f,r1273=0.0f,r1274=0.0f,r1275=0.0f,r1276=0.0f;
  float r1277=0.0f;
  uint r1278=9u,r1281=1u,r1284=2u,r1287=12u,r1294=15u,r1301=8u;
  float r1310=as_type<float>(0x0u);
  uint r1311=0u,r1312=0;
  float r1313=0,r1314=0,r1315=0,r1316=0,r1377=0.0f,r1382=0.0f,r1387=0.0f,r1388=0.0f,r1389=0.0f,r1390=as_type<float>(0x0u),r1391=0.0f,r1392=0.0f;
  float r1393=0.0f,r1401=as_type<float>(0x0u),r1404=0.0f,r1406=0.0f,r1420=as_type<float>(0x38d1b717u),r1435=as_type<float>(0x3f800000u),r1439=0.0f,r1441=0.0f,r1448=as_type<float>(0x40490fdbu);
  uint r1478=4u,r1481=1u,r1484=2u;
  float r1496=0.0f,r1497=0.0f,r1498=0.0f,r1499=0.0f,r1500=0.0f,r1501=0.0f;
  if(r41==0.0f) {
    if(r195==0.0f) {
      uint r788=(uint(r783)*r787);
      uint r790=((84u)+r788);
      r793=((buffer2[r790*1+0])<(as_type<float>(0x40600000u)));
      if(r793!=0.0f) {
        r799=((((((buffer2[(75u)*1+0])<(as_type<float>(0xbf000000u))))==0.0f))==0.0f);
        float r800=buffer2[r790*1+0];
        float r803=buffer2[((r790+r801))*1+0];
        uint r805=(r790+r804);
        float r806=buffer2[r805*1+0];
        float r808=buffer2[((r805+r804))*1+0];
        float r811=buffer2[((r805+r809))*1+0];
        r813=(r800<(as_type<float>(0x3f000000u)));
        if(r813!=0.0f) {
          float r815=(r806*r814);
          float r816=(r808*r814);
          float r817=(r811*r814);
          float r821=rsqrt(fabs((fma(r817,r817,(fma(r816,r816,((r815*r815))))))));
          r822=(r815*r821);
          r823=(r816*r821);
          r824=(r817*r821);
        }
        if(r813==0.0f) {
          r826=(r800<(as_type<float>(0x40200000u)));
          if(r826!=0.0f) {
            float r827=(r806-(in.world.x));
            float r828=(r808-(in.world.y));
            float r829=(r811-(in.world.z));
            float r833=sqrt(fabs((fma(r829,r829,(fma(r828,r828,((r827*r827))))))));
            r835=(r833>r834);
            if(r835!=0.0f) {
              r836=(r833==0.0f?0.0f:r827/r833);
              r837=(r833==0.0f?0.0f:r828/r833);
              r838=(r833==0.0f?0.0f:r829/r833);
            }
            r840=(r835!=0.0f?r836:r839);
            r841=(r835!=0.0f?r837:r839);
            r842=(r835!=0.0f?r838:r839);
            uint r847=(((r800<r843))!=0.0f?r845:(15u));
            uint r848=(r790+r847);
            float r858=fma((((buffer2[((r848+r849))*1+0])*r833)),r833,(fma((buffer2[((r848+r853))*1+0]),r833,(buffer2[r848*1+0]))));
            r859=(r858>r834);
            if(r859!=0.0f) {
              r860=(r858==0.0f?0.0f:r803/r858);
            }
            float r862=(r859!=0.0f?r860:(as_type<float>(0x0u)));
            uint r867=(r790+r845);
            float r868=buffer2[r867*1+0];
            float r870=buffer2[((r867+r853))*1+0];
            float r872=buffer2[((r867+r849))*1+0];
            float r876=rsqrt(fabs((fma(r872,r872,(fma(r870,r870,((r868*r868))))))));
            float r882=fma(((r842*r863)),((r872*r876)),(fma(((r841*r863)),((r870*r876)),((((r840*r863))*((r868*r876)))))));
            r883=(r800>=r843);
            if(r883!=0.0f) {
              r887=(r882<(buffer2[((r790+r884))*1+0]));
              if(r887==0.0f) {
                r894=pow(fabs((max(r882,(as_type<float>(0x0u))))),(buffer2[((r790+r891))*1+0]));
              }
              r896=(r862*((r887!=0.0f?(as_type<float>(0x0u)):r894)));
            }
            r897=(r883!=0.0f?r896:r862);
          }
          if(r826==0.0f) {
            if(r799!=0.0f) {
              uint r900=(r790+r899);
              float r901=buffer2[r900*1+0];
              float r903=buffer2[((r900+r899))*1+0];
              float r906=buffer2[((r900+r904))*1+0];
              float r909=buffer2[((r790+r907))*1+0];
              uint r911=(r790+r910);
              float r912=buffer2[r911*1+0];
              float r914=buffer2[((r911+r899))*1+0];
              float r916=buffer2[((r911+r904))*1+0];
              float r920=rsqrt(fabs((fma(r916,r916,(fma(r914,r914,((r912*r912))))))));
              float r921=(r912*r920);
              float r922=(r914*r920);
              float r923=(r916*r920);
              r926=((fabs(r923))<(as_type<float>(0x3f7fbe77u)));
              float r931=(r926!=0.0f?r927:r929);
              float r932=(r926!=0.0f?r927:(as_type<float>(0x3f800000u)));
              float r933=(r926!=0.0f?(as_type<float>(0x3f800000u)):r929);
              float r937=fma(r932,r923,((r934*((r933*r922)))));
              float r940=fma(r933,r921,((r934*((r931*r923)))));
              float r943=fma(r931,r922,((r934*((r932*r921)))));
              float r947=rsqrt(fabs((fma(r943,r943,(fma(r940,r940,((r937*r937))))))));
              float r948=(r937*r947);
              float r949=(r940*r947);
              float r950=(r943*r947);
              float r953=fma(r922,r950,((r934*((r923*r949)))));
              float r956=fma(r923,r948,((r934*((r921*r950)))));
              float r959=fma(r921,r949,((r934*((r922*r948)))));
              long r964=long(round((sqrt(fabs((buffer2[((r790+r960))*1+0]))))));
              long r965=r964;
              long r967=(((r965<long(r899)?1.0f:0.0f))!=0.0f?long(r899):r965);
              long r968=as_type<long>(ulong(r967)*ulong(r967));
              float r969=float(r968);
              bool over972=r967>long(r971) && ulong(r967-long(r971))>4096uL;
              sb|=over972?1u:0u;
              r973=r970;
              r974=r970;
              r975=r970;
              r976=r970;
              for(r972=long(r971);r972<(over972?long(r971):r967);r972++){
  uint r977=0u;
  int r978=0;
  float r979=0,r980=0,r981=0,r982=0,r1058=0.0f,r1059=0.0f,r1060=0.0f,r1061=0.0f;
  if(r41==0.0f) {
    if(r195==0.0f) {
      if(r793!=0.0f) {
        if(r813==0.0f) {
          if(r826==0.0f) {
            if(r799!=0.0f) {
              bool over978=r967>long(r977) && ulong(r967-long(r977))>4096uL;
              sb|=over978?1u:0u;
              r979=r973;
              r980=r974;
              r981=r975;
              r982=r976;
              for(r978=long(r977);r978<(over978?long(r977):r967);r978++){
  float r984=as_type<float>(0x3f000000u);
  uint r993=12u,r997=13u;
  float r1014=as_type<float>(0x0u),r1017=0.0f,r1022=as_type<float>(0xbf800000u),r1029=as_type<float>(0x0u);
  uint r1031=15u,r1033=2u,r1037=1u;
  float r1043=0.0f,r1046=0.0f,r1049=0.0f,r1050=0.0f,r1051=0.0f,r1052=0.0f,r1053=0.0f,r1054=0.0f,r1055=0.0f,r1056=0.0f;
  if(r41==0.0f) {
    if(r195==0.0f) {
      if(r793!=0.0f) {
        if(r813==0.0f) {
          if(r826==0.0f) {
            if(r799!=0.0f) {
              float r986=float(r967);
              float r996=(((((r986==0.0f?0.0f:(((float(r978))+r984))/r986))-r984))*(buffer2[((r790+r993))*1+0]));
              float r1000=(((((r986==0.0f?0.0f:(((float(r972))+r984))/r986))-r984))*(buffer2[((r790+r997))*1+0]));
              float r1007=((fma(r1000,r953,(fma(r996,r948,r901))))-(in.world.x));
              float r1008=((fma(r1000,r956,(fma(r996,r949,r903))))-(in.world.y));
              float r1009=((fma(r1000,r959,(fma(r996,r950,r906))))-(in.world.z));
              float r1012=fma(r1009,r1009,(fma(r1008,r1008,((r1007*r1007)))));
              float r1013=rsqrt(fabs(r1012));
              r1017=(((r1012>r1014))!=0.0f&&((r1013>r1014))!=0.0f);
              if(r1017!=0.0f) {
                float r1018=(r1012*r1013);
                float r1019=(r1007*r1013);
                float r1020=(r1008*r1013);
                float r1021=(r1009*r1013);
                uint r1032=(r790+r1031);
                float r1042=fma((((buffer2[((r1032+r1033))*1+0])*r1018)),r1018,(fma((buffer2[((r1032+r1037))*1+0]),r1018,(buffer2[r1032*1+0]))));
                r1043=(r1042>r1029);
                if(r1043!=0.0f) {
                  r1046=(((r969*r1042))==0.0f?0.0f:((r909*(max((fma(r923,((r1021*r1022)),(fma(r922,((r1020*r1022)),((r921*((r1019*r1022)))))))),r1029))))/((r969*r1042)));
                }
                float r1048=(r1043!=0.0f?r1046:(as_type<float>(0x0u)));
                r1049=fma(r1019,r1048,r979);
                r1050=fma(r1020,r1048,r980);
                r1051=fma(r1021,r1048,r981);
                r1052=(r982+r1048);
              }
              r1053=(r1017!=0.0f?r1049:r979);
              r1054=(r1017!=0.0f?r1050:r980);
              r1055=(r1017!=0.0f?r1051:r981);
              r1056=(r1017!=0.0f?r1052:r982);
            }
          }
        }
      }
    }
  }
  float next978_0=r1053;
  float next978_1=r1054;
  float next978_2=r1055;
  float next978_3=r1056;
  r979=next978_0;
  r980=next978_1;
  r981=next978_2;
  r982=next978_3;
              }
              r1058=r979;
              r1059=r980;
              r1060=r981;
              r1061=r982;
            }
          }
        }
      }
    }
  }
  float next972_0=r1058;
  float next972_1=r1059;
  float next972_2=r1060;
  float next972_3=r1061;
  r973=next972_0;
  r974=next972_1;
  r975=next972_2;
  r976=next972_3;
              }
              float r1063=r973;
              float r1064=r974;
              float r1065=r975;
              r1066=r976;
              r1071=((sqrt(fabs((fma(r1065,r1065,(fma(r1064,r1064,((r1063*r1063)))))))))>r970);
              if(r1071!=0.0f) {
                float r1075=rsqrt(fabs((fma(r1065,r1065,(fma(r1064,r1064,((r1063*r1063))))))));
                r1076=(r1063*r1075);
                r1077=(r1064*r1075);
                r1078=(r1065*r1075);
              }
              r1080=(r1071!=0.0f?r1076:r1079);
              r1081=(r1071!=0.0f?r1077:r1079);
              r1082=(r1071!=0.0f?r1078:r1079);
            }
            if(r799==0.0f) {
              uint r1085=(r790+r1084);
              float r1086=buffer2[r1085*1+0];
              float r1088=buffer2[((r1085+r1084))*1+0];
              float r1091=buffer2[((r1085+r1089))*1+0];
              float r1094=buffer2[((r790+r1092))*1+0];
              uint r1096=(r790+r1095);
              float r1097=buffer2[r1096*1+0];
              float r1099=buffer2[((r1096+r1084))*1+0];
              float r1101=buffer2[((r1096+r1089))*1+0];
              float r1105=rsqrt(fabs((fma(r1101,r1101,(fma(r1099,r1099,((r1097*r1097))))))));
              float r1106=(r1097*r1105);
              float r1107=(r1099*r1105);
              float r1108=(r1101*r1105);
              r1111=((fabs(r1108))<(as_type<float>(0x3f7fbe77u)));
              float r1116=(r1111!=0.0f?r1112:r1114);
              float r1117=(r1111!=0.0f?r1112:(as_type<float>(0x3f800000u)));
              float r1118=(r1111!=0.0f?(as_type<float>(0x3f800000u)):r1114);
              float r1122=fma(r1117,r1108,((r1119*((r1118*r1107)))));
              float r1125=fma(r1118,r1106,((r1119*((r1116*r1108)))));
              float r1128=fma(r1116,r1107,((r1119*((r1117*r1106)))));
              float r1132=rsqrt(fabs((fma(r1128,r1128,(fma(r1125,r1125,((r1122*r1122))))))));
              float r1133=(r1122*r1132);
              float r1134=(r1125*r1132);
              float r1135=(r1128*r1132);
              float r1138=fma(r1107,r1135,((r1119*((r1108*r1134)))));
              float r1141=fma(r1108,r1133,((r1119*((r1106*r1135)))));
              float r1144=fma(r1106,r1134,((r1119*((r1107*r1133)))));
              long r1149=long(round((sqrt(fabs((buffer2[((r790+r1145))*1+0]))))));
              long r1150=r1149;
              long r1152=(((r1150<long(r1084)?1.0f:0.0f))!=0.0f?long(r1084):r1150);
              long r1153=as_type<long>(ulong(r1152)*ulong(r1152));
              float r1154=float(r1153);
              bool over1156=r1152>long(r1155) && ulong(r1152-long(r1155))>4096uL;
              sb|=over1156?1u:0u;
              r1157=r1083;
              r1158=r1083;
              r1159=r1083;
              r1160=r1083;
              for(r1156=long(r1155);r1156<(over1156?long(r1155):r1152);r1156++){
  uint r1161=0u;
  int r1162=0;
  float r1163=0,r1164=0,r1165=0,r1166=0,r1241=0.0f,r1242=0.0f,r1243=0.0f,r1244=0.0f;
  if(r41==0.0f) {
    if(r195==0.0f) {
      if(r793!=0.0f) {
        if(r813==0.0f) {
          if(r826==0.0f) {
            if(r799==0.0f) {
              bool over1162=r1152>long(r1161) && ulong(r1152-long(r1161))>4096uL;
              sb|=over1162?1u:0u;
              r1163=r1157;
              r1164=r1158;
              r1165=r1159;
              r1166=r1160;
              for(r1162=long(r1161);r1162<(over1162?long(r1161):r1152);r1162++){
  float r1168=as_type<float>(0x3f000000u);
  uint r1177=12u,r1181=13u;
  float r1200=0.0f,r1205=as_type<float>(0xbf800000u),r1212=as_type<float>(0x0u);
  uint r1214=15u,r1216=2u,r1220=1u;
  float r1226=0.0f,r1229=0.0f,r1232=0.0f,r1233=0.0f,r1234=0.0f,r1235=0.0f,r1236=0.0f,r1237=0.0f,r1238=0.0f,r1239=0.0f;
  if(r41==0.0f) {
    if(r195==0.0f) {
      if(r793!=0.0f) {
        if(r813==0.0f) {
          if(r826==0.0f) {
            if(r799==0.0f) {
              float r1170=float(r1152);
              float r1180=(((((r1170==0.0f?0.0f:(((float(r1162))+r1168))/r1170))-r1168))*(buffer2[((r790+r1177))*1+0]));
              float r1184=(((((r1170==0.0f?0.0f:(((float(r1156))+r1168))/r1170))-r1168))*(buffer2[((r790+r1181))*1+0]));
              float r1191=((fma(r1184,r1138,(fma(r1180,r1133,r1086))))-(in.world.x));
              float r1192=((fma(r1184,r1141,(fma(r1180,r1134,r1088))))-(in.world.y));
              float r1193=((fma(r1184,r1144,(fma(r1180,r1135,r1091))))-(in.world.z));
              float r1196=fma(r1193,r1193,(fma(r1192,r1192,((r1191*r1191)))));
              r1200=(((r1196>(as_type<float>(0x0u))))!=0.0f&&(as_type<float>(0x3f800000u))!=0.0f);
              if(r1200!=0.0f) {
                float r1201=sqrt(fabs(r1196));
                float r1202=(r1201==0.0f?0.0f:r1191/r1201);
                float r1203=(r1201==0.0f?0.0f:r1192/r1201);
                float r1204=(r1201==0.0f?0.0f:r1193/r1201);
                uint r1215=(r790+r1214);
                float r1225=fma((((buffer2[((r1215+r1216))*1+0])*r1201)),r1201,(fma((buffer2[((r1215+r1220))*1+0]),r1201,(buffer2[r1215*1+0]))));
                r1226=(r1225>r1212);
                if(r1226!=0.0f) {
                  r1229=(((r1154*r1225))==0.0f?0.0f:((r1094*(max((fma(r1108,((r1204*r1205)),(fma(r1107,((r1203*r1205)),((r1106*((r1202*r1205)))))))),r1212))))/((r1154*r1225)));
                }
                float r1231=(r1226!=0.0f?r1229:(as_type<float>(0x0u)));
                r1232=fma(r1202,r1231,r1163);
                r1233=fma(r1203,r1231,r1164);
                r1234=fma(r1204,r1231,r1165);
                r1235=(r1166+r1231);
              }
              r1236=(r1200!=0.0f?r1232:r1163);
              r1237=(r1200!=0.0f?r1233:r1164);
              r1238=(r1200!=0.0f?r1234:r1165);
              r1239=(r1200!=0.0f?r1235:r1166);
            }
          }
        }
      }
    }
  }
  float next1162_0=r1236;
  float next1162_1=r1237;
  float next1162_2=r1238;
  float next1162_3=r1239;
  r1163=next1162_0;
  r1164=next1162_1;
  r1165=next1162_2;
  r1166=next1162_3;
              }
              r1241=r1163;
              r1242=r1164;
              r1243=r1165;
              r1244=r1166;
            }
          }
        }
      }
    }
  }
  float next1156_0=r1241;
  float next1156_1=r1242;
  float next1156_2=r1243;
  float next1156_3=r1244;
  r1157=next1156_0;
  r1158=next1156_1;
  r1159=next1156_2;
  r1160=next1156_3;
              }
              float r1246=r1157;
              float r1247=r1158;
              float r1248=r1159;
              r1249=r1160;
              r1254=((sqrt(fabs((fma(r1248,r1248,(fma(r1247,r1247,((r1246*r1246)))))))))>r1083);
              if(r1254!=0.0f) {
                float r1258=rsqrt(fabs((fma(r1248,r1248,(fma(r1247,r1247,((r1246*r1246))))))));
                r1259=(r1246*r1258);
                r1260=(r1247*r1258);
                r1261=(r1248*r1258);
              }
              r1263=(r1254!=0.0f?r1259:r1262);
              r1264=(r1254!=0.0f?r1260:r1262);
              r1265=(r1254!=0.0f?r1261:r1262);
            }
            r1266=(r799!=0.0f?r1080:r1263);
            r1267=(r799!=0.0f?r1081:r1264);
            r1268=(r799!=0.0f?r1082:r1265);
            r1269=(r799!=0.0f?r1066:r1249);
          }
          r1270=(r826!=0.0f?r840:r1266);
          r1271=(r826!=0.0f?r841:r1267);
          r1272=(r826!=0.0f?r842:r1268);
          r1273=(r826!=0.0f?r897:r1269);
        }
        r1274=(r813!=0.0f?r822:r1270);
        r1275=(r813!=0.0f?r823:r1271);
        r1276=(r813!=0.0f?r824:r1272);
        r1277=(r813!=0.0f?r803:r1273);
      }
      if(r793==0.0f) {
        uint r1279=(r790+r1278);
        float r1280=buffer2[r1279*1+0];
        float r1283=buffer2[((r1279+r1281))*1+0];
        float r1286=buffer2[((r1279+r1284))*1+0];
        uint r1288=(r790+r1287);
        float r1289=buffer2[r1288*1+0];
        float r1291=buffer2[((r1288+r1281))*1+0];
        float r1293=buffer2[((r1288+r1284))*1+0];
        uint r1295=(r790+r1294);
        float r1296=buffer2[r1295*1+0];
        float r1298=buffer2[((r1295+r1281))*1+0];
        float r1300=buffer2[((r1295+r1284))*1+0];
        float r1303=buffer2[((r790+r1301))*1+0];
        uint r1304=(r790+r1281);
        float r1305=buffer2[r1304*1+0];
        float r1307=buffer2[((r1304+r1281))*1+0];
        float r1309=buffer2[((r1304+r1284))*1+0];
        bool over1312=long(r1284)>long(r1311) && ulong(long(r1284)-long(r1311))>4096uL;
        sb|=over1312?1u:0u;
        r1313=r1310;
        r1314=r1310;
        r1315=r1310;
        r1316=r1310;
        for(r1312=r1311;r1312<(over1312?r1311:r1284);r1312++){
  uint r1317=0u,r1318=2u,r1319=0;
  float r1320=0,r1321=0,r1322=0,r1323=0,r1369=0.0f,r1370=0.0f,r1371=0.0f,r1372=0.0f;
  if(r41==0.0f) {
    if(r195==0.0f) {
      if(r793==0.0f) {
        bool over1319=long(r1318)>long(r1317) && ulong(long(r1318)-long(r1317))>4096uL;
        sb|=over1319?1u:0u;
        r1320=r1313;
        r1321=r1314;
        r1322=r1315;
        r1323=r1316;
        for(r1319=r1317;r1319<(over1319?r1317:r1318);r1319++){
  float r1325=as_type<float>(0x3f000000u),r1342=0.0f,r1347=as_type<float>(0xbf800000u),r1360=0.0f,r1361=0.0f,r1362=0.0f,r1363=0.0f,r1364=0.0f,r1365=0.0f,r1366=0.0f,r1367=0.0f;
  if(r41==0.0f) {
    if(r195==0.0f) {
      if(r793==0.0f) {
        float r1326=((float(r1319))-r1325);
        float r1328=((float(r1312))-r1325);
        float r1335=((fma(r1328,r1289,(fma(r1326,r1280,r1305))))-(in.world.x));
        float r1336=((fma(r1328,r1291,(fma(r1326,r1283,r1307))))-(in.world.y));
        float r1337=((fma(r1328,r1293,(fma(r1326,r1286,r1309))))-(in.world.z));
        float r1340=fma(r1337,r1337,(fma(r1336,r1336,((r1335*r1335)))));
        r1342=(r1340>(as_type<float>(0x0u)));
        if(r1342!=0.0f) {
          float r1343=rsqrt(fabs(r1340));
          float r1344=(r1335*r1343);
          float r1345=(r1336*r1343);
          float r1346=(r1337*r1343);
          float r1359=((((as_type<float>(0x40800000u))*r1340))==0.0f?0.0f:((r1303*(max((fma(r1300,((r1346*r1347)),(fma(r1298,((r1345*r1347)),((r1296*((r1344*r1347)))))))),(as_type<float>(0x0u))))))/(((as_type<float>(0x40800000u))*r1340)));
          r1360=fma(r1344,r1359,r1320);
          r1361=fma(r1345,r1359,r1321);
          r1362=fma(r1346,r1359,r1322);
          r1363=(r1323+r1359);
        }
        r1364=(r1342!=0.0f?r1360:r1320);
        r1365=(r1342!=0.0f?r1361:r1321);
        r1366=(r1342!=0.0f?r1362:r1322);
        r1367=(r1342!=0.0f?r1363:r1323);
      }
    }
  }
  float next1319_0=r1364;
  float next1319_1=r1365;
  float next1319_2=r1366;
  float next1319_3=r1367;
  r1320=next1319_0;
  r1321=next1319_1;
  r1322=next1319_2;
  r1323=next1319_3;
        }
        r1369=r1320;
        r1370=r1321;
        r1371=r1322;
        r1372=r1323;
      }
    }
  }
  float next1312_0=r1369;
  float next1312_1=r1370;
  float next1312_2=r1371;
  float next1312_3=r1372;
  r1313=next1312_0;
  r1314=next1312_1;
  r1315=next1312_2;
  r1316=next1312_3;
        }
        float r1374=r1313;
        float r1375=r1314;
        float r1376=r1315;
        r1377=r1316;
        r1382=((sqrt(fabs((fma(r1376,r1376,(fma(r1375,r1375,((r1374*r1374)))))))))>r1310);
        if(r1382!=0.0f) {
          float r1386=rsqrt(fabs((fma(r1376,r1376,(fma(r1375,r1375,((r1374*r1374))))))));
          r1387=(r1374*r1386);
          r1388=(r1375*r1386);
          r1389=(r1376*r1386);
        }
        r1391=(r1382!=0.0f?r1387:r1390);
        r1392=(r1382!=0.0f?r1388:r1390);
        r1393=(r1382!=0.0f?r1389:r1390);
      }
      float r1394=(r793!=0.0f?r1274:r1391);
      float r1395=(r793!=0.0f?r1275:r1392);
      float r1396=(r793!=0.0f?r1276:r1393);
      float r1397=(r793!=0.0f?r1277:r1377);
      float r1400=fma(r225,r1396,(fma(r224,r1395,((r223*r1394)))));
      r1404=(((r1400>r1401))!=0.0f&&((r1397>r1401))!=0.0f);
      if(r1404!=0.0f) {
        r1406=(((r19==0.0f))==0.0f);
        float r1407=(r1394+r239);
        float r1408=(r1395+r240);
        float r1409=(r1396+r241);
        float r1413=rsqrt(fabs((fma(r1409,r1409,(fma(r1408,r1408,((r1407*r1407))))))));
        float r1414=(r1407*r1413);
        float r1415=(r1408*r1413);
        float r1416=(r1409*r1413);
        float r1421=max((fma(r225,r1396,(fma(r224,r1395,((r223*r1394)))))),r1420);
        float r1425=max((fma(r225,r241,(fma(r224,r240,((r223*r239)))))),r1420);
        float r1430=max((fma(r225,r1416,(fma(r224,r1415,((r223*r1414)))))),(as_type<float>(0x0u)));
        float r1436=(r1435-(max((fma(r241,r1416,(fma(r240,r1415,((r239*r1414)))))),r1420)));
        float r1437=(r1436*r1436);
        if(r1406!=0.0f) {
          r1439=(r1436*((r1437*r1437)));
        }
        if(r1406==0.0f) {
          r1441=pow(fabs(r1436),(as_type<float>(0x40a00000u)));
        }
        float r1444=fma(((r1435-r262)),((r1406!=0.0f?r1439:r1441)),r262);
        float r1447=fma(((r1430*r1430)),((r260-r1435)),r1435);
        float r1454=(r1435-r260);
        float r1467=(((r301*((((((r1448*r1447))*r1447))==0.0f?0.0f:r260/((((r1448*r1447))*r1447))))))*(((max(((((r1421*(sqrt(fabs((fma(((r1425*r1425)),r1454,r260)))))))+((r1425*(sqrt(fabs((fma(((r1421*r1421)),r1454,r260))))))))),(as_type<float>(0x358637bdu))))==0.0f?0.0f:(as_type<float>(0x3f000000u))/(max(((((r1421*(sqrt(fabs((fma(((r1425*r1425)),r1454,r260)))))))+((r1425*(sqrt(fabs((fma(((r1421*r1421)),r1454,r260))))))))),(as_type<float>(0x358637bdu)))))));
        float r1468=(r1435-r1444);
        uint r1479=(r790+r1478);
        r1496=fma((((((((fma(r1467,r1444,((r1448==0.0f?0.0f:((r252*r1468))/r1448))))*(buffer2[r1479*1+0])))*r1397))*r1448)),r1400,r784);
        r1497=fma((((((((fma(r1467,r1444,((r1448==0.0f?0.0f:((r253*r1468))/r1448))))*(buffer2[((r1479+r1481))*1+0])))*r1397))*r1448)),r1400,r785);
        r1498=fma((((((((fma(r1467,r1444,((r1448==0.0f?0.0f:((r254*r1468))/r1448))))*(buffer2[((r1479+r1484))*1+0])))*r1397))*r1448)),r1400,r786);
      }
      r1499=(r1404!=0.0f?r1496:r784);
      r1500=(r1404!=0.0f?r1497:r785);
      r1501=(r1404!=0.0f?r1498:r786);
    }
  }
  float next783_0=r1499;
  float next783_1=r1500;
  float next783_2=r1501;
  r784=next783_0;
  r785=next783_1;
  r786=next783_2;
      }
      float r1506=((r784)*r15);
      float r1507=((r785)*r15);
      float r1508=((r786)*r15);
      float r1539=fma((pow(fabs((min((max((((fma(r1506,(fma(r1516,r1506,r1517)),r1521))==0.0f?0.0f:((r1506*(fma(r1509,r1506,r257))))/(fma(r1506,(fma(r1516,r1506,r1517)),r1521)))),r299)),r271))),r1534)),r1538,r214);
      long r1540=long(r1539);
      r1542=(r1538==0.0f?0.0f:(trunc(r1539))/r1538);
      float r1543=fma((pow(fabs((min((max((((fma(r1507,(fma(r1516,r1507,r1517)),r1521))==0.0f?0.0f:((r1507*(fma(r1509,r1507,r257))))/(fma(r1507,(fma(r1516,r1507,r1517)),r1521)))),r299)),r271))),r1534)),r1538,r214);
      long r1544=long(r1543);
      r1546=(r1538==0.0f?0.0f:(trunc(r1543))/r1538);
      float r1547=fma((pow(fabs((min((max((((fma(r1508,(fma(r1516,r1508,r1517)),r1521))==0.0f?0.0f:((r1508*(fma(r1509,r1508,r257))))/(fma(r1508,(fma(r1516,r1508,r1517)),r1521)))),r299)),r271))),r1534)),r1538,r214);
      long r1548=long(r1547);
      r1550=(r1538==0.0f?0.0f:(trunc(r1547))/r1538);
    }
    r1551=(r195!=0.0f?r202:r1542);
    r1552=(r195!=0.0f?r203:r1546);
    r1553=(r195!=0.0f?r204:r1550);
    r1554=(((((buffer2[(59u)*1+0])*(in.color.w)))*((r21!=0.0f?r22:r26))));
  }
  float r1555=(r41!=0.0f?r183:r1551);
  float r1556=(r41!=0.0f?r187:r1552);
  float r1557=(r41!=0.0f?r191:r1553);
  float r1558=(r41!=0.0f?r43:r1554);
  colour.x=r1555;
  colour.y=r1556;
  colour.z=r1557;
  colour.w=r1558;
  return colour;
}
