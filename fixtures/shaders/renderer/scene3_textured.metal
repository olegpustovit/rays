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
fragment float4 scene3_textured_fragment(
    scene3_vertex_out in [[stage_in]],
    bool front [[front_facing]],
    texture2d<float> texture6 [[texture(6)]],
    sampler sampler7 [[sampler(7)]],
    device const float* buffer2 [[buffer(2)]]) {
  float4 colour;
  uint sb=0u;
  float r26=as_type<float>(0x3f000000u),r31=as_type<float>(0xbf800000u),r32=0.0f,r33=0.0f,r34=0.0f;
  uint r57=64u;
  float r80=as_type<float>(0x0u);
  uint r81=0u;
  int r82=0;
  float r83=0,r84=0,r85=0,r86=0,r87=0,r88=0,r454=0.0f,r455=0.0f,r456=0.0f,r460=0.0f,r461=0.0f,r462=0.0f;
  float r20=rsqrt(fabs((fma((in.normal.z),(in.normal.z),(fma((in.normal.y),(in.normal.y),(((in.normal.x)*(in.normal.x)))))))));
  float r21=((in.normal.x)*r20);
  float r22=((in.normal.y)*r20);
  float r23=((in.normal.z)*r20);
  float r30=((((buffer2[(74u)*1+0])>r26))!=0.0f&&((((front?1.0f:0.0f))==0.0f))!=0.0f);
  if(r30!=0.0f) {
    r32=(r21*r31);
    r33=(r22*r31);
    r34=(r23*r31);
  }
  float r35=(r30!=0.0f?r32:r21);
  float r36=(r30!=0.0f?r33:r22);
  float r37=(r30!=0.0f?r34:r23);
  float r44=((buffer2[(48u)*1+0])-(in.world.x));
  float r45=((buffer2[(49u)*1+0])-(in.world.y));
  float r46=((buffer2[(50u)*1+0])-(in.world.z));
  float r50=rsqrt(fabs((fma(r46,r46,(fma(r45,r45,((r44*r44))))))));
  float r51=(r44*r50);
  float r52=(r45*r50);
  float r53=(r46*r50);
  long r56=long((buffer2[(73u)*1+0]));
  long r59=(((r56<long(r57)?1.0f:0.0f))!=0.0f?r56:long(r57));
  bool over82=r59>long(r81) && ulong(r59-long(r81))>4096uL;
  sb|=over82?1u:0u;
  r83=(fma((buffer2[(52u)*1+0]),(buffer2[(69u)*1+0]),(buffer2[r57*1+0])));
  r84=(fma((buffer2[(53u)*1+0]),(buffer2[(70u)*1+0]),(buffer2[(65u)*1+0])));
  r85=(fma((buffer2[(54u)*1+0]),(buffer2[(71u)*1+0]),(buffer2[(66u)*1+0])));
  r86=r80;
  r87=r80;
  r88=r80;
  for(r82=long(r81);r82<(over82?long(r81):r59);r82++){
  uint r89=20u;
  float r93=as_type<float>(0x0u);
  uint r95=8u,r98=1u,r103=2u;
  float r108=as_type<float>(0xbf800000u),r116=0.0f,r117=0.0f,r118=0.0f,r120=0.0f,r128=as_type<float>(0x0u),r129=0.0f,r130=0.0f,r131=0.0f,r132=0.0f,r133=as_type<float>(0x0u),r134=0.0f;
  float r135=0.0f,r136=0.0f,r137=as_type<float>(0x3fc00000u);
  uint r139=9u,r143=2u,r147=1u;
  float r153=0.0f,r154=0.0f,r157=as_type<float>(0xbf800000u),r177=0.0f;
  uint r178=13u;
  float r181=0.0f;
  uint r185=14u;
  float r188=0.0f,r190=0.0f,r191=0.0f,r192=as_type<float>(0x0u);
  uint r193=1u,r198=2u,r201=8u,r204=9u;
  float r220=0.0f,r221=as_type<float>(0x0u),r223=as_type<float>(0x0u),r228=as_type<float>(0xbf800000u);
  uint r254=14u,r264=0u;
  int r265=0;
  float r266=0,r267=0,r268=0,r269=0,r358=0.0f,r363=0.0f,r368=0.0f,r369=0.0f,r370=0.0f,r371=as_type<float>(0x0u),r372=0.0f,r373=0.0f;
  float r374=0.0f,r375=0.0f,r376=0.0f,r377=0.0f,r378=0.0f;
  uint r383=4u;
  float r435=0.0f,r436=0.0f,r437=0.0f;
  uint r90=(uint(r82)*r89);
  uint r92=((84u)+r90);
  float r94=buffer2[r92*1+0];
  float r97=buffer2[((r92+r95))*1+0];
  uint r99=(r92+r98);
  float r100=buffer2[r99*1+0];
  float r102=buffer2[((r99+r98))*1+0];
  float r105=buffer2[((r99+r103))*1+0];
  float r107=(r94<(as_type<float>(0x3f000000u)));
  if(r107!=0.0f) {
    float r109=(r100*r108);
    float r110=(r102*r108);
    float r111=(r105*r108);
    float r115=rsqrt(fabs((fma(r111,r111,(fma(r110,r110,((r109*r109))))))));
    r116=(r109*r115);
    r117=(r110*r115);
    r118=(r111*r115);
  }
  if(r107==0.0f) {
    r120=(r94<(as_type<float>(0x40200000u)));
    if(r120!=0.0f) {
      float r121=(r100-(in.world.x));
      float r122=(r102-(in.world.y));
      float r123=(r105-(in.world.z));
      float r127=sqrt(fabs((fma(r123,r123,(fma(r122,r122,((r121*r121))))))));
      r129=(r127>r128);
      if(r129!=0.0f) {
        r130=(r127==0.0f?0.0f:r121/r127);
        r131=(r127==0.0f?0.0f:r122/r127);
        r132=(r127==0.0f?0.0f:r123/r127);
      }
      r134=(r129!=0.0f?r130:r133);
      r135=(r129!=0.0f?r131:r133);
      r136=(r129!=0.0f?r132:r133);
      uint r141=(((r94<r137))!=0.0f?r139:(15u));
      uint r142=(r92+r141);
      float r152=fma((((buffer2[((r142+r143))*1+0])*r127)),r127,(fma((buffer2[((r142+r147))*1+0]),r127,(buffer2[r142*1+0]))));
      r153=(r152>r128);
      if(r153!=0.0f) {
        r154=(r152==0.0f?0.0f:r97/r152);
      }
      float r156=(r153!=0.0f?r154:(as_type<float>(0x0u)));
      uint r161=(r92+r139);
      float r162=buffer2[r161*1+0];
      float r164=buffer2[((r161+r147))*1+0];
      float r166=buffer2[((r161+r143))*1+0];
      float r170=rsqrt(fabs((fma(r166,r166,(fma(r164,r164,((r162*r162))))))));
      float r176=fma(((r136*r157)),((r166*r170)),(fma(((r135*r157)),((r164*r170)),((((r134*r157))*((r162*r170)))))));
      r177=(r94>=r137);
      if(r177!=0.0f) {
        r181=(r176<(buffer2[((r92+r178))*1+0]));
        if(r181==0.0f) {
          r188=pow(fabs((max(r176,(as_type<float>(0x0u))))),(buffer2[((r92+r185))*1+0]));
        }
        r190=(r156*((r181!=0.0f?(as_type<float>(0x0u)):r188)));
      }
      r191=(r177!=0.0f?r190:r156);
    }
    if(r120==0.0f) {
      uint r194=(r92+r193);
      float r195=buffer2[r194*1+0];
      float r197=buffer2[((r194+r193))*1+0];
      float r200=buffer2[((r194+r198))*1+0];
      float r203=buffer2[((r92+r201))*1+0];
      uint r205=(r92+r204);
      float r206=buffer2[r205*1+0];
      float r208=buffer2[((r205+r193))*1+0];
      float r210=buffer2[((r205+r198))*1+0];
      float r214=rsqrt(fabs((fma(r210,r210,(fma(r208,r208,((r206*r206))))))));
      float r215=(r206*r214);
      float r216=(r208*r214);
      float r217=(r210*r214);
      r220=((fabs(r217))<(as_type<float>(0x3f7fbe77u)));
      float r225=(r220!=0.0f?r221:r223);
      float r226=(r220!=0.0f?r221:(as_type<float>(0x3f800000u)));
      float r227=(r220!=0.0f?(as_type<float>(0x3f800000u)):r223);
      float r231=fma(r226,r217,((r228*((r227*r216)))));
      float r234=fma(r227,r215,((r228*((r225*r217)))));
      float r237=fma(r225,r216,((r228*((r226*r215)))));
      float r241=rsqrt(fabs((fma(r237,r237,(fma(r234,r234,((r231*r231))))))));
      float r242=(r231*r241);
      float r243=(r234*r241);
      float r244=(r237*r241);
      float r247=fma(r216,r244,((r228*((r217*r243)))));
      float r250=fma(r217,r242,((r228*((r215*r244)))));
      float r253=fma(r215,r243,((r228*((r216*r242)))));
      long r258=long(round((sqrt(fabs((buffer2[((r92+r254))*1+0]))))));
      long r259=r258;
      long r261=(((r259<long(r193)?1.0f:0.0f))!=0.0f?long(r193):r259);
      long r262=as_type<long>(ulong(r261)*ulong(r261));
      float r263=float(r262);
      bool over265=r261>long(r264) && ulong(r261-long(r264))>4096uL;
      sb|=over265?1u:0u;
      r266=r192;
      r267=r192;
      r268=r192;
      r269=r192;
      for(r265=long(r264);r265<(over265?long(r264):r261);r265++){
  uint r270=0u;
  int r271=0;
  float r272=0,r273=0,r274=0,r275=0,r350=0.0f,r351=0.0f,r352=0.0f,r353=0.0f;
  if(r107==0.0f) {
    if(r120==0.0f) {
      bool over271=r261>long(r270) && ulong(r261-long(r270))>4096uL;
      sb|=over271?1u:0u;
      r272=r266;
      r273=r267;
      r274=r268;
      r275=r269;
      for(r271=long(r270);r271<(over271?long(r270):r261);r271++){
  float r277=as_type<float>(0x3f000000u);
  uint r286=12u,r290=13u;
  float r309=0.0f,r314=as_type<float>(0xbf800000u),r321=as_type<float>(0x0u);
  uint r323=15u,r325=2u,r329=1u;
  float r335=0.0f,r338=0.0f,r341=0.0f,r342=0.0f,r343=0.0f,r344=0.0f,r345=0.0f,r346=0.0f,r347=0.0f,r348=0.0f;
  if(r107==0.0f) {
    if(r120==0.0f) {
      float r279=float(r261);
      float r289=(((((r279==0.0f?0.0f:(((float(r271))+r277))/r279))-r277))*(buffer2[((r92+r286))*1+0]));
      float r293=(((((r279==0.0f?0.0f:(((float(r265))+r277))/r279))-r277))*(buffer2[((r92+r290))*1+0]));
      float r300=((fma(r293,r247,(fma(r289,r242,r195))))-(in.world.x));
      float r301=((fma(r293,r250,(fma(r289,r243,r197))))-(in.world.y));
      float r302=((fma(r293,r253,(fma(r289,r244,r200))))-(in.world.z));
      float r305=fma(r302,r302,(fma(r301,r301,((r300*r300)))));
      r309=(((r305>(as_type<float>(0x0u))))!=0.0f&&(as_type<float>(0x3f800000u))!=0.0f);
      if(r309!=0.0f) {
        float r310=sqrt(fabs(r305));
        float r311=(r310==0.0f?0.0f:r300/r310);
        float r312=(r310==0.0f?0.0f:r301/r310);
        float r313=(r310==0.0f?0.0f:r302/r310);
        uint r324=(r92+r323);
        float r334=fma((((buffer2[((r324+r325))*1+0])*r310)),r310,(fma((buffer2[((r324+r329))*1+0]),r310,(buffer2[r324*1+0]))));
        r335=(r334>r321);
        if(r335!=0.0f) {
          r338=(((r263*r334))==0.0f?0.0f:((r203*(max((fma(r217,((r313*r314)),(fma(r216,((r312*r314)),((r215*((r311*r314)))))))),r321))))/((r263*r334)));
        }
        float r340=(r335!=0.0f?r338:(as_type<float>(0x0u)));
        r341=fma(r311,r340,r272);
        r342=fma(r312,r340,r273);
        r343=fma(r313,r340,r274);
        r344=(r275+r340);
      }
      r345=(r309!=0.0f?r341:r272);
      r346=(r309!=0.0f?r342:r273);
      r347=(r309!=0.0f?r343:r274);
      r348=(r309!=0.0f?r344:r275);
    }
  }
  float next271_0=r345;
  float next271_1=r346;
  float next271_2=r347;
  float next271_3=r348;
  r272=next271_0;
  r273=next271_1;
  r274=next271_2;
  r275=next271_3;
      }
      r350=r272;
      r351=r273;
      r352=r274;
      r353=r275;
    }
  }
  float next265_0=r350;
  float next265_1=r351;
  float next265_2=r352;
  float next265_3=r353;
  r266=next265_0;
  r267=next265_1;
  r268=next265_2;
  r269=next265_3;
      }
      float r355=r266;
      float r356=r267;
      float r357=r268;
      r358=r269;
      r363=((sqrt(fabs((fma(r357,r357,(fma(r356,r356,((r355*r355)))))))))>r192);
      if(r363!=0.0f) {
        float r367=rsqrt(fabs((fma(r357,r357,(fma(r356,r356,((r355*r355))))))));
        r368=(r355*r367);
        r369=(r356*r367);
        r370=(r357*r367);
      }
      r372=(r363!=0.0f?r368:r371);
      r373=(r363!=0.0f?r369:r371);
      r374=(r363!=0.0f?r370:r371);
    }
    r375=(r120!=0.0f?r134:r372);
    r376=(r120!=0.0f?r135:r373);
    r377=(r120!=0.0f?r136:r374);
    r378=(r120!=0.0f?r191:r358);
  }
  float r379=(r107!=0.0f?r116:r375);
  float r380=(r107!=0.0f?r117:r376);
  float r381=(r107!=0.0f?r118:r377);
  float r382=(r107!=0.0f?r97:r378);
  uint r384=(r92+r383);
  float r385=buffer2[r384*1+0];
  float r387=buffer2[((r384+r98))*1+0];
  float r389=buffer2[((r384+r103))*1+0];
  float r394=((max((fma(r37,r381,(fma(r36,r380,((r35*r379)))))),r93))*r382);
  float r395=(r379+r51);
  float r396=(r380+r52);
  float r397=(r381+r53);
  float r401=rsqrt(fabs((fma(r397,r397,(fma(r396,r396,((r395*r395))))))));
  float r412=((pow(fabs((max((fma(r37,((r397*r401)),(fma(r36,((r396*r401)),((r35*((r395*r401)))))))),r93))),(buffer2[(68u)*1+0])))*r382);
  float r425=(r394>r93);
  if(r425!=0.0f) {
    r435=fma((((buffer2[(60u)*1+0])*r385)),r412,r86);
    r436=fma((((buffer2[(61u)*1+0])*r387)),r412,r87);
    r437=fma((((buffer2[(62u)*1+0])*r389)),r412,r88);
  }
  float next82_0=(fma((((buffer2[(56u)*1+0])*r385)),r394,r83));
  float next82_1=(fma((((buffer2[(57u)*1+0])*r387)),r394,r84));
  float next82_2=(fma((((buffer2[(58u)*1+0])*r389)),r394,r85));
  float next82_3=((r425!=0.0f?r435:r86));
  float next82_4=((r425!=0.0f?r436:r87));
  float next82_5=((r425!=0.0f?r437:r88));
  r83=next82_0;
  r84=next82_1;
  r85=next82_2;
  r86=next82_3;
  r87=next82_4;
  r88=next82_5;
  }
  float r442=r83;
  float r443=r84;
  float r444=r85;
  float r445=r86;
  float r446=r87;
  float r447=r88;
  float r448=((in.color.x)*(texture6.sample(sampler7,float2((in.uv.x),(in.uv.y))).x));
  float r449=((in.color.y)*(texture6.sample(sampler7,float2((in.uv.x),(in.uv.y))).y));
  float r450=((in.color.z)*(texture6.sample(sampler7,float2((in.uv.x),(in.uv.y))).z));
  float r453=((buffer2[(75u)*1+0])>r26);
  if(r453!=0.0f) {
    r454=fma(r442,r448,r445);
    r455=fma(r443,r449,r446);
    r456=fma(r444,r450,r447);
  }
  if(r453==0.0f) {
    r460=(((r442+r445))*r448);
    r461=(((r443+r446))*r449);
    r462=(((r444+r447))*r450);
  }
  float r463=(r453!=0.0f?r454:r460);
  float r464=(r453!=0.0f?r455:r461);
  float r465=(r453!=0.0f?r456:r462);
  float r469=((((buffer2[(59u)*1+0])*(in.color.w)))*(texture6.sample(sampler7,float2((in.uv.x),(in.uv.y))).w));
  colour.x=r463;
  colour.y=r464;
  colour.z=r465;
  colour.w=r469;
  return colour;
}
