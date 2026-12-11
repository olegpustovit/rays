#include <metal_stdlib>
using namespace metal;
struct scene3_points_vertex_out {
  float4 position [[position]];
  float point_size [[point_size]];
  float4 color;
  float2 uv;
  float3 world;
  float3 normal;
};
vertex scene3_points_vertex_out scene3_points_vertex(
    uint vid [[vertex_id]],
    uint iid [[instance_id]],
    device const float* buffer0 [[buffer(0)]],
    device const float* buffer1 [[buffer(1)]],
    device const float* buffer2 [[buffer(2)]],
    device const float* buffer3 [[buffer(3)]],
    device const float* buffer4 [[buffer(4)]],
    device const uint* buffer5 [[buffer(5)]]) {
  scene3_points_vertex_out o;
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
  o.point_size=r22;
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
fragment float4 scene3_fragment(
    scene3_points_vertex_out in [[stage_in]],
    bool front [[front_facing]],
    device const float* buffer2 [[buffer(2)]]) {
  float4 colour;
  uint sb=0u;
  float r13=as_type<float>(0x3f800000u),r23=as_type<float>(0x3f000000u),r28=as_type<float>(0xbf800000u),r29=0.0f,r30=0.0f,r31=0.0f;
  uint r54=64u;
  float r77=as_type<float>(0x0u);
  uint r78=0u;
  int r79=0;
  float r80=0,r81=0,r82=0,r83=0,r84=0,r85=0,r451=0.0f,r452=0.0f,r453=0.0f,r457=0.0f,r458=0.0f,r459=0.0f;
  float r17=rsqrt(fabs((fma((in.normal.z),(in.normal.z),(fma((in.normal.y),(in.normal.y),(((in.normal.x)*(in.normal.x)))))))));
  float r18=((in.normal.x)*r17);
  float r19=((in.normal.y)*r17);
  float r20=((in.normal.z)*r17);
  float r27=((((buffer2[(74u)*1+0])>r23))!=0.0f&&((((front?1.0f:0.0f))==0.0f))!=0.0f);
  if(r27!=0.0f) {
    r29=(r18*r28);
    r30=(r19*r28);
    r31=(r20*r28);
  }
  float r32=(r27!=0.0f?r29:r18);
  float r33=(r27!=0.0f?r30:r19);
  float r34=(r27!=0.0f?r31:r20);
  float r41=((buffer2[(48u)*1+0])-(in.world.x));
  float r42=((buffer2[(49u)*1+0])-(in.world.y));
  float r43=((buffer2[(50u)*1+0])-(in.world.z));
  float r47=rsqrt(fabs((fma(r43,r43,(fma(r42,r42,((r41*r41))))))));
  float r48=(r41*r47);
  float r49=(r42*r47);
  float r50=(r43*r47);
  long r53=long((buffer2[(73u)*1+0]));
  long r56=(((r53<long(r54)?1.0f:0.0f))!=0.0f?r53:long(r54));
  bool over79=r56>long(r78) && ulong(r56-long(r78))>4096uL;
  sb|=over79?1u:0u;
  r80=(fma((buffer2[(52u)*1+0]),(buffer2[(69u)*1+0]),(buffer2[r54*1+0])));
  r81=(fma((buffer2[(53u)*1+0]),(buffer2[(70u)*1+0]),(buffer2[(65u)*1+0])));
  r82=(fma((buffer2[(54u)*1+0]),(buffer2[(71u)*1+0]),(buffer2[(66u)*1+0])));
  r83=r77;
  r84=r77;
  r85=r77;
  for(r79=long(r78);r79<(over79?long(r78):r56);r79++){
  uint r86=20u;
  float r90=as_type<float>(0x0u);
  uint r92=8u,r95=1u,r100=2u;
  float r105=as_type<float>(0xbf800000u),r113=0.0f,r114=0.0f,r115=0.0f,r117=0.0f,r125=as_type<float>(0x0u),r126=0.0f,r127=0.0f,r128=0.0f,r129=0.0f,r130=as_type<float>(0x0u),r131=0.0f;
  float r132=0.0f,r133=0.0f,r134=as_type<float>(0x3fc00000u);
  uint r136=9u,r140=2u,r144=1u;
  float r150=0.0f,r151=0.0f,r154=as_type<float>(0xbf800000u),r174=0.0f;
  uint r175=13u;
  float r178=0.0f;
  uint r182=14u;
  float r185=0.0f,r187=0.0f,r188=0.0f,r189=as_type<float>(0x0u);
  uint r190=1u,r195=2u,r198=8u,r201=9u;
  float r217=0.0f,r218=as_type<float>(0x0u),r220=as_type<float>(0x0u),r225=as_type<float>(0xbf800000u);
  uint r251=14u,r261=0u;
  int r262=0;
  float r263=0,r264=0,r265=0,r266=0,r355=0.0f,r360=0.0f,r365=0.0f,r366=0.0f,r367=0.0f,r368=as_type<float>(0x0u),r369=0.0f,r370=0.0f;
  float r371=0.0f,r372=0.0f,r373=0.0f,r374=0.0f,r375=0.0f;
  uint r380=4u;
  float r432=0.0f,r433=0.0f,r434=0.0f;
  uint r87=(uint(r79)*r86);
  uint r89=((84u)+r87);
  float r91=buffer2[r89*1+0];
  float r94=buffer2[((r89+r92))*1+0];
  uint r96=(r89+r95);
  float r97=buffer2[r96*1+0];
  float r99=buffer2[((r96+r95))*1+0];
  float r102=buffer2[((r96+r100))*1+0];
  float r104=(r91<(as_type<float>(0x3f000000u)));
  if(r104!=0.0f) {
    float r106=(r97*r105);
    float r107=(r99*r105);
    float r108=(r102*r105);
    float r112=rsqrt(fabs((fma(r108,r108,(fma(r107,r107,((r106*r106))))))));
    r113=(r106*r112);
    r114=(r107*r112);
    r115=(r108*r112);
  }
  if(r104==0.0f) {
    r117=(r91<(as_type<float>(0x40200000u)));
    if(r117!=0.0f) {
      float r118=(r97-(in.world.x));
      float r119=(r99-(in.world.y));
      float r120=(r102-(in.world.z));
      float r124=sqrt(fabs((fma(r120,r120,(fma(r119,r119,((r118*r118))))))));
      r126=(r124>r125);
      if(r126!=0.0f) {
        r127=(r124==0.0f?0.0f:r118/r124);
        r128=(r124==0.0f?0.0f:r119/r124);
        r129=(r124==0.0f?0.0f:r120/r124);
      }
      r131=(r126!=0.0f?r127:r130);
      r132=(r126!=0.0f?r128:r130);
      r133=(r126!=0.0f?r129:r130);
      uint r138=(((r91<r134))!=0.0f?r136:(15u));
      uint r139=(r89+r138);
      float r149=fma((((buffer2[((r139+r140))*1+0])*r124)),r124,(fma((buffer2[((r139+r144))*1+0]),r124,(buffer2[r139*1+0]))));
      r150=(r149>r125);
      if(r150!=0.0f) {
        r151=(r149==0.0f?0.0f:r94/r149);
      }
      float r153=(r150!=0.0f?r151:(as_type<float>(0x0u)));
      uint r158=(r89+r136);
      float r159=buffer2[r158*1+0];
      float r161=buffer2[((r158+r144))*1+0];
      float r163=buffer2[((r158+r140))*1+0];
      float r167=rsqrt(fabs((fma(r163,r163,(fma(r161,r161,((r159*r159))))))));
      float r173=fma(((r133*r154)),((r163*r167)),(fma(((r132*r154)),((r161*r167)),((((r131*r154))*((r159*r167)))))));
      r174=(r91>=r134);
      if(r174!=0.0f) {
        r178=(r173<(buffer2[((r89+r175))*1+0]));
        if(r178==0.0f) {
          r185=pow(fabs((max(r173,(as_type<float>(0x0u))))),(buffer2[((r89+r182))*1+0]));
        }
        r187=(r153*((r178!=0.0f?(as_type<float>(0x0u)):r185)));
      }
      r188=(r174!=0.0f?r187:r153);
    }
    if(r117==0.0f) {
      uint r191=(r89+r190);
      float r192=buffer2[r191*1+0];
      float r194=buffer2[((r191+r190))*1+0];
      float r197=buffer2[((r191+r195))*1+0];
      float r200=buffer2[((r89+r198))*1+0];
      uint r202=(r89+r201);
      float r203=buffer2[r202*1+0];
      float r205=buffer2[((r202+r190))*1+0];
      float r207=buffer2[((r202+r195))*1+0];
      float r211=rsqrt(fabs((fma(r207,r207,(fma(r205,r205,((r203*r203))))))));
      float r212=(r203*r211);
      float r213=(r205*r211);
      float r214=(r207*r211);
      r217=((fabs(r214))<(as_type<float>(0x3f7fbe77u)));
      float r222=(r217!=0.0f?r218:r220);
      float r223=(r217!=0.0f?r218:(as_type<float>(0x3f800000u)));
      float r224=(r217!=0.0f?(as_type<float>(0x3f800000u)):r220);
      float r228=fma(r223,r214,((r225*((r224*r213)))));
      float r231=fma(r224,r212,((r225*((r222*r214)))));
      float r234=fma(r222,r213,((r225*((r223*r212)))));
      float r238=rsqrt(fabs((fma(r234,r234,(fma(r231,r231,((r228*r228))))))));
      float r239=(r228*r238);
      float r240=(r231*r238);
      float r241=(r234*r238);
      float r244=fma(r213,r241,((r225*((r214*r240)))));
      float r247=fma(r214,r239,((r225*((r212*r241)))));
      float r250=fma(r212,r240,((r225*((r213*r239)))));
      long r255=long(round((sqrt(fabs((buffer2[((r89+r251))*1+0]))))));
      long r256=r255;
      long r258=(((r256<long(r190)?1.0f:0.0f))!=0.0f?long(r190):r256);
      long r259=as_type<long>(ulong(r258)*ulong(r258));
      float r260=float(r259);
      bool over262=r258>long(r261) && ulong(r258-long(r261))>4096uL;
      sb|=over262?1u:0u;
      r263=r189;
      r264=r189;
      r265=r189;
      r266=r189;
      for(r262=long(r261);r262<(over262?long(r261):r258);r262++){
  uint r267=0u;
  int r268=0;
  float r269=0,r270=0,r271=0,r272=0,r347=0.0f,r348=0.0f,r349=0.0f,r350=0.0f;
  if(r104==0.0f) {
    if(r117==0.0f) {
      bool over268=r258>long(r267) && ulong(r258-long(r267))>4096uL;
      sb|=over268?1u:0u;
      r269=r263;
      r270=r264;
      r271=r265;
      r272=r266;
      for(r268=long(r267);r268<(over268?long(r267):r258);r268++){
  float r274=as_type<float>(0x3f000000u);
  uint r283=12u,r287=13u;
  float r306=0.0f,r311=as_type<float>(0xbf800000u),r318=as_type<float>(0x0u);
  uint r320=15u,r322=2u,r326=1u;
  float r332=0.0f,r335=0.0f,r338=0.0f,r339=0.0f,r340=0.0f,r341=0.0f,r342=0.0f,r343=0.0f,r344=0.0f,r345=0.0f;
  if(r104==0.0f) {
    if(r117==0.0f) {
      float r276=float(r258);
      float r286=(((((r276==0.0f?0.0f:(((float(r268))+r274))/r276))-r274))*(buffer2[((r89+r283))*1+0]));
      float r290=(((((r276==0.0f?0.0f:(((float(r262))+r274))/r276))-r274))*(buffer2[((r89+r287))*1+0]));
      float r297=((fma(r290,r244,(fma(r286,r239,r192))))-(in.world.x));
      float r298=((fma(r290,r247,(fma(r286,r240,r194))))-(in.world.y));
      float r299=((fma(r290,r250,(fma(r286,r241,r197))))-(in.world.z));
      float r302=fma(r299,r299,(fma(r298,r298,((r297*r297)))));
      r306=(((r302>(as_type<float>(0x0u))))!=0.0f&&(as_type<float>(0x3f800000u))!=0.0f);
      if(r306!=0.0f) {
        float r307=sqrt(fabs(r302));
        float r308=(r307==0.0f?0.0f:r297/r307);
        float r309=(r307==0.0f?0.0f:r298/r307);
        float r310=(r307==0.0f?0.0f:r299/r307);
        uint r321=(r89+r320);
        float r331=fma((((buffer2[((r321+r322))*1+0])*r307)),r307,(fma((buffer2[((r321+r326))*1+0]),r307,(buffer2[r321*1+0]))));
        r332=(r331>r318);
        if(r332!=0.0f) {
          r335=(((r260*r331))==0.0f?0.0f:((r200*(max((fma(r214,((r310*r311)),(fma(r213,((r309*r311)),((r212*((r308*r311)))))))),r318))))/((r260*r331)));
        }
        float r337=(r332!=0.0f?r335:(as_type<float>(0x0u)));
        r338=fma(r308,r337,r269);
        r339=fma(r309,r337,r270);
        r340=fma(r310,r337,r271);
        r341=(r272+r337);
      }
      r342=(r306!=0.0f?r338:r269);
      r343=(r306!=0.0f?r339:r270);
      r344=(r306!=0.0f?r340:r271);
      r345=(r306!=0.0f?r341:r272);
    }
  }
  float next268_0=r342;
  float next268_1=r343;
  float next268_2=r344;
  float next268_3=r345;
  r269=next268_0;
  r270=next268_1;
  r271=next268_2;
  r272=next268_3;
      }
      r347=r269;
      r348=r270;
      r349=r271;
      r350=r272;
    }
  }
  float next262_0=r347;
  float next262_1=r348;
  float next262_2=r349;
  float next262_3=r350;
  r263=next262_0;
  r264=next262_1;
  r265=next262_2;
  r266=next262_3;
      }
      float r352=r263;
      float r353=r264;
      float r354=r265;
      r355=r266;
      r360=((sqrt(fabs((fma(r354,r354,(fma(r353,r353,((r352*r352)))))))))>r189);
      if(r360!=0.0f) {
        float r364=rsqrt(fabs((fma(r354,r354,(fma(r353,r353,((r352*r352))))))));
        r365=(r352*r364);
        r366=(r353*r364);
        r367=(r354*r364);
      }
      r369=(r360!=0.0f?r365:r368);
      r370=(r360!=0.0f?r366:r368);
      r371=(r360!=0.0f?r367:r368);
    }
    r372=(r117!=0.0f?r131:r369);
    r373=(r117!=0.0f?r132:r370);
    r374=(r117!=0.0f?r133:r371);
    r375=(r117!=0.0f?r188:r355);
  }
  float r376=(r104!=0.0f?r113:r372);
  float r377=(r104!=0.0f?r114:r373);
  float r378=(r104!=0.0f?r115:r374);
  float r379=(r104!=0.0f?r94:r375);
  uint r381=(r89+r380);
  float r382=buffer2[r381*1+0];
  float r384=buffer2[((r381+r95))*1+0];
  float r386=buffer2[((r381+r100))*1+0];
  float r391=((max((fma(r34,r378,(fma(r33,r377,((r32*r376)))))),r90))*r379);
  float r392=(r376+r48);
  float r393=(r377+r49);
  float r394=(r378+r50);
  float r398=rsqrt(fabs((fma(r394,r394,(fma(r393,r393,((r392*r392))))))));
  float r409=((pow(fabs((max((fma(r34,((r394*r398)),(fma(r33,((r393*r398)),((r32*((r392*r398)))))))),r90))),(buffer2[(68u)*1+0])))*r379);
  float r422=(r391>r90);
  if(r422!=0.0f) {
    r432=fma((((buffer2[(60u)*1+0])*r382)),r409,r83);
    r433=fma((((buffer2[(61u)*1+0])*r384)),r409,r84);
    r434=fma((((buffer2[(62u)*1+0])*r386)),r409,r85);
  }
  float next79_0=(fma((((buffer2[(56u)*1+0])*r382)),r391,r80));
  float next79_1=(fma((((buffer2[(57u)*1+0])*r384)),r391,r81));
  float next79_2=(fma((((buffer2[(58u)*1+0])*r386)),r391,r82));
  float next79_3=((r422!=0.0f?r432:r83));
  float next79_4=((r422!=0.0f?r433:r84));
  float next79_5=((r422!=0.0f?r434:r85));
  r80=next79_0;
  r81=next79_1;
  r82=next79_2;
  r83=next79_3;
  r84=next79_4;
  r85=next79_5;
  }
  float r439=r80;
  float r440=r81;
  float r441=r82;
  float r442=r83;
  float r443=r84;
  float r444=r85;
  float r445=((in.color.x)*r13);
  float r446=((in.color.y)*r13);
  float r447=((in.color.z)*r13);
  float r450=((buffer2[(75u)*1+0])>r23);
  if(r450!=0.0f) {
    r451=fma(r439,r445,r442);
    r452=fma(r440,r446,r443);
    r453=fma(r441,r447,r444);
  }
  if(r450==0.0f) {
    r457=(((r439+r442))*r445);
    r458=(((r440+r443))*r446);
    r459=(((r441+r444))*r447);
  }
  float r460=(r450!=0.0f?r451:r457);
  float r461=(r450!=0.0f?r452:r458);
  float r462=(r450!=0.0f?r453:r459);
  float r466=((((buffer2[(59u)*1+0])*(in.color.w)))*r13);
  colour.x=r460;
  colour.y=r461;
  colour.z=r462;
  colour.w=r466;
  return colour;
}
