#include <metal_stdlib>
using namespace metal;
kernel void volume_light(
    device const float* buffer0 [[buffer(0)]],
    device const float* buffer1 [[buffer(1)]],
    device float* buffer2 [[buffer(2)]],
    uint gid [[thread_position_in_grid]],
    uint lid [[thread_position_in_threadgroup]]) {
  uint sb=0u;
  float r38=as_type<float>(0x3f000000u),r54=as_type<float>(0x3f800000u),r104=0.0f,r105=0.0f,r106=0.0f,r107=0.0f;
  uint r131=1u;
  float r132=0.0f;
  uint r133=256u;
  long r135=0;
  uint r140=0u;
  float r141=0.0f;
  uint r142=16u;
  long r144=0;
  float r146=0.0f;
  uint r147=3u;
  float r149=as_type<float>(0x3f800000u);
  uint r151=1u,r155=2u,r158=0u,r159=0u;
  int r160=0;
  uint r161=0,r509=0u,r510=0u;
  long r0=long(gid);
  float r6=buffer0[(72u)*1+0];
  float r8=buffer0[(73u)*1+0];
  float r10=buffer0[(74u)*1+0];
  long r11=long(r6);
  long r12=long(r8);
  long r13=long(r10);
  long r14=as_type<long>(ulong(r12)*ulong(r13));
  long r15=as_type<long>(ulong(r11)*ulong(r14));
  float r16=(r0<r15?1.0f:0.0f);
  if(r16!=0.0f) {
    long r17=(r11==0||r11==-1?0:r0%r11);
    sb|=(r11==0)?2u:0u;
    long r18=(r11==0?0:r11==-1?as_type<long>(0ul-ulong(r0)):r0/r11);
    sb|=(r11==0)?2u:0u;
    long r19=(r12==0||r12==-1?0:r18%r12);
    sb|=(r12==0)?2u:0u;
    long r20=as_type<long>(ulong(r11)*ulong(r12));
    long r21=(r20==0?0:r20==-1?as_type<long>(0ul-ulong(r0)):r0/r20);
    sb|=(r20==0)?2u:0u;
    float r23=buffer0[(64u)*1+0];
    float r25=buffer0[(65u)*1+0];
    float r27=buffer0[(66u)*1+0];
    float r29=buffer0[(68u)*1+0];
    float r31=buffer0[(69u)*1+0];
    float r33=buffer0[(70u)*1+0];
    float r34=(r23+r29);
    float r35=(r25+r31);
    float r36=(r27+r33);
    float r42=(r23+(((((float(r17))+r38))*((r6==0.0f?0.0f:r29/r6)))));
    float r47=(r25+(((((float(r19))+r38))*((r8==0.0f?0.0f:r31/r8)))));
    float r52=(r27+(((((float(r21))+r38))*((r10==0.0f?0.0f:r33/r10)))));
    float r65=fma(r54,(buffer0[(19u)*1+0]),(fma(r52,(buffer0[(18u)*1+0]),(fma(r47,(buffer0[(17u)*1+0]),((r42*(buffer0[(16u)*1+0]))))))));
    float r77=fma(r54,(buffer0[(23u)*1+0]),(fma(r52,(buffer0[(22u)*1+0]),(fma(r47,(buffer0[(21u)*1+0]),((r42*(buffer0[(20u)*1+0]))))))));
    float r89=fma(r54,(buffer0[(27u)*1+0]),(fma(r52,(buffer0[(26u)*1+0]),(fma(r47,(buffer0[(25u)*1+0]),((r42*(buffer0[(24u)*1+0]))))))));
    float r101=fma(r54,(buffer0[(31u)*1+0]),(fma(r52,(buffer0[(30u)*1+0]),(fma(r47,(buffer0[(29u)*1+0]),((r42*(buffer0[(28u)*1+0]))))))));
    r104=((fabs(r101))>(as_type<float>(0x2b8cbcccu)));
    if(r104!=0.0f) {
      r105=(r101==0.0f?0.0f:r65/r101);
      r106=(r101==0.0f?0.0f:r77/r101);
      r107=(r101==0.0f?0.0f:r89/r101);
    }
    float r108=(r104!=0.0f?r105:r65);
    float r109=(r104!=0.0f?r106:r77);
    float r110=(r104!=0.0f?r107:r89);
    float r112=buffer0[(67u)*1+0];
    float r125=((buffer0[(76u)*1+0])+(buffer0[(80u)*1+0]));
    float r126=((buffer0[(77u)*1+0])+(buffer0[(81u)*1+0]));
    float r127=((buffer0[(78u)*1+0])+(buffer0[(82u)*1+0]));
    long r130=long((buffer0[(83u)*1+0]));
    r132=(r130<long(r131)?1.0f:0.0f);
    if(r132==0.0f) {
      r135=(((r130>long(r133)?1.0f:0.0f))!=0.0f?long(r133):r130);
    }
    long r136=(r132!=0.0f?long(r131):r135);
    long r139=long((buffer0[(75u)*1+0]));
    r141=(r139<long(r140)?1.0f:0.0f);
    if(r141==0.0f) {
      r144=(((r139>long(r142)?1.0f:0.0f))!=0.0f?long(r142):r139);
    }
    long r145=(r141!=0.0f?long(r140):r144);
    r146=(r145==long(r140)?1.0f:0.0f);
    if(r146!=0.0f) {
      uint r148=(uint(r0)*r147);
      uint r150=(buffer2[r148]=r149,1u);
      uint r153=(buffer2[((r148+r151))]=r149,1u);
      uint r157=(buffer2[((r148+r155))]=r149,1u);
      r158=(((r150+r153))+r157);
    }
    if(r146==0.0f) {
      bool over160=r145>long(r159) && ulong(r145-long(r159))>4096uL;
      sb|=over160?1u:0u;
      r161=r159;
      for(r160=long(r159);r160<(over160?long(r159):r145);r160++){
  uint r162=20u,r167=1u,r172=2u;
  float r179=0.0f,r184=0.0f,r186=as_type<float>(0xbf800000u),r196=0.0f,r197=0.0f,r198=0.0f,r200=0.0f,r201=0.0f,r202=0.0f,r203=0.0f,r204=as_type<float>(0x0u),r205=0.0f;
  float r206=0.0f,r207=0.0f,r212=as_type<float>(0x0u),r264=as_type<float>(0x2b8cbcccu),r265=0.0f,r266=0.0f,r267=0.0f,r268=0.0f,r269=as_type<float>(0x0u),r270=as_type<float>(0x3f800000u),r275=0.0f,r278=0.0f;
  float r281=0.0f,r287=0.0f,r296=0.0f,r300=0.0f,r303=0.0f,r309=0.0f,r318=0.0f,r322=0.0f,r325=0.0f,r331=0.0f,r340=0.0f,r346=0.0f;
  float r347=0.0f,r353=0.0f;
  uint r357=0u;
  int r358=0;
  float r359=0,r485=0.0f;
  uint r490=3u,r507=0u;
  if(r16!=0.0f) {
    if(r146==0.0f) {
      uint r163=(uint(r160)*r162);
      uint r165=((128u)+r163);
      uint r168=(r165+r167);
      float r169=buffer0[r168*1+0];
      float r171=buffer0[((r168+r167))*1+0];
      float r174=buffer0[((r168+r172))*1+0];
      float r175=(r169-r108);
      float r176=(r171-r109);
      float r177=(r174-r110);
      r179=((buffer0[r165*1+0])<(as_type<float>(0x3f000000u)));
      if(r179==0.0f) {
        r184=sqrt(fabs((fma(r177,r177,(fma(r176,r176,((r175*r175))))))));
      }
      float r185=(r179!=0.0f?(as_type<float>(0x7149f2cau)):r184);
      if(r179!=0.0f) {
        float r187=(r169*r186);
        float r188=(r171*r186);
        float r189=(r174*r186);
        float r195=rsqrt(fabs((max((fma(r189,r189,(fma(r188,r188,((r187*r187)))))),(as_type<float>(0x179abe15u))))));
        r196=(r187*r195);
        r197=(r188*r195);
        r198=(r189*r195);
      }
      if(r179==0.0f) {
        r200=(r185>(as_type<float>(0x2b8cbcccu)));
        if(r200!=0.0f) {
          r201=(r185==0.0f?0.0f:r175/r185);
          r202=(r185==0.0f?0.0f:r176/r185);
          r203=(r185==0.0f?0.0f:r177/r185);
        }
        r205=(r200!=0.0f?r201:r204);
        r206=(r200!=0.0f?r202:r204);
        r207=(r200!=0.0f?r203:r204);
      }
      float r208=(r179!=0.0f?r196:r205);
      float r209=(r179!=0.0f?r197:r206);
      float r210=(r179!=0.0f?r198:r207);
      float r223=fma(r212,(buffer0[(35u)*1+0]),(fma(r210,(buffer0[(34u)*1+0]),(fma(r209,(buffer0[(33u)*1+0]),((r208*(buffer0[(32u)*1+0]))))))));
      float r235=fma(r212,(buffer0[(39u)*1+0]),(fma(r210,(buffer0[(38u)*1+0]),(fma(r209,(buffer0[(37u)*1+0]),((r208*(buffer0[(36u)*1+0]))))))));
      float r247=fma(r212,(buffer0[(43u)*1+0]),(fma(r210,(buffer0[(42u)*1+0]),(fma(r209,(buffer0[(41u)*1+0]),((r208*(buffer0[(40u)*1+0]))))))));
      float r263=sqrt(fabs((fma(r247,r247,(fma(r235,r235,((r223*r223))))))));
      r265=(r263>r264);
      if(r265!=0.0f) {
        r266=(r263==0.0f?0.0f:r223/r263);
        r267=(r263==0.0f?0.0f:r235/r263);
        r268=(r263==0.0f?0.0f:r247/r263);
      }
      float r271=(r265!=0.0f?r266:r269);
      float r272=(r265!=0.0f?r267:r270);
      float r273=(r265!=0.0f?r268:r269);
      if(r265!=0.0f) {
        r275=(r263==0.0f?0.0f:(as_type<float>(0x3f800000u))/r263);
      }
      float r276=(r265!=0.0f?r275:r270);
      r278=((fabs(r271))<r264);
      if(r278!=0.0f) {
        r281=(((r42>=r23))!=0.0f&&((r42<=r34))!=0.0f);
        r287=(r281!=0.0f?(as_type<float>(0x7149f2cau)):(as_type<float>(0xbf800000u)));
      }
      if(r278==0.0f) {
        float r289=(r271==0.0f?0.0f:(as_type<float>(0x3f800000u))/r271);
        float r291=(((r23-r42))*r289);
        float r293=(((r34-r42))*r289);
        r296=(((r291<=r293))!=0.0f?r293:r291);
      }
      r300=((fabs(r272))<r264);
      if(r300!=0.0f) {
        r303=(((r47>=r25))!=0.0f&&((r47<=r35))!=0.0f);
        r309=(r303!=0.0f?(as_type<float>(0x7149f2cau)):(as_type<float>(0xbf800000u)));
      }
      if(r300==0.0f) {
        float r311=(r272==0.0f?0.0f:(as_type<float>(0x3f800000u))/r272);
        float r313=(((r25-r47))*r311);
        float r315=(((r35-r47))*r311);
        r318=(((r313<=r315))!=0.0f?r315:r313);
      }
      r322=((fabs(r273))<r264);
      if(r322!=0.0f) {
        r325=(((r52>=r27))!=0.0f&&((r52<=r36))!=0.0f);
        r331=(r325!=0.0f?(as_type<float>(0x7149f2cau)):(as_type<float>(0xbf800000u)));
      }
      if(r322==0.0f) {
        float r333=(r273==0.0f?0.0f:(as_type<float>(0x3f800000u))/r273);
        float r335=(((r27-r52))*r333);
        float r337=(((r36-r52))*r333);
        r340=(((r335<=r337))!=0.0f?r337:r335);
      }
      r346=(r185<(as_type<float>(0x6fa18f08u)));
      if(r346!=0.0f) {
        r347=(r185*r263);
      }
      float r351=min((max((min(((r278!=0.0f?r287:r296)),(min(((r300!=0.0f?r309:r318)),((r322!=0.0f?r331:r340)))))),r212)),((r346!=0.0f?r347:(as_type<float>(0x7149f2cau)))));
      r353=(r265!=0.0f&&((r351>r212))!=0.0f);
      if(r353!=0.0f) {
        float r355=((float(r136))==0.0f?0.0f:r351/(float(r136)));
        bool over358=r136>long(r357) && ulong(r136-long(r357))>4096uL;
        sb|=over358?1u:0u;
        r359=(as_type<float>(0x0u));
        for(r358=long(r357);r358<(over358?long(r357):r136);r358++){
  float r361=as_type<float>(0x3f000000u),r392=as_type<float>(0x0u),r394=as_type<float>(0x3f800000u);
  uint r417=1u;
  float r419=0.0f;
  uint r420=1u,r421=0u;
  float r424=0.0f;
  uint r425=1u,r426=0u;
  float r429=0.0f;
  uint r430=1u,r431=0u;
  float r483=0.0f;
  if(r16!=0.0f) {
    if(r146==0.0f) {
      if(r353!=0.0f) {
        float r363=((((float(r358))+r361))*r355);
        float r380=buffer0[(72u)*1+0];
        float r382=buffer0[(73u)*1+0];
        float r384=buffer0[(74u)*1+0];
        long r385=long(r380);
        long r386=long(r382);
        long r387=long(r384);
        float r396=min((max((((((buffer0[(68u)*1+0])==0.0f?0.0f:(((((fma(r363,r271,r42))-(buffer0[(64u)*1+0])))*r380))/(buffer0[(68u)*1+0])))-r361)),r392)),((r380-r394)));
        float r403=min((max((((((buffer0[(69u)*1+0])==0.0f?0.0f:(((((fma(r363,r272,r47))-(buffer0[(65u)*1+0])))*r382))/(buffer0[(69u)*1+0])))-r361)),r392)),((r382-r394)));
        float r410=min((max((((((buffer0[(70u)*1+0])==0.0f?0.0f:(((((fma(r363,r273,r52))-(buffer0[(66u)*1+0])))*r384))/(buffer0[(70u)*1+0])))-r361)),r392)),((r384-r394)));
        long r411=long(floor(r396));
        long r412=r411;
        long r413=long(floor(r403));
        long r414=r413;
        long r415=long(floor(r410));
        long r416=r415;
        long r418=as_type<long>(ulong(r412)+ulong(long(r417)));
        r419=(r418<r385?1.0f:0.0f);
        if(r419==0.0f) {
          r421=(uint(r385)-r420);
        }
        uint r422=(r419!=0.0f?uint(r418):r421);
        long r423=as_type<long>(ulong(r414)+ulong(long(r417)));
        r424=(r423<r386?1.0f:0.0f);
        if(r424==0.0f) {
          r426=(uint(r386)-r425);
        }
        uint r427=(r424!=0.0f?uint(r423):r426);
        long r428=as_type<long>(ulong(r416)+ulong(long(r417)));
        r429=(r428<r387?1.0f:0.0f);
        if(r429==0.0f) {
          r431=(uint(r387)-r430);
        }
        uint r432=(r429!=0.0f?uint(r428):r431);
        float r434=(r396-(float(r412)));
        float r436=(r403-(float(r414)));
        uint r439=(uint(r386)*uint(r416));
        uint r440=(uint(r414)+r439);
        uint r441=(uint(r385)*r440);
        float r443=buffer1[((uint(r412)+r441))*1+0];
        float r447=fma(r434,(((buffer1[((r422+r441))*1+0])-r443)),r443);
        uint r448=(r427+r439);
        uint r449=(uint(r385)*r448);
        float r451=buffer1[((uint(r412)+r449))*1+0];
        float r457=fma(r436,(((fma(r434,(((buffer1[((r422+r449))*1+0])-r451)),r451))-r447)),r447);
        uint r458=(uint(r386)*r432);
        uint r459=(uint(r414)+r458);
        uint r460=(uint(r385)*r459);
        float r462=buffer1[((uint(r412)+r460))*1+0];
        float r466=fma(r434,(((buffer1[((r422+r460))*1+0])-r462)),r462);
        uint r467=(r427+r458);
        uint r468=(uint(r385)*r467);
        float r470=buffer1[((uint(r412)+r468))*1+0];
        r483=(r359+(((((((max((fma(((r410-(float(r416)))),(((fma(r436,(((fma(r434,(((buffer1[((r422+r468))*1+0])-r470)),r470))-r466)),r466))-r457)),r457)),r392))*r112))*r355))*r276)));
      }
    }
  }
  float next358_0=r483;
  r359=next358_0;
        }
        r485=r359;
      }
      uint r491=(((((uint(r160)*uint(r15)))+uint(r0)))*r490);
      float r493=((as_type<float>(0xbf800000u))*((r353!=0.0f?r485:(as_type<float>(0x0u)))));
      uint r496=(buffer2[r491]=(exp(((r493*r125)))),1u);
      uint r500=(buffer2[((r491+r167))]=(exp(((r493*r126)))),1u);
      uint r505=(buffer2[((r491+r172))]=(exp(((r493*r127)))),1u);
      uint r506=(((r496+r500))+r505);
      r507=(r161+r506);
    }
  }
  uint next160_0=r507;
  r161=next160_0;
      }
      r509=r161;
    }
    r510=(r146!=0.0f?r158:r509);
  }
  uint r512=(r16!=0.0f?r510:(0u));
  (void)float(r512);
}
