#include <metal_stdlib>
using namespace metal;
kernel void chunk_extent(
    device const float* buffer0 [[buffer(0)]],
    device float* buffer1 [[buffer(1)]],
    device const uint* buffer2 [[buffer(2)]],
    uint gid [[thread_position_in_grid]],
    uint lid [[thread_position_in_threadgroup]]) {
  uint sb=0u;
  uint r5=1u,r7=0u,r9=1073741823u,r20=3u,r21=0u;
  float r22=0.0f,r23=0.0f;
  uint r25=1u;
  float r27=0.0f;
  uint r29=2u;
  float r31=0.0f,r34=0.0f,r37=0.0f;
  long r40=0,r41=0;
  float r42=0,r43=0,r44=0;
  uint r76=3u,r79=1u,r83=2u,r86=0u;
  long r0=long(gid);
  long r6=long(buffer2[r5*1+0]);
  uint r10=(uint((long(buffer2[r7*1+0])))&r9);
  float r13=((long(buffer2[(2u)*1+0]))==long(r5)?1.0f:0.0f);
  long r14=as_type<long>(ulong(r6)-ulong(long(r5)));
  long r16=(r6==0?0:r6==-1?as_type<long>(0ul-ulong((as_type<long>(ulong(long(r10))+ulong(r14))))):(as_type<long>(ulong(long(r10))+ulong(r14)))/r6);
  sb|=(r6==0)?2u:0u;
  float r19=(((r0<long(r10)?1.0f:0.0f))!=0.0f&&((r0<r6?1.0f:0.0f))!=0.0f);
  if(r19!=0.0f) {
    if(r13!=0.0f) {
      r21=(uint(r0)*r20);
      r22=buffer0[r21*1+0];
    }
    if(r13==0.0f) {
      r23=buffer0[r0*1+0];
    }
    float r24=(r13!=0.0f?r22:r23);
    if(r13!=0.0f) {
      r27=buffer0[((r21+r25))*1+0];
      r31=buffer0[((r21+r29))*1+0];
    }
    if(r13==0.0f) {
      r34=((fabs(r24))<=(as_type<float>(0x7f7fffffu)));
      r37=(r34!=0.0f?(as_type<float>(0x0u)):(as_type<float>(0x3f800000u)));
    }
    r41=r0;
    r42=r24;
    r43=((r13!=0.0f?r27:r24));
    r44=((r13!=0.0f?r31:r37));
    for(r40=long((0u));r40<r16;r40++){
  uint r45=3u,r46=0u;
  float r47=0.0f,r48=0.0f;
  uint r50=1u;
  float r52=0.0f;
  uint r54=2u;
  float r56=0.0f,r59=0.0f,r62=0.0f;
  long r64=0;
  float r65=0.0f,r66=0.0f,r67=0.0f,r70=0.0f;
  if(r19!=0.0f) {
    if(r13!=0.0f) {
      r46=(uint(r41)*r45);
      r47=buffer0[r46*1+0];
    }
    if(r13==0.0f) {
      r48=buffer0[r41*1+0];
    }
    float r49=(r13!=0.0f?r47:r48);
    if(r13!=0.0f) {
      r52=buffer0[((r46+r50))*1+0];
      r56=buffer0[((r46+r54))*1+0];
    }
    if(r13==0.0f) {
      r59=((fabs(r49))<=(as_type<float>(0x7f7fffffu)));
      r62=(r59!=0.0f?(as_type<float>(0x0u)):(as_type<float>(0x3f800000u)));
    }
    r64=as_type<long>(ulong(r41)+ulong(r6));
    r65=min(r42,r49);
    r66=max(r43,((r13!=0.0f?r52:r49)));
    r67=max(r44,((r13!=0.0f?r56:r62)));
    r70=(((((r64>=long(r10)?1.0f:0.0f))==0.0f))==0.0f);
  }
  bool stop40=r70!=0.0f;
  long next40_0=r64;
  float next40_1=r65;
  float next40_2=r66;
  float next40_3=r67;
  r41=next40_0;
  r42=next40_1;
  r43=next40_2;
  r44=next40_3;
  if(stop40)break;
    }
    uint r77=(uint(r0)*r76);
    uint r78=(buffer1[r77]=(r42),1u);
    uint r81=(buffer1[((r77+r79))]=(r43),1u);
    uint r85=(buffer1[((r77+r83))]=(r44),1u);
    r86=(((r78+r81))+r85);
  }
  uint r87=(r19!=0.0f?r86:r7);
  (void)float(r87);
}
