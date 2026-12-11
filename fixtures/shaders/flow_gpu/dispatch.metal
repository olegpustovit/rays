#include <metal_stdlib>
using namespace metal;
kernel void dispatch_arguments(
    device const uint* buffer0 [[buffer(0)]],
    device const uint* buffer1 [[buffer(1)]],
    device uint* buffer2 [[buffer(2)]],
    uint lid [[thread_position_in_threadgroup]]) {
  uint sb=0u;
  uint r4=1u,r5=0u,r27=1u,r29=0u,r33=1u;
  long r36=0;
  uint r37=1u,r43=0u;
  long r6=long(buffer1[r5*1+0]);
  long r8=long(buffer1[r4*1+0]);
  long r11=long(buffer1[(2u)*1+0]);
  long r12=(r11==0?0:r11==-1?as_type<long>(0ul-ulong((as_type<long>(ulong((long(buffer0[r5*1+0])))*ulong(r8))))):(as_type<long>(ulong((long(buffer0[r5*1+0])))*ulong(r8)))/r11);
  sb|=(r11==0)?2u:0u;
  long r16=long(buffer1[(3u)*1+0]);
  long r17=as_type<long>(ulong(r16)-ulong(long(r4)));
  long r19=(r16==0?0:r16==-1?as_type<long>(0ul-ulong((as_type<long>(ulong(((((r6<r12?1.0f:0.0f))!=0.0f?r6:r12)))+ulong(r17))))):(as_type<long>(ulong(((((r6<r12?1.0f:0.0f))!=0.0f?r6:r12)))+ulong(r17)))/r16);
  sb|=(r16==0)?2u:0u;
  long r21=long(buffer1[(4u)*1+0]);
  float r25=(((r21>long(r5)?1.0f:0.0f))!=0.0f&&((r19>long((65535u))?1.0f:0.0f))!=0.0f);
  float r26=((long(lid))==long(r5)?1.0f:0.0f);
  if(r26!=0.0f) {
    if(r25==0.0f) {
      r29=(((r19<long(r27)?1.0f:0.0f))!=0.0f?r27:uint(r19));
    }
    uint r32=(buffer2[(0u)]=((r25!=0.0f?uint(r21):r29)),1u);
    if(r25!=0.0f) {
      long r34=as_type<long>(ulong(r21)-ulong(long(r33)));
      r36=(r21==0?0:r21==-1?as_type<long>(0ul-ulong((as_type<long>(ulong(r19)+ulong(r34))))):(as_type<long>(ulong(r19)+ulong(r34)))/r21);
      sb|=(r21==0)?2u:0u;
    }
    uint r39=(buffer2[r37]=((r25!=0.0f?uint(r36):r37)),1u);
    uint r41=(buffer2[(2u)]=r37,1u);
    uint r42=(r39+r41);
    r43=(r32+r42);
  }
  uint r44=(r26!=0.0f?r43:r5);
  (void)float(r44);
}
