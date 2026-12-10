#include <metal_stdlib>
using namespace metal;
struct volume_depth_vertex_out {
  float4 position [[position]];
};
vertex volume_depth_vertex_out volume_depth_vertex(
    uint vid [[vertex_id]],
    uint iid [[instance_id]],
    device const float* buffer0 [[buffer(0)]],
    device const float* buffer1 [[buffer(1)]],
    device const float* buffer2 [[buffer(2)]]) {
  volume_depth_vertex_out o;
  uint sb=0u;
  float r6=as_type<float>(0x3f000000u);
  uint r13=1u,r16=2u;
  float r19=as_type<float>(0x3f800000u);
  uint r21=48u,r26=3u,r29=2u,r32=1u;
  float r39=0.0f;
  uint r40=4u;
  float r52=0.0f;
  uint r53=8u;
  float r65=0.0f;
  uint r66=12u;
  float r78=0.0f,r90=0.0f,r102=0.0f,r114=0.0f,r126=0.0f;
  uint r10=((((buffer1[(79u)*1+0])>r6))!=0.0f?(3u):(6u));
  uint r11=(uint((long(vid)))*r10);
  float r12=buffer0[r11*1+0];
  float r15=buffer0[((r11+r13))*1+0];
  float r18=buffer0[((r11+r16))*1+0];
  uint r22=(uint((long(iid)))*r21);
  float r25=((buffer1[(83u)*1+0])>r6);
  if(r25!=0.0f) {
    r39=fma(r19,(buffer2[((r22+r26))*1+0]),(fma(r18,(buffer2[((r22+r29))*1+0]),(fma(r15,(buffer2[((r22+r32))*1+0]),((r12*(buffer2[r22*1+0]))))))));
    uint r41=(r22+r40);
    r52=fma(r19,(buffer2[((r41+r26))*1+0]),(fma(r18,(buffer2[((r41+r29))*1+0]),(fma(r15,(buffer2[((r41+r32))*1+0]),((r12*(buffer2[r41*1+0]))))))));
    uint r54=(r22+r53);
    r65=fma(r19,(buffer2[((r54+r26))*1+0]),(fma(r18,(buffer2[((r54+r29))*1+0]),(fma(r15,(buffer2[((r54+r32))*1+0]),((r12*(buffer2[r54*1+0]))))))));
    uint r67=(r22+r66);
    r78=fma(r19,(buffer2[((r67+r26))*1+0]),(fma(r18,(buffer2[((r67+r29))*1+0]),(fma(r15,(buffer2[((r67+r32))*1+0]),((r12*(buffer2[r67*1+0]))))))));
  }
  if(r25==0.0f) {
    r90=fma(r19,(buffer1[(3u)*1+0]),(fma(r18,(buffer1[(2u)*1+0]),(fma(r15,(buffer1[(1u)*1+0]),((r12*(buffer1[(0u)*1+0]))))))));
    r102=fma(r19,(buffer1[(7u)*1+0]),(fma(r18,(buffer1[(6u)*1+0]),(fma(r15,(buffer1[(5u)*1+0]),((r12*(buffer1[(4u)*1+0]))))))));
    r114=fma(r19,(buffer1[(11u)*1+0]),(fma(r18,(buffer1[(10u)*1+0]),(fma(r15,(buffer1[(9u)*1+0]),((r12*(buffer1[(8u)*1+0]))))))));
    r126=fma(r19,(buffer1[(15u)*1+0]),(fma(r18,(buffer1[(14u)*1+0]),(fma(r15,(buffer1[(13u)*1+0]),((r12*(buffer1[(12u)*1+0]))))))));
  }
  float r127=(r25!=0.0f?r39:r90);
  float r128=(r25!=0.0f?r52:r102);
  float r129=(r25!=0.0f?r65:r114);
  float r130=(r25!=0.0f?r78:r126);
  o.position.x=r127;
  o.position.y=r128;
  o.position.z=r129;
  o.position.w=r130;
  return o;
}
fragment float4 volume_depth_fragment(
    volume_depth_vertex_out in [[stage_in]]) {
  float4 colour;
  uint sb=0u;
  float r3=as_type<float>(0x3f800000u);
  uint r9=16u,r11=255u;
  float r14=as_type<float>(0x437f0000u);
  uint r16=8u,r21=0u;
  long r8=long((fma((min((max((in.position.z),(as_type<float>(0x0u)))),r3)),(as_type<float>(0x4b7fffffu)),(as_type<float>(0x3f000000u)))));
  long r10=as_type<long>(ulong(r8)>>(long(r9)&63));
  sb|=(r9>63u)?4u:0u;
  float r15=(r14==0.0f?0.0f:(float(((uint(r10)&r11))))/r14);
  long r17=as_type<long>(ulong(r8)>>(long(r16)&63));
  sb|=(r16>63u)?4u:0u;
  float r20=(r14==0.0f?0.0f:(float(((uint(r17)&r11))))/r14);
  long r22=as_type<long>(ulong(r8)>>(long(r21)&63));
  sb|=(r21>63u)?4u:0u;
  float r25=(r14==0.0f?0.0f:(float(((uint(r22)&r11))))/r14);
  colour.x=r15;
  colour.y=r20;
  colour.z=r25;
  colour.w=r3;
  return colour;
}
