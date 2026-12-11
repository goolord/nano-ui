{-# LANGUAGE StrictData #-}
{-# OPTIONS_HADDOCK not-home #-}

-- | Pure-Haskell HLSL (Shader Model 4.0/5.0) fragment shader emitter for
-- 'ShaderIR', matching the Windows Direct3D 11 backend in @nano-ui-sdl@.
--
-- Every user uniform field carries an explicit @packoffset(cN.comp)@ derived
-- from its std140 byte offset (after the 48-byte @uRect@/@uUvRect@/@uMeta@
-- system header) so the constant buffer layout matches the core's packed
-- std140 bytes exactly.
module NanoUI.Shader.Internal.Emit.Hlsl
  ( emitHlsl
  ) where

import Data.Text (Text)
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Builder (Builder)
import Data.Text.Lazy.Builder qualified as TB
import NanoUI.Internal.Uniforms (GpuType (..), UniformField (..))
import NanoUI.Shader.Internal.Emit.CLike (CLikeDialect (..), emitCLikeNodes, intB, nodeVar)
import NanoUI.Shader.Internal.IR

-- | Emit an HLSL pixel shader with entrypoint @main@ for Direct3D 11.
emitHlsl :: ShaderIR -> Text
emitHlsl ir = TL.toStrict . TB.toLazyText $ mconcat
  [ "struct PSIn {\n"
  , "  float4 pos : SV_POSITION;\n"
  , "  float4 vColor : COLOR0;\n"
  , "  float2 vUV : TEXCOORD0;\n"
  , "};\n"
  , hlslCBuffer (irUniforms ir)
  , if irNeedsInput ir
      then
        "Texture2D uInput : register(t0);\n"
          <> "SamplerState uSampler : register(s0);\n"
          <> "float4 nanoSampleInput(float2 uv) {\n"
          <> "  float4 s = uInput.SampleLevel(uSampler, uv, 0.0);\n"
          <> "  return float4(min(s.rgb / max(s.a, 1e-5), (float3)1.0), s.a);\n"
          <> "}\n"
      else ""
  , "float4 main(PSIn input) : SV_TARGET {\n"
  , emitCLikeNodes hlslDialect 0 (irNodes ir)
  , "  return " <> nodeVar 0 (irOutput ir) <> ";\n"
  , "}\n"
  ]

hlslDialect :: CLikeDialect
hlslDialect =
  CLikeDialect
    { cdType = hlslType
    , cdSysField = \case
        SysRect -> "uRect"
        SysUvRect -> "uUvRect"
        SysMeta -> "uMeta"
        SysVColor -> "input.vColor"
        SysVUv -> "input.vUV"
    , cdUniform = \i gt -> case gt of
        GBool -> "(u_" <> intB i <> " != 0)"
        _ -> "u_" <> intB i
    , cdFract = \a -> "frac(" <> a <> ")"
    , cdMix = \a b c -> "lerp(" <> a <> ", " <> b <> ", " <> c <> ")"
    , cdSplat = \ct a -> "((" <> hlslType ct <> ")(" <> a <> "))"
    , cdMod = \a b -> "(" <> a <> " - " <> b <> " * floor(" <> a <> " / " <> b <> "))"
    , cdAtan2 = \a b -> "atan2(" <> a <> ", " <> b <> ")"
    , cdSampleInput = \uv -> "nanoSampleInput(" <> uv <> ")"
    }

hlslCBuffer :: [UniformField] -> Builder
hlslCBuffer fields =
  "cbuffer NanoShaderBlock : register(b0) {\n"
    <> "  float4 uRect : packoffset(c0);\n"
    <> "  float4 uUvRect : packoffset(c1);\n"
    <> "  float4 uMeta : packoffset(c2);\n"
    <> mconcat (zipWith emitField [0 :: Int ..] fields)
    <> "};\n"
  where
    emitField i uf =
      let absOff = 48 + ufOffset uf
          reg = absOff `quot` 16
          comp = (absOff `rem` 16) `quot` 4
          pack = case ufType uf of
            GVec4 -> "c" <> intB reg
            _ -> "c" <> intB reg <> "." <> compSuffix comp
       in "  " <> hlslUniformType (ufType uf) <> " u_" <> intB i <> " : packoffset(" <> pack <> ");\n"

    compSuffix :: Int -> Builder
    compSuffix 0 = "x"
    compSuffix 1 = "y"
    compSuffix 2 = "z"
    compSuffix _ = "w"

hlslUniformType :: GpuType -> Builder
hlslUniformType gt = case gt of
  GFloat -> "float"
  GInt32 -> "int"
  GUInt32 -> "uint"
  GBool -> "int"
  GVec2 -> "float2"
  GVec3 -> "float3"
  GVec4 -> "float4"

hlslType :: IRType -> Builder
hlslType ty = case ty of
  TFloat -> "float"
  TInt -> "int"
  TUInt -> "uint"
  TBool -> "bool"
  TVec2 -> "float2"
  TVec3 -> "float3"
  TVec4 -> "float4"
