namespace Aardvark.Opc

open Aardvark.Base

// Own module and own uniform names (Grey*) so nothing clashes with ShadowHighlightShader,
// which is [<AutoOpen>] and already declares MinValue/MaxValue/InstrumentImage/...
module GreyscaleShaders =
    open FShade
    open Aardvark.Rendering.Effects

    let greyRawSampler =
        sampler2d {
            texture uniform?GreyRawTexture
            filter Filter.MinMagLinear
            addressU WrapMode.Clamp
            addressV WrapMode.Clamp
        }

    let greyColormapSampler =
        sampler2d {
            texture uniform?GreyColormapTexture
            filter Filter.MinMagLinear
            addressU WrapMode.Clamp
            addressV WrapMode.Clamp
        }

    let greyDisplaySampler =
        sampler2d {
            texture uniform?GreyDisplayTexture
            filter Filter.MinMagLinear
            addressU WrapMode.Clamp
            addressV WrapMode.Clamp
        }

    type UniformScope with
        /// black point on the normalized [0,1] image
        member x.GreyMin : float32 = uniform?GreyMin
        /// white point on the normalized [0,1] image
        member x.GreyMax : float32 = uniform?GreyMax

    /// GPU path: raw float32 values -> black/white stretch -> colormap lookup.
    let greyscaleTransferFunction (v : Vertex) =
        fragment {
            let value = greyRawSampler.Sample(v.tc).X
            let range = max 0.000001f (uniform.GreyMax - uniform.GreyMin)
            let t = min 1.0f (max 0.0f ((value - uniform.GreyMin) / range))

            // texel-centre mapping so t = 0 and t = 1 hit the first and last LUT entries
            let u = (t * 255.0f + 0.5f) / 256.0f
            return greyColormapSampler.Sample(V2f(u, 0.5f))
        }

    /// CPU path: the texture is already stretched (and coloured), just show it.
    let greyscaleDisplay (v : Vertex) =
        fragment {
            return greyDisplaySampler.Sample(v.tc)
        }