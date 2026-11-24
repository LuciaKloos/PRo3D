namespace Aardvark.Opc

open System
open System.IO

open Aardvark.Base
open Aardvark.Rendering
open Aardvark.SceneGraph
open Aardvark.Application
open Aardvark.Application.Slim
open Aardvark.Data.Opc
open Aardvark.GeoSpatial.Opc
open Aardvark.GeoSpatial.Opc.Load

open FSharp.Data.Adaptive
open MBrace.FsPickler

open PRo3D.Core

module CoreSg = Aardvark.SceneGraph.SgFSharp.Sg

type Midtone =
    {
        low : float32
        mid : float32
        high : float32
    }

module Midtone =
    let init : Midtone =
        {
            low = (84.0f/255.0f)
            mid = ((84.0f/255.0f) + (168.0f/255.0f)) * 0.5f
            high = (168.0f/255.0f)
        }

type HighlightAdjustment = 
    { 
        amount  :   float32
        tone    :   float32
        radius  :   float32
    }

type ShadowAdjustment = 
    { 
        amount  :   float32
        tone    :   float32
        radius  :   float32
    }
    
type BlackWhiteClip =
    {
        blackClipPercentile : aval<float32>
        whiteClipPercentile : aval<float32>
    }

type ShadowsHighlightsAdjustmentsRenderSettings =
    {
        highlightAdjustments : HighlightAdjustment
        shadowAdjustments : ShadowAdjustment
        blackWhiteClip : BlackWhiteClip
    }

[<AutoOpen>]
module ShadowHighlightShader =

    open Aardvark.Base
    open Aardvark.Rendering
    open Aardvark.Rendering.Effects
    
    open FShade

    
    let rgbCompositeSampler =
        sampler2d {
            texture uniform?RgbCompositeTexture
            filter Filter.MinMagMipLinear
            addressU WrapMode.Clamp
            addressV WrapMode.Clamp
        }

    let shadowsHighlightsMaskSampler =
        sampler2d {
            texture uniform?ShadowsHighlightsMaskTexture
            filter Filter.MinMagMipLinear
            addressU WrapMode.Clamp
            addressV WrapMode.Clamp
        }

    
    let midtoneMaskSampler =
        sampler2d {
            texture uniform?MidtoneMaskTexture
            filter Filter.MinMagMipPoint
            addressU WrapMode.Clamp
            addressV WrapMode.Clamp
        }


    type UniformScope with
        member x.Brightness : float32 = uniform?Brightness
        member x.Saturation : float32 = uniform?Saturation
        
        member x.HighlightAmount : float32 = uniform?HighlightAmount
        member x.HighlightTone : float32 = uniform?HighlightTone
        member x.HighlightRadius : float32 = uniform?HighlightRadius
        member x.ShadowAmount : float32 = uniform?ShadowAmount
        member x.ShadowTone : float32 = uniform?ShadowTone
        member x.ShadowRadius : float32  = uniform?ShadowRadius
        
        member x.BlurDirection : V2f = uniform?BlurDirection
        member x.BlurTextureSize : V2f = uniform?BlurTextureSize
        member x.BlurShadowRadius : float32 = uniform?BlurShadowRadius
        member x.BlurHighlightRadius : float32 = uniform?BlurHighlightRadius

        member x.MidtoneContrastAdjustment : float32 = uniform?MidtoneContrastAdjustment
        member x.Midpoint : float32 = uniform?Midpoint

    let boxBlur (v : Vertex) =
        fragment {
            let sizeX = max 1.0f uniform.BlurTextureSize.X
            let sizeY = max 1.0f uniform.BlurTextureSize.Y

            let shadowScale =
                max 0.0f uniform.BlurShadowRadius / 4.0f

            let highlightScale =
                max 0.0f uniform.BlurHighlightRadius / 4.0f

            let shadowStep =
                V2f(
                    uniform.BlurDirection.X * shadowScale / sizeX,
                    uniform.BlurDirection.Y * shadowScale / sizeY
                )

            let highlightStep =
                V2f(
                    uniform.BlurDirection.X * highlightScale / sizeX,
                    uniform.BlurDirection.Y * highlightScale / sizeY
                )

            let centre =
                shadowsHighlightsMaskSampler.Sample(v.tc)

            let shadowBlur =
                (centre.X +
                 shadowsHighlightsMaskSampler.Sample(v.tc - shadowStep).X +
                 shadowsHighlightsMaskSampler.Sample(v.tc + shadowStep).X +
                 shadowsHighlightsMaskSampler.Sample(v.tc - 2.0f * shadowStep).X +
                 shadowsHighlightsMaskSampler.Sample(v.tc + 2.0f * shadowStep).X +
                 shadowsHighlightsMaskSampler.Sample(v.tc - 3.0f * shadowStep).X +
                 shadowsHighlightsMaskSampler.Sample(v.tc + 3.0f * shadowStep).X +
                 shadowsHighlightsMaskSampler.Sample(v.tc - 4.0f * shadowStep).X +
                 shadowsHighlightsMaskSampler.Sample(v.tc + 4.0f * shadowStep).X) / 9.0f

            let highlightBlur =
                (centre.Y +
                 shadowsHighlightsMaskSampler.Sample(v.tc - highlightStep).Y +
                 shadowsHighlightsMaskSampler.Sample(v.tc + highlightStep).Y +
                 shadowsHighlightsMaskSampler.Sample(v.tc - 2.0f * highlightStep).Y +
                 shadowsHighlightsMaskSampler.Sample(v.tc + 2.0f * highlightStep).Y +
                 shadowsHighlightsMaskSampler.Sample(v.tc - 3.0f * highlightStep).Y +
                 shadowsHighlightsMaskSampler.Sample(v.tc + 3.0f * highlightStep).Y +
                 shadowsHighlightsMaskSampler.Sample(v.tc - 4.0f * highlightStep).Y +
                 shadowsHighlightsMaskSampler.Sample(v.tc + 4.0f * highlightStep).Y) / 9.0f

            return V4f(shadowBlur, highlightBlur, 0.0f, 1.0f)
        }

    [<ReflectedDefinition>]
    let applyShadowsHighlights
        (c : float32)
        (shadowMask : float32)
        (highlightMask : float32)
        (highlightAmount : float32)
        (shadowAmount : float32) =
        let exponent = 2.8f   // Gamma.init.exponent
        let hStrength = min 1.0f (max 0.0f (highlightAmount * highlightMask))
        let sStrength = min 1.0f (max 0.0f (shadowAmount * shadowMask))
        let hDelta = hStrength * (pow c exponent - c)
        let sDelta = sStrength * ((1.0f - pow (1.0f - c) exponent) - c)
        min 1.0f (max 0.0f (c + hDelta + sDelta))

    let hshColorsAdjustment (v : Vertex) =
        fragment {
            let src = rgbCompositeSampler.Sample(v.tc)

            let shadowMask = shadowsHighlightsMaskSampler.Sample(v.tc).X
            let highlightMask = shadowsHighlightsMaskSampler.Sample(v.tc).Y

            let hAmt = uniform.HighlightAmount
            let sAmt = uniform.ShadowAmount

            let rgb =
                V4f(applyShadowsHighlights src.X shadowMask highlightMask hAmt sAmt,
                    applyShadowsHighlights src.Y shadowMask highlightMask hAmt sAmt,
                    applyShadowsHighlights src.Z shadowMask highlightMask hAmt sAmt,
                    src.W)

            
            let remapClampNormalize =

                let midtoneMask = midtoneMaskSampler.Sample(v.tc).X
                let midtoneGain = uniform.MidtoneContrastAdjustment

                let slider = min 1.0f (max -1.0f midtoneGain)
                let gain = 1.0f + slider
                let midpoint = uniform.Midpoint

                let offset = midpoint * (1.0f - gain)

                let rTarget = min 1.0f (max 0.0f (gain * rgb.X + offset))
                let gTarget = min 1.0f (max 0.0f (gain * rgb.Y + offset))
                let bTarget = min 1.0f (max 0.0f (gain * rgb.Z + offset))

                let rCorrected = min 1.0f (max 0.0f (rgb.X + midtoneMask * (rTarget - rgb.X)))
                let gCorrected = min 1.0f (max 0.0f (rgb.Y + midtoneMask * (gTarget - rgb.Y)))
                let bCorrected = min 1.0f (max 0.0f (rgb.Z + midtoneMask * (bTarget - rgb.Z)))

                let luminance =
                    0.2126f * rCorrected +
                    0.7152f * gCorrected +
                    0.0722f * bCorrected


                let saturationGain = 1.0f + uniform?Saturation

                let rSaturated =
                    min 1.0f (max 0.0f (luminance + saturationGain * (rCorrected - luminance)))

                let gSaturated =
                    min 1.0f (max 0.0f (luminance + saturationGain * (gCorrected - luminance)))

                let bSaturated =
                    min 1.0f (max 0.0f (luminance + saturationGain * (bCorrected - luminance)))

                let brightness = min 1.0f (max -1.0f uniform.Brightness)    

                // nonlinear brightening: move toward sqrt(c) (or toward c*c)
                let r = (if (brightness > 0.0f) then (rSaturated + brightness * (sqrt(rSaturated) - rSaturated)) else (rSaturated + (-brightness) * (rSaturated * rSaturated - rSaturated)))
                let g = (if (brightness > 0.0f) then (gSaturated + brightness * (sqrt(gSaturated) - gSaturated)) else (gSaturated + (-brightness) * (gSaturated * gSaturated - gSaturated)))
                let b = (if (brightness > 0.0f) then (bSaturated + brightness * (sqrt(bSaturated) - bSaturated)) else (bSaturated + (-brightness) * (bSaturated * bSaturated - bSaturated)))
                  
                V4f(r, g, b, rgb.W)

            return remapClampNormalize
          
        }

    let hshShadowsHighlights (v : Vertex) =
        fragment {
            let rgb = rgbCompositeSampler.Sample(v.tc)

            let luminance =
                0.2126f * rgb.X +
                0.7152f * rgb.Y +
                0.0722f * rgb.Z

            let highlightStart =
                1.0f - min 1.0f (max 0.0f uniform.HighlightTone)

            let rawHighlightMask =
                if rgb.W > 0.0f then smoothstep highlightStart 1.0f luminance
                else 0.0f

            let shadowEnd =
                min 1.0f (max 0.0f uniform.ShadowTone)

            let rawShadowMask =
                if rgb.W > 0.0f then 1.0f - smoothstep 0.0f shadowEnd luminance
                else 0.0f

            // R = shadow, G = highlight
            return V4f(rawShadowMask, rawHighlightMask, 0.0f, 1.0f)
        }

/// Testbed for the fullscreen shadow/highlight pass (PRo3D.Core.ShadowHighlight, see
/// docs/ShadowHighlight.md). The surfaces go through the same path as in PRo3D: rendered
/// offscreen (OffscreenSurfaces.render), optionally through the pass, copied into the window
/// (OffscreenSurfaces.blit).
///
///   OpcViewer <opc-dir> [<opc-dir> ...] [--shadow-highlight] [--samples <n>]
///
/// Keys: H toggles the pass, PageUp/PageDown change the speed, WASD + mouse fly.
module ShadowHighlightViewer =

    type Options =
        {
            opcs            : list<string>
            shadowHighlight : bool
            samples         : int
        }

    let usage =
        String.concat Environment.NewLine [
            "usage: OpcViewer <opc-dir> [<opc-dir> ...] [--shadow-highlight] [--samples <n>]"
            "  <opc-dir>             an OPC, or a folder of OPCs (searched two levels deep)"
            "  --shadow-highlight    start with the shadow/highlight pass on (H toggles it)"
            "  --no-shadow-highlight start with it off (default)"
            "  --samples <n>         multisampling of window and surfaces (default 4)"
        ]

    let private isOpc (dir : string) =
        Directory.Exists(Path.Combine(dir, "patches")) || Directory.Exists(Path.Combine(dir, "Patches"))

    /// `dir` itself if it is an OPC, else the OPCs at most `depth` folders below it.
    let rec private findOpcs (depth : int) (dir : string) : list<string> =
        if isOpc dir then [ dir ]
        elif depth <= 0 || not (Directory.Exists dir) then []
        else Directory.GetDirectories dir |> Array.toList |> List.collect (findOpcs (depth - 1))

    let parseArgs (argv : array<string>) : Result<Options, string> =
        let rec go (o : Options) (args : list<string>) =
            match args with
            | [] ->
                match o.opcs with
                | [] -> Result.Error "no OPC found in the given folder(s)"
                | opcs -> Result.Ok { o with opcs = List.rev opcs }
            | "--shadow-highlight" :: rest    -> go { o with shadowHighlight = true } rest
            | "--no-shadow-highlight" :: rest -> go { o with shadowHighlight = false } rest
            | "--samples" :: n :: rest ->
                match Int32.TryParse n with
                | true, s when s >= 1 -> go { o with samples = s } rest
                | _ -> Result.Error (sprintf "--samples expects a positive number, got '%s'" n)
            | a :: _ when a.StartsWith "-" -> Result.Error (sprintf "unknown option '%s'" a)
            | dir :: rest ->
                match findOpcs 2 dir with
                | [] -> Result.Error (sprintf "no OPC in '%s'" dir)
                | found -> go { o with opcs = List.rev found @ o.opcs } rest
        go { opcs = []; shadowHighlight = false; samples = 4 } (Array.toList argv)

    let run (o : Options) =

        Aardvark.Init()

        use app = new OpenGlApplication()
        let win = app.CreateGameWindow(samples = o.samples)
        let runtime = win.Runtime
        // the OPC patches are prepared for the window's signature, so the offscreen
        // surfaces must use its sample count (OffscreenSurfaces.render)
        let samples = win.FramebufferSignature.Samples

        let runner = runtime.CreateLoadRunner 1
        let serializer = FsPickler.CreateBinarySerializer()

        let loaded =
            o.opcs |> List.map (fun basePath ->
                Log.line "[ShadowHighlight] loading %s" basePath
                let h = PatchHierarchy.load serializer.Pickle serializer.UnPickle (OpcPaths.OpcPaths basePath)
                let bb =
                    match h.tree with
                    | QTree.Node (p, _) | QTree.Leaf p -> p.info.GlobalBoundingBox
                let sg =
                    Sg.patchLod win.FramebufferSignature runner basePath DefaultMetrics.mars2
                        false false ViewerModality.XYZ PatchLod.CoordinatesMapping.Local true
                        (PatchLod.toRoseTree h.tree)
                bb, sg
            )

        let bb = loaded |> List.fold (fun (acc : Box3d) (b, _) -> acc.Union b) Box3d.Invalid
        let diagonal = bb.Size.Length

        // planetary data: up is away from the body centre; small bodies around the origin: +Z
        let up = if bb.Center.Length > diagonal then bb.Center.Normalized else V3d.OOI
        let speed = AVal.init (diagonal / 20.0)
        let initialView = CameraView.lookAt bb.Max bb.Center up
        let view = initialView |> DefaultCameraController.controlWithSpeed speed win.Mouse win.Keyboard win.Time
        let near, far = diagonal / 10000.0, diagonal * 10.0
        let frustum = win.Sizes |> AVal.map (fun s -> Frustum.perspective 60.0 near far (float s.X / float (max 1 s.Y)))

        let enabled = cval o.shadowHighlight
        let report () = Log.line "[ShadowHighlight] pass %s" (if enabled.Value then "on" else "off")
        report ()

        win.Keyboard.KeyDown(Keys.H).Values.Add(fun _ ->
            transact (fun _ -> enabled.Value <- not enabled.Value)
            report ()
        )
        win.Keyboard.KeyDown(Keys.PageUp).Values.Add(fun _ ->
            transact (fun _ -> speed.Value <- speed.Value * 1.5)
        )
        win.Keyboard.KeyDown(Keys.PageDown).Values.Add(fun _ ->
            transact (fun _ -> speed.Value <- speed.Value / 1.5)
        )

        let viewTrafo = view |> AVal.map CameraView.viewTrafo 
        let projTrafo = frustum |> AVal.map Frustum.projTrafo
        let sourceImagePath = @"C:\Users\lucia\VrVis\pano_images_shadowshighlights_testing\pano1.webp"

        let testTex =
            FileTexture(sourceImagePath, true) :> ITexture
            |> AVal.constant

        
        let fullscreenQuadGeometry =
            IndexedGeometry(
                Mode = IndexedGeometryMode.TriangleList,
                IndexArray =
                    ([| 0; 1; 2; 0; 2; 3 |] :> Array),
                IndexedAttributes =
                    SymDict.ofList [
                        DefaultSemantic.Positions,
                        ([|
                            V3f(-1.0f, -1.0f, 0.0f)
                            V3f( 1.0f, -1.0f, 0.0f)
                            V3f( 1.0f,  1.0f, 0.0f)
                            V3f(-1.0f,  1.0f, 0.0f)
                        |] :> Array)

                        DefaultSemantic.DiffuseColorCoordinates,
                        ([|
                            V2f(0.0f, 0.0f)
                            V2f(1.0f, 0.0f)
                            V2f(1.0f, 1.0f)
                            V2f(0.0f, 1.0f)
                        |] :> Array)
                    ]
            )


        let createShadowsHighlightsMaskTexture 
            (runtime : IRuntime)
            (rgbTexture : aval<ITexture>)
            (shadowsHighlightsGpuSettings : aval<float32 * float32 * float32 * float32 * float32 * float32>)
            (imageWidth : aval<int>)
            (imageHeight : aval<int>) 
            : aval<IBackendTexture> = 

            let highlightTone = shadowsHighlightsGpuSettings |> AVal.map (fun (_, highlightTone, _, _, _, _) -> highlightTone)
            let shadowsTone = shadowsHighlightsGpuSettings |> AVal.map (fun (_, _, _, _, shadowTone, _) -> shadowTone)

            let size =
                (imageWidth, imageHeight)
                ||> AVal.map2 (fun w h -> V2i(max 1 w, max 1 h))

            let runtime = runtime  
            let signature =
                runtime.CreateFramebufferSignature [
                    DefaultSemantic.Colors, TextureFormat.Rgba8
                ]

            let maskSg =
                CoreSg.ofIndexedGeometry fullscreenQuadGeometry
                |> CoreSg.texture "RgbCompositeTexture" rgbTexture
                |> CoreSg.uniform "HighlightTone" highlightTone
                |> CoreSg.uniform "ShadowTone" shadowsTone
                |> CoreSg.shader {
                    do! ShadowHighlightShader.hshShadowsHighlights
                }

            let task = runtime.CompileRender(signature, maskSg)

            RenderTask.renderToColor size task 

        let horizontalBlurPass 
            (runtime : IRuntime)
            (shadowsHighlightsMaskTexture : aval<IBackendTexture>)
            (shadowsHighlightsGpuSettings : aval<float32 * float32 * float32 * float32 * float32 * float32>)
            (size : aval<V2i>)
            : aval<IBackendTexture> =

            let direction = V2f(1.0f, 0.0f)
            let horizontalBlurSg =
                CoreSg.ofIndexedGeometry fullscreenQuadGeometry
                |> CoreSg.texture "ShadowsHighlightsMaskTexture" (shadowsHighlightsMaskTexture)
                |> CoreSg.uniform "BlurTextureSize" size
                |> CoreSg.uniform "BlurShadowRadius" (shadowsHighlightsGpuSettings |> AVal.map (fun (_, _, _, _, _, shadowRadius) -> shadowRadius))
                |> CoreSg.uniform "BlurHighlightRadius" (shadowsHighlightsGpuSettings |> AVal.map (fun (_, _, highlightRadius, _, _, _) -> highlightRadius))
                |> CoreSg.uniform "BlurDirection" (AVal.constant direction)
                |> CoreSg.shader {
                    do! ShadowHighlightShader.boxBlur
                }
            
            let runtime = runtime  
            let signature =
                runtime.CreateFramebufferSignature [
                    DefaultSemantic.Colors, TextureFormat.Rgba8
                ]

            let task = runtime.CompileRender(signature, horizontalBlurSg)

            RenderTask.renderToColor size task


        let verticalBlurPass 
            (runtime : IRuntime)
            (maskTextureFromFirstBlur : aval<IBackendTexture>)
            (shadowsHighlightsGpuSettings : aval<float32 * float32 * float32 * float32 * float32 * float32>)
            (size : aval<V2i>)
            : aval<IBackendTexture> =

            let direction = V2f(0.0f, 1.0f)

            let verticalBlurSg =
                CoreSg.ofIndexedGeometry fullscreenQuadGeometry
                |> CoreSg.texture "ShadowsHighlightsMaskTexture" (maskTextureFromFirstBlur)
                |> CoreSg.uniform "BlurTextureSize" size
                |> CoreSg.uniform "BlurShadowRadius" (shadowsHighlightsGpuSettings |> AVal.map (fun (_, _, _, _, _, shadowRadius) -> shadowRadius))
                |> CoreSg.uniform "BlurHighlightRadius" (shadowsHighlightsGpuSettings |> AVal.map (fun (_, _, highlightRadius, _, _, _) -> highlightRadius))
                |> CoreSg.uniform "BlurDirection" (AVal.constant direction)
                |> CoreSg.shader {
                    do! ShadowHighlightShader.boxBlur
                }
            
            let runtime = runtime  
            let signature =
                runtime.CreateFramebufferSignature [
                    DefaultSemantic.Colors, TextureFormat.Rgba8
                ]

            let task = runtime.CompileRender(signature, verticalBlurSg)

            RenderTask.renderToColor size task

        let createMidtoneMask 
            (pixelCount : int)
            (alphaBytes : byte[]) 
            (luminance : float32[]) =
                let midtoneMask =
                            Array.init pixelCount (fun index ->
                                if alphaBytes.[index] > 0uy then
                                    let l =
                                        luminance.[index]

                                    if l >= Midtone.init.low && l <= Midtone.init.high then
                                        1.0f
                                    else
                                        0.0f
                                else
                                    0.0f
                            )
                midtoneMask    

        let percentile
            (fraction : float32)
            (sortedValues : float32[]) =

            if sortedValues.Length = 0 then
                0.0f
            else
                let index =
                    fraction * float32 (sortedValues.Length - 1)
                    |> round
                    |> int
                    |> max 0
                    |> min (sortedValues.Length - 1)

                sortedValues.[index]

        let computeDisplayRange
            (validForeground : bool[])
            (lowerPercentileFraction : float32)
            (upperPercentileFraction : float32)
            (values : float32[])
            : float32 * float32 =

            let validValues =
                values
                |> Array.mapi (fun index value ->
                    if validForeground.[index] && Single.IsFinite value then
                        Some value
                    else
                        None
                )
                |> Array.choose id

            Array.sortInPlace validValues

            if validValues.Length = 0 then
                0.0f, 1.0f
            else
                let minimum =
                    percentile lowerPercentileFraction validValues

                let maximum =
                    percentile upperPercentileFraction validValues

                if maximum <= minimum then
                    minimum, minimum + 1.0f
                else
                    minimum, maximum

        let valueToByte
            (gamma : float32)
            (minimum : float32)
            (maximum : float32)
            (value : float32) =

            if not (Single.IsFinite value) || maximum <= minimum then
                0uy
            else
                // normalizes & clamps the result
                let normalized = 
                    (value - minimum) / (maximum - minimum)
                    |> max 0.0f
                    |> min 1.0f

                let safeGamma =
                    if Single.IsFinite gamma && gamma > 0.0f then
                        gamma
                    else
                        1.0f

                // Brightens darker values. Makes dark scientific values more visible.
                let gammaCorrected = 
                    MathF.Pow(normalized, safeGamma) // gamma < 1 -> brightens; gamma > 1 -> darkens

                // produces one byte of each of RGB
                gammaCorrected * 255.0f
                |> MathF.Round
                |> byte


        let normalizeToRgbBytes
            (pixelCount : int)
            (gamma : float32)
            (validForeground : bool[])
            (redMin : float32)
            (redMax : float32)
            (greenMin : float32)
            (greenMax : float32)
            (blueMin : float32)
            (blueMax : float32)
            (redBand : float32[])
            (greenBand : float32[])
            (blueBand : float32[])
            : byte[] * byte[] * byte[] * byte[] * float32[] =

            let redBytes =
                Array.zeroCreate<byte> pixelCount

            let greenBytes =
                Array.zeroCreate<byte> pixelCount

            let blueBytes =
                Array.zeroCreate<byte> pixelCount

            let alphaBytes =
                Array.zeroCreate<byte> pixelCount

            let luminance =
                Array.zeroCreate<float32> pixelCount

            for index in 0 .. pixelCount - 1 do
                if validForeground.[index] then
                    let r =
                        valueToByte gamma redMin redMax redBand.[index]

                    let g =
                        valueToByte gamma greenMin greenMax greenBand.[index]

                    let b =
                        valueToByte gamma blueMin blueMax blueBand.[index]

                    redBytes.[index] <- r
                    greenBytes.[index] <- g
                    blueBytes.[index] <- b
                    alphaBytes.[index] <- 255uy

                    let rf =
                        float32 r / 255.0f

                    let gf =
                        float32 g / 255.0f

                    let bf =
                        float32 b / 255.0f

                    luminance.[index] <-
                        0.2126f * rf + 0.7152f * gf + 0.0722f * bf

            redBytes, greenBytes, blueBytes, alphaBytes, luminance
        
        let createPlainRgbPixImageFromPath
            (path : string)
            (blackClipPercentile : float32)
            (whiteClipPercentile : float32)
            : Result<PixImage<byte> * PixImage<byte>, string> =

            try
                let sourceImage = PixImage.Load(path).ToPixImage<byte>(Col.Format.RGBA)
                let width = sourceImage.Size.X
                let height = sourceImage.Size.Y

                let sourceMatrix = sourceImage.GetMatrix<C4b>()

                let pixelCount =
                    width * height

                let redBytes =
                    Array.zeroCreate<byte> pixelCount

                let greenBytes =
                    Array.zeroCreate<byte> pixelCount

                let blueBytes =
                    Array.zeroCreate<byte> pixelCount

                let alphaBytes =
                    Array.zeroCreate<byte> pixelCount

                let redValues =
                    Array.zeroCreate<float32> pixelCount

                let greenValues =
                    Array.zeroCreate<float32> pixelCount

                let blueValues =
                    Array.zeroCreate<float32> pixelCount

                for y in 0 .. height - 1 do
                    for x in 0 .. width - 1 do
                        let index =
                            y * width + x

                        let color =
                            sourceMatrix.[x, y]

                        redBytes.[index] <- color.R
                        greenBytes.[index] <- color.G
                        blueBytes.[index] <- color.B
                        alphaBytes.[index] <- color.A

                        redValues.[index] <- float32 color.R / 255.0f
                        greenValues.[index] <- float32 color.G / 255.0f
                        blueValues.[index] <- float32 color.B / 255.0f

                let validForeground =
                    Array.init pixelCount (fun index ->
                        alphaBytes.[index] > 0uy
                    )

                
                let blackClipFraction =                    
                        let bc = blackClipPercentile
                        if Single.IsFinite bc then
                            bc / 100.0f
                            |> max 0.0f
                            |> min 1.0f
                        else
                            0.0f

                let whiteClipFraction =                    
                        let wc = whiteClipPercentile
                        if Single.IsFinite wc then
                            wc / 100.0f
                            |> max 0.0f
                            |> min 1.0f
                        else
                            0.0f

                let shouldApplyClip =
                    blackClipFraction > 0.0f || whiteClipFraction > 0.0f

                let redBytes, greenBytes, blueBytes, luminance =

                    if shouldApplyClip then
                        let lowerPercentileFraction =
                            blackClipFraction

                        let upperPercentileFraction =
                            1.0f - whiteClipFraction

                        let lowerPercentileFraction, upperPercentileFraction =
                            if upperPercentileFraction <= lowerPercentileFraction then
                                lowerPercentileFraction, min 1.0f (lowerPercentileFraction + 0.01f)
                            else
                                lowerPercentileFraction, upperPercentileFraction

                        let redMin, redMax =
                            computeDisplayRange validForeground lowerPercentileFraction upperPercentileFraction redValues

                        let greenMin, greenMax =
                            computeDisplayRange validForeground lowerPercentileFraction upperPercentileFraction greenValues

                        let blueMin, blueMax =
                            computeDisplayRange validForeground lowerPercentileFraction upperPercentileFraction blueValues

                        let clippedRedBytes, clippedGreenBytes, clippedBlueBytes, _, clippedLuminance =
                            normalizeToRgbBytes
                                pixelCount
                                1.0f
                                validForeground
                                redMin
                                redMax
                                greenMin
                                greenMax
                                blueMin
                                blueMax
                                redValues
                                greenValues
                                blueValues

                        clippedRedBytes, clippedGreenBytes, clippedBlueBytes, clippedLuminance
                    else
                        let luminance =
                            Array.init pixelCount (fun index ->
                                if alphaBytes.[index] > 0uy then
                                    0.2126f * redValues.[index]
                                    + 0.7152f * greenValues.[index]
                                    + 0.0722f * blueValues.[index]
                                else
                                    0.0f
                            )

                        redBytes, greenBytes, blueBytes, luminance

            
                let midtoneMask = createMidtoneMask pixelCount alphaBytes luminance

                let maskImage = PixImage<byte>(Col.Format.RGBA, V2i(width, height))
                maskImage.GetMatrix<C4b>().SetByCoord(fun (position : V2l) ->
                    let index = int position.Y * width + int position.X
                    let value = if midtoneMask.[index] > 0.0f then 255uy else 0uy
                    C4b(value, value, value, 255uy)
                )
                |> ignore


                let output =
                    PixImage<byte>(
                        Col.Format.RGBA,
                        V2i(width, height)
                    )

                output
                    .GetMatrix<C4b>()
                    .SetByCoord(fun (position : V2l) ->
                        let x =
                            int position.X
                        let y =
                            int position.Y
                        let index =
                            y * width + x
                        if alphaBytes.[index] > 0uy then
                            C4b(
                                redBytes.[index],
                                greenBytes.[index],
                                blueBytes.[index],
                                255uy
                            )
                        else
                            C4b(0uy, 0uy, 0uy, 0uy)
                    )
                |> ignore
            
                Result.Ok (output, maskImage)

            with error ->
                Result.Error error.Message

        let createPlainRgbPixImage
            (sourceImagePath : string)
            (blackClipPercentile : aval<float32>)
            (whiteClipPercentile : aval<float32>)
            : aval<Result<PixImage<byte> * PixImage<byte>, string>> =

            (blackClipPercentile, whiteClipPercentile)
            ||> AVal.map2 (fun black white ->
                match sourceImagePath with
                | path when File.Exists path ->
                    createPlainRgbPixImageFromPath path black white   
                | _ ->
                    Result.Error "No plain RGB source image is available."
            )
                

        let createPlainRgbTexture
            (adjustedImage : aval<Result<PixImage<byte>, string>>)
            : aval<ITexture> =

            adjustedImage
            |> AVal.map (function
                | Result.Ok image ->
                    PixTexture2d(
                        PixImageMipMap [| image :> PixImage |],
                        false
                    ) :> ITexture

                | Result.Error error ->
                    Log.warn "Could not create plain RGB image texture: %s" error
                    DefaultTextures.checkerboard.GetValue()
            )
        
        let shadowsHighlightsAdjustmentsRenderSettings : ShadowsHighlightsAdjustmentsRenderSettings =
            {
                highlightAdjustments =
                        {
                            amount =
                                0.7f
                            tone =
                                0.2f
                            radius =
                                0.5f
                        }
                    
                shadowAdjustments =
                        {
                            amount =
                                0.2f
                            tone =
                                0.2f
                            radius =
                                0.4f
                        }               
                blackWhiteClip =
                        {
                            blackClipPercentile =
                                cval 0.2f
                            whiteClipPercentile =
                                cval 0.2f
                        }
            }

        let blackWhiteClip = cval shadowsHighlightsAdjustmentsRenderSettings.blackWhiteClip
        let blackClip = blackWhiteClip.Value.blackClipPercentile 
        let whiteClip = blackWhiteClip.Value.whiteClipPercentile

        let adjustedPlainRgbImageAndMidMaskAndSaturation = 
            createPlainRgbPixImage sourceImagePath blackClip whiteClip 
        let adjustedPlainRgbImage = adjustedPlainRgbImageAndMidMaskAndSaturation |> AVal.map (Result.map (fun (image, _) -> image))
        let rgbTexture = createPlainRgbTexture adjustedPlainRgbImage

        let midMaskImage = adjustedPlainRgbImageAndMidMaskAndSaturation |> AVal.map (Result.map (fun (_, mask) -> mask))
        let midtoneTexture = createPlainRgbTexture midMaskImage


        let highlightAmount = cval 0.7f

        // <highlightsAmount, highlightsTone, highlightRadius, shadowsAmount, shadowsTone, shadowRadius>
        let shadowHighlightsGpuSettings =
            highlightAmount |> AVal.map (fun h -> (h, 0.5f, 1.0f, 0.5f, 0.5f, 1.0f))

        // shadowsHighlightsGpuSettings: <highlightsAmount, highlightsTone, highlightRadius, shadowsAmount, shadowsTone, shadowRadius>
        let mask = createShadowsHighlightsMaskTexture runtime rgbTexture shadowHighlightsGpuSettings (AVal.constant 1024) (AVal.constant 512)
        let horizontalBlurredMask = horizontalBlurPass runtime mask shadowHighlightsGpuSettings (AVal.constant (V2i(1024, 512)))
        let verticalBlurredMask = verticalBlurPass runtime horizontalBlurredMask shadowHighlightsGpuSettings (AVal.constant (V2i(1024, 512)))

        let brightness = cval 0.0f
        let saturation = cval 0.0f
        let midtoneContrastAdjustment = cval 0.5f

        let adjustPass =
            Sg.fullScreenQuad
            |> Sg.texture (Symbol.Create "RgbCompositeTexture") rgbTexture
            |> Sg.uniform "Brightness" brightness
            |> Sg.uniform "Saturation" saturation
            |> Sg.uniform "MidtoneContrastAdjustment" midtoneContrastAdjustment
            |> Sg.texture "MidtoneMaskTexture" midtoneTexture
            |> CoreSg.uniform "Midpoint" (AVal.constant Midtone.init.mid)       // Sg or CoreSg, where s the difference??
            |> Sg.uniform "HighlightAmount" (shadowHighlightsGpuSettings |> AVal.map (fun (highlightAmount, _, _, _, _, _) -> highlightAmount))
            |> Sg.uniform "ShadowAmount" (shadowHighlightsGpuSettings |> AVal.map (fun (_, _, _, shadowAmount, _, _) -> shadowAmount))
            |> CoreSg.texture "ShadowsHighlightsMaskTexture" verticalBlurredMask
            |> Sg.shader {
                do! DefaultSurfaces.trafo
                do! ShadowHighlightShader.hshColorsAdjustment
            }

        let surfaces =
            loaded
            |> List.map snd
            |> Sg.ofList
            |> Sg.effect [
                Aardvark.Opc.Shader.stableTrafo |> toEffect
                DefaultSurfaces.constantColor C4f.White |> toEffect
                DefaultSurfaces.diffuseTexture |> toEffect
            ]

        // as in the viewer (Viewer-Utils offscreenScene): offscreen, through the pass, copied in
        let offscreen = OffscreenSurfaces.inPriorityGroups viewTrafo projTrafo (AList.single surfaces)
        let color, depth = OffscreenSurfaces.render runtime samples win.Sizes offscreen
        let sg = ShadowHighlight.blit enabled runtime samples samples win.Sizes color depth

        // T toggles between the OPC view and the brightness test on the panorama
        let showTest = cval false
        win.Keyboard.KeyDown(Keys.T).Values.Add(fun _ ->
            transact (fun _ -> showTest.Value <- not showTest.Value)
        )

        // Up/Down change the brightness in steps of 0.1
        //let changeBrightness (d : float32) =
        //    transact (fun _ -> brightness.Value <- min 1.0f (max -1.0f (brightness.Value + d)))
        //    Log.line "[ShadowHighlight] brightness %.1f" brightness.Value
        //win.Keyboard.KeyDown(Keys.Up).Values.Add(fun _ -> changeBrightness 0.1f)
        //win.Keyboard.KeyDown(Keys.Down).Values.Add(fun _ -> changeBrightness -0.1f)        
        //let changeSaturation (d : float32) =
        //    transact (fun _ -> saturation.Value <- min 1.0f (max -1.0f (saturation.Value + d)))
        //    Log.line "[ShadowHighlight] saturation %.1f" saturation.Value
        //win.Keyboard.KeyDown(Keys.Up).Values.Add(fun _ -> changeSaturation 0.1f)
        //win.Keyboard.KeyDown(Keys.Down).Values.Add(fun _ -> changeSaturation -0.1f)
        
        let changeMidtoneContrast (d : float32) =
            transact (fun _ -> midtoneContrastAdjustment.Value <- min 1.0f (max -1.0f (midtoneContrastAdjustment.Value + d)))
            Log.line "[midtoneContrastAdjustment] midtoneContrastAdjustment %.1f" midtoneContrastAdjustment.Value
        win.Keyboard.KeyDown(Keys.Up).Values.Add(fun _ -> changeMidtoneContrast 0.1f)
        win.Keyboard.KeyDown(Keys.Down).Values.Add(fun _ -> changeMidtoneContrast -0.1f)



        // Left/Right change the highlight amount in steps of 0.1
        let changeHighlightAmount (d : float32) =
            transact (fun _ -> highlightAmount.Value <- min 1.0f (max 0.0f (highlightAmount.Value + d)))
            Log.line "[ShadowHighlight] highlight amount %.1f" highlightAmount.Value
        win.Keyboard.KeyDown(Keys.Right).Values.Add(fun _ -> changeHighlightAmount 0.1f)
        win.Keyboard.KeyDown(Keys.Left).Values.Add(fun _ -> changeHighlightAmount -0.1f)

        let shiftDown () =
            AVal.force (win.Keyboard.IsDown Keys.LeftShift)
            || AVal.force (win.Keyboard.IsDown Keys.RightShift)

        // clip values are in percent; 0.1 % per step, each end limited to 0..49.9 %
        let clipStep = 0.1f
        let clampClip v = v |> max 0.0f |> min 49.9f

        let changeBlackClip (d : float32) =
            //let daval : aval<float32> = AVal.constant d
            transact (fun _ ->
                let c = blackWhiteClip.Value
                let cClampClip = clampClip (AVal.force c.blackClipPercentile + d)
                blackWhiteClip.Value <- { c with blackClipPercentile = AVal.constant cClampClip })
            let blackClip = AVal.force blackWhiteClip.Value.blackClipPercentile 
            let whiteClip = AVal.force blackWhiteClip.Value.whiteClipPercentile
            Log.line "[Clip] black %.1f %%  white %.1f %%"
                blackClip whiteClip

        let changeWhiteClip (d : float32) =
            transact (fun _ ->
                let c = blackWhiteClip.Value
                let cClampClip = clampClip (AVal.force c.whiteClipPercentile + d)
                blackWhiteClip.Value <- { c with whiteClipPercentile = AVal.constant cClampClip })
            let blackClip = AVal.force blackWhiteClip.Value.blackClipPercentile 
            let whiteClip = AVal.force blackWhiteClip.Value.whiteClipPercentile
            Log.line "[Clip] black %.1f %%  white %.1f %%"
                blackClip whiteClip

        // Up/Down: midtone contrast, Shift+Up/Down: white clip
        win.Keyboard.KeyDown(Keys.Up).Values.Add(fun _ ->
            if shiftDown () then changeWhiteClip clipStep else changeMidtoneContrast 0.1f)
        win.Keyboard.KeyDown(Keys.Down).Values.Add(fun _ ->
            if shiftDown () then changeWhiteClip -clipStep else changeMidtoneContrast -0.1f)

        // Left/Right: highlight amount, Shift+Left/Right: black clip
        win.Keyboard.KeyDown(Keys.Right).Values.Add(fun _ ->
            if shiftDown () then changeBlackClip clipStep else changeHighlightAmount 0.1f)
        win.Keyboard.KeyDown(Keys.Left).Values.Add(fun _ ->
            if shiftDown () then changeBlackClip -clipStep else changeHighlightAmount -0.1f)

        let final =
            Sg.ofList [
                sg         |> Sg.onOff (showTest |> AVal.map not)
                adjustPass |> Sg.onOff showTest
            ]

        win.RenderTask <- runtime.CompileRender(win.FramebufferSignature, final)
        win.Run()
        0
