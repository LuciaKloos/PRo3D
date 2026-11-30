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

open Aardvark.UI.Primitives
open Adaptify
open FSharp.Data.Adaptive
open MBrace.FsPickler

open PRo3D.Core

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

/// Results of the CPU pass. Only replaced when the recompute key is pressed;
/// the GPU passes read them as uniforms every frame.
type CpuResults =
    {
        blackPoint : float32
        whitePoint : float32
    }

type DataType =
    | UInt32 = 0
    | UInt16 = 1
    | Float = 2

module CpuResults =
    let init = { blackPoint = 0.0f; whitePoint = 1.0f }

    /// Luminance values at the given lower/upper percentiles (in percent) of the opaque pixels.
    let computeClipPoints (img : PixImage<byte>) (blackPct : float32) (whitePct : float32) : CpuResults =
        let hist = Array.zeroCreate<int64> 256
        let r = img.GetChannel 0L
        let g = img.GetChannel 1L
        let b = img.GetChannel 2L
        let a = img.GetChannel 3L
        let size = img.SizeL
        for y in 0L .. size.Y - 1L do
            for x in 0L .. size.X - 1L do
                if a.[x, y] > 0uy then
                    let l = 0.2126 * float r.[x, y] + 0.7152 * float g.[x, y] + 0.0722 * float b.[x, y]
                    let bin = int (l + 0.5) |> max 0 |> min 255
                    hist.[bin] <- hist.[bin] + 1L

        let total = Array.sum hist
        if total = 0L then init
        else
            let blackCount = int64 (float total * float blackPct / 100.0)
            let whiteCount = int64 (float total * float whitePct / 100.0)

            let mutable acc = 0L
            let mutable lo = 0
            while lo < 255 && acc + hist.[lo] <= blackCount do
                acc <- acc + hist.[lo]
                lo <- lo + 1

            acc <- 0L
            let mutable hi = 255
            while hi > lo + 1 && acc + hist.[hi] <= whiteCount do
                acc <- acc + hist.[hi]
                hi <- hi - 1

            { blackPoint = float32 lo / 255.0f; whitePoint = float32 hi / 255.0f }

type ShadowsHighlightsAdjustmentsRenderSettings =
    {
        highlightAdjustments : HighlightAdjustment
        shadowAdjustments : ShadowAdjustment
        blackWhiteClip : BlackWhiteClip
    }

[<AutoOpen>]
module ShadowHighlightShader =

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

    let sceneColorMS =
        sampler2dMS {
            texture uniform?SceneColor
            filter Filter.MinMagPoint
        }

    
    let instrumentSampler = 
        sampler2d {
            texture uniform?InstrumentImage
            filter Filter.MinMagMipLinear
            addressU WrapMode.Wrap
            addressV WrapMode.Wrap
        }

    let colormapTextureSampler =
        sampler2d {
            texture uniform?ColormapTexture
            filter Filter.MinMagMipLinear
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
        member x.MidtoneLow : float32 = uniform?MidtoneLow
        member x.MidtoneHigh : float32 = uniform?MidtoneHigh

        member x.SceneSize : V2i = uniform?SceneSize
        member x.SceneSamples : int = uniform?SceneSamples

        member x.BlackPoint : float32 = uniform?BlackPoint
        member x.WhitePoint : float32 = uniform?WhitePoint
        
        member x.MinValue : float32 = uniform?MinValue
        member x.MaxValue : float32 = uniform?MaxValue
        member x.UseFalseColor : bool = uniform?UseFalseColor
        member x.DataType : int = uniform?DataType


    let resolveScene (v : Vertex) = 
        fragment {
            let size = uniform.SceneSize
            //convert to pixel position cause ms does not do that
            let p = V2i(v.tc * V2f size)
            //clamp to valid range
            let px = V2i(max 0 (min (size.X - 1) p.X), max 0 (min (size.Y - 1) p.Y))

            let mutable sum = V4f.Zero
            for i in 0 .. uniform.SceneSamples - 1 do
                sum <- sum + sceneColorMS.Read(px, i)

            return sum / float32 uniform.SceneSamples
        }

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

    [<ReflectedDefinition>]
    let levels (blackPoint : float32) (whitePoint : float32) (c : float32) =
        let range = max 1e-5f (whitePoint - blackPoint)
        min 1.0f (max 0.0f ((c - blackPoint) / range))

    let hshColorsAdjustment (v : Vertex) =
        fragment {
            let raw = rgbCompositeSampler.Sample(v.tc)
            let bp = uniform.BlackPoint
            let wp = uniform.WhitePoint
            let src = V4f(levels bp wp raw.X, levels bp wp raw.Y, levels bp wp raw.Z, raw.W)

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
                
                let lum =
                    0.2126f * src.X +
                    0.7152f * src.Y +
                    0.0722f * src.Z

                let midtoneMask =
                    if src.W > 0.0f && lum >= uniform.MidtoneLow && lum <= uniform.MidtoneHigh then 1.0f
                    else 0.0f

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

    
    let hshColorsTF (v : Vertex) =
        fragment {
            let hshValueX = instrumentSampler.Sample(v.tc).X 
            let range = uniform.MaxValue - uniform.MinValue

            // normalized input to [1; 0]
            let tInt16 =
                (min uniform.MaxValue (max uniform.MinValue (hshValueX * 65000.0f)) - uniform.MinValue) / range
            let tfloat =
                (min uniform.MaxValue (max uniform.MinValue hshValueX) - uniform.MinValue) / range

            let t = 
                min 1.0f (max 0.0f (if uniform.DataType = 2 then tfloat else tInt16))


            // texel-center mapping so t = 0 and t = 1 hit the first and last samples exactly 
            let lutSize = 256.0f
            let u = (t * (lutSize - 1.0f) + 0.5f) / lutSize
           
            let result = 
                if uniform.UseFalseColor then
                    V4f(u, u, u, 1.0f)
                else 
                    colormapTextureSampler.Sample(V2f(u, 0.0f))

            return result
        }

    
    let displayRgbComposite (v : Vertex) =
        fragment {
            return rgbCompositeSampler.Sample(v.tc)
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
            greyscale       : Option<string>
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

    let private isTiff (path : string) =
        File.Exists path && GreyscaleSource.isTiffFile path

    let parseArgs (argv : array<string>) : Result<Options, string> =
        let rec go (o : Options) (args : list<string>) =
            match args with
            | [] ->
                match o.opcs, o.greyscale with
                | [], None -> Result.Error "no OPC or greyscale .tif given"
                | opcs, _  -> Result.Ok { o with opcs = List.rev opcs }
            | "--shadow-highlight" :: rest    -> go { o with shadowHighlight = true } rest
            | "--no-shadow-highlight" :: rest -> go { o with shadowHighlight = false } rest
            | "--greyscale" :: path :: rest   -> go { o with greyscale = Some path } rest
            | "--samples" :: n :: rest ->
                match Int32.TryParse n with
                | true, s when s >= 1 -> go { o with samples = s } rest
                | _ -> Result.Error (sprintf "--samples expects a positive number, got '%s'" n)
            | a :: _ when a.StartsWith "-" -> Result.Error (sprintf "unknown option '%s'" a)
            | path :: rest when isTiff path ->
                go { o with greyscale = Some path } rest
            | dir :: rest ->
                match findOpcs 2 dir with
                | [] -> Result.Error (sprintf "no OPC in '%s'" dir)
                | found -> go { o with opcs = List.rev found @ o.opcs } rest
        go { opcs = []; shadowHighlight = false; samples = 4; greyscale = None } (Array.toList argv)

    /// Greyscale state, key bindings and scene for one image file.
    /// G: show/hide, T: transfer function, M: next colormap, J/K: black -/+, O/P: white -/+
    let private setupGreyscale
        (keyboard : IKeyboard)
        (windowSize : aval<V2i>)
        (path : Option<string>) =

        let greyPath      = cval path
        let showGreyscale = cval path.IsSome
        let greyBlack     = cval 0.0
        let greyWhite     = cval 255.0
        let greyTF        = cval false
        let greyColorMap  = cval ColorMap.Viridis

        let greyCounts = Image.greyscaleCounts greyPath greyBlack greyWhite

        let logGrey () =
            let counts = AVal.force greyCounts
            Log.line "[Greyscale] black %.0f  white %.0f  TF %b  map %A  clipped low %d / high %d px"
                greyBlack.Value greyWhite.Value greyTF.Value greyColorMap.Value counts.[0] counts.[255]

        let step = 5.0
        let setBlack d = transact (fun () -> greyBlack.Value <- greyBlack.Value + d |> max 0.0 |> min (greyWhite.Value - 1.0))
        let setWhite d = transact (fun () -> greyWhite.Value <- greyWhite.Value + d |> max (greyBlack.Value + 1.0) |> min 255.0)

        keyboard.KeyDown(Keys.G).Values.Add(fun _ -> transact (fun () -> showGreyscale.Value <- not showGreyscale.Value))
        keyboard.KeyDown(Keys.T).Values.Add(fun _ -> transact (fun () -> greyTF.Value <- not greyTF.Value); logGrey ())
        keyboard.KeyDown(Keys.M).Values.Add(fun _ -> transact (fun () -> greyColorMap.Value <- ColorMap.next greyColorMap.Value); logGrey ())
        keyboard.KeyDown(Keys.J).Values.Add(fun _ -> setBlack -step; logGrey ())
        keyboard.KeyDown(Keys.K).Values.Add(fun _ -> setBlack  step; logGrey ())
        keyboard.KeyDown(Keys.O).Values.Add(fun _ -> setWhite -step; logGrey ())
        keyboard.KeyDown(Keys.P).Values.Add(fun _ -> setWhite  step; logGrey ())

        // keep the image's aspect ratio instead of stretching it to the window
        let aspectTrafo =
            (windowSize, greyPath :> aval<_>)
            ||> AVal.map2 (fun size p ->
                match p |> Option.map GreyscaleSource.tryLoad with
                | Some (Result.Ok img) when img.height > 0 && size.Y > 0 ->
                    let windowAspect = float size.X / float size.Y
                    let imageAspect  = float img.width / float img.height
                    if imageAspect > windowAspect then Trafo3d.Scale(1.0, windowAspect / imageAspect, 1.0)
                    else Trafo3d.Scale(imageAspect / windowAspect, 1.0, 1.0)
                | _ -> Trafo3d.Identity)

        let sg =
            Image.createGreyscaleScene greyPath greyBlack greyWhite greyTF greyColorMap
            |> Sg.trafo aspectTrafo

        if path.IsSome then logGrey ()
        sg, showGreyscale

    let runOpc (o : Options) =

        use app = new OpenGlApplication()
        let win = app.CreateGameWindow(samples = o.samples)
        let runtime = win.Runtime
        // the OPC patches are prepared for the window's signature, so the offscreen
        // surfaces must use its sample count (OffscreenSurfaces.render)
        let samples = win.FramebufferSignature.Samples
        let signature =
            runtime.CreateFramebufferSignature [
                DefaultSemantic.Colors, TextureFormat.Rgba8
            ]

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
            (sceneTexture : aval<ITexture>)
            (settings : aval<ShadowsHighlightsAdjustmentsRenderSettings>)
            (imageWidth : aval<int>)
            (imageHeight : aval<int>) 
            : aval<IBackendTexture> = 

            let highlightTone = settings |> AVal.map (fun s -> s.highlightAdjustments.tone)
            let shadowsTone = settings |> AVal.map (fun s -> s.shadowAdjustments.tone)

            let size =
                (imageWidth, imageHeight)
                ||> AVal.map2 (fun w h -> V2i(max 1 w, max 1 h))

            let maskSg =
                Sg.ofIndexedGeometry fullscreenQuadGeometry
                |> Sg.texture "RgbCompositeTexture" sceneTexture
                |> Sg.uniform "HighlightTone" highlightTone
                |> Sg.uniform "ShadowTone" shadowsTone
                |> Sg.shader {
                    do! ShadowHighlightShader.hshShadowsHighlights
                }

            let task = runtime.CompileRender(signature, maskSg)

            RenderTask.renderToColor size task 

        let horizontalBlurPass 
            (runtime : IRuntime)
            (shadowsHighlightsMaskTexture : aval<IBackendTexture>)
            (shadowsHighlightsGpuSettings : aval<ShadowsHighlightsAdjustmentsRenderSettings>)
            (size : aval<V2i>)
            : aval<IBackendTexture> =

            let direction = V2f(1.0f, 0.0f)
            let horizontalBlurSg =
                Sg.ofIndexedGeometry fullscreenQuadGeometry
                |> Sg.texture "ShadowsHighlightsMaskTexture" (shadowsHighlightsMaskTexture)
                |> Sg.uniform "BlurTextureSize" size
                |> Sg.uniform "BlurShadowRadius" (shadowsHighlightsGpuSettings |> AVal.map (fun s -> s.shadowAdjustments.radius))
                |> Sg.uniform "BlurHighlightRadius" (shadowsHighlightsGpuSettings |> AVal.map (fun s -> s.highlightAdjustments.radius))
                |> Sg.uniform "BlurDirection" (AVal.constant direction)
                |> Sg.shader {
                    do! ShadowHighlightShader.boxBlur
                }

            let task = runtime.CompileRender(signature, horizontalBlurSg)

            RenderTask.renderToColor size task


        let verticalBlurPass 
            (runtime : IRuntime)
            (maskTextureFromFirstBlur : aval<IBackendTexture>)
            (shadowsHighlightsGpuSettings : aval<ShadowsHighlightsAdjustmentsRenderSettings>)
            (size : aval<V2i>)
            : aval<IBackendTexture> =

            let direction = V2f(0.0f, 1.0f)

            let verticalBlurSg =
                Sg.ofIndexedGeometry fullscreenQuadGeometry
                |> Sg.texture "ShadowsHighlightsMaskTexture" (maskTextureFromFirstBlur)
                |> Sg.uniform "BlurTextureSize" size
                |> Sg.uniform "BlurShadowRadius" (shadowsHighlightsGpuSettings |> AVal.map (fun s -> s.shadowAdjustments.radius))
                |> Sg.uniform "BlurHighlightRadius" (shadowsHighlightsGpuSettings |> AVal.map (fun s -> s.highlightAdjustments.radius))
                |> Sg.uniform "BlurDirection" (AVal.constant direction)
                |> Sg.shader {
                    do! ShadowHighlightShader.boxBlur
                }
            
            let runtime = runtime  
            let signature =
                runtime.CreateFramebufferSignature [
                    DefaultSemantic.Colors, TextureFormat.Rgba8
                ]

            let task = runtime.CompileRender(signature, verticalBlurSg)

            RenderTask.renderToColor size task


        let initialSettings : ShadowsHighlightsAdjustmentsRenderSettings =
            {
                highlightAdjustments =
                        {
                            amount =
                                0.0f
                            tone =
                                0.2f
                            radius =
                                0.2f
                        }
                    
                shadowAdjustments =
                        {
                            amount =
                                0.0f
                            tone =
                                0.2f
                            radius =
                                0.2f
                        }               
                blackWhiteClip =
                        {
                            blackClipPercentile =
                                cval 1.0f
                            whiteClipPercentile =
                                cval 1.0f
                        }
            }

        let settings = cval initialSettings
            
        let surfaces =
            loaded
            |> List.map snd
            |> Sg.ofList
            |> Sg.effect [
                Aardvark.Opc.Shader.stableTrafo |> toEffect
                DefaultSurfaces.constantColor C4f.White |> toEffect
                DefaultSurfaces.diffuseTexture |> toEffect
            ]
        
        let offscreen = OffscreenSurfaces.inPriorityGroups viewTrafo projTrafo (AList.single surfaces)
        let color, depth = OffscreenSurfaces.render runtime samples win.Sizes offscreen
        let rawScene = ShadowHighlight.blit enabled runtime samples samples win.Sizes color depth

        let resolvedColor =
            Sg.ofIndexedGeometry fullscreenQuadGeometry
            |> Sg.texture "SceneColor" (color)
            |> Sg.uniform "SceneSize" win.Sizes
            |> Sg.uniform "SceneSamples" (AVal.constant samples)
            |> Sg.shader { do! resolveScene }
            |> fun sg -> runtime.CompileRender(signature, sg)
            |> RenderTask.renderToColor win.Sizes

        let sceneTexture = resolvedColor |> AVal.map (fun t -> t :> ITexture)

        let width = win.Sizes |> AVal.map (fun s -> s.X)
        let height = win.Sizes |> AVal.map (fun s -> s.Y)

        // shadowsHighlightsGpuSettings: <highlightsAmount, highlightsTone, highlightRadius, shadowsAmount, shadowsTone, shadowRadius>
        let mask = createShadowsHighlightsMaskTexture runtime sceneTexture settings width height
        let horizontalBlurredMask = horizontalBlurPass runtime mask settings win.Sizes
        let verticalBlurredMask = verticalBlurPass runtime horizontalBlurredMask settings win.Sizes

        // ---- CPU pass: runs only when C is pressed ----------------------------------
        // Nothing adaptive depends on the scene here: the texture is pulled imperatively
        // in the key handler, so camera movement never triggers the CPU work.
        let cpuResults = cval CpuResults.init

        let recomputeCpu () =
            let sw = Diagnostics.Stopwatch.StartNew()
            // force outside of transact: brings the offscreen scene up to date and returns it
            let tex = AVal.force resolvedColor
            let img = tex.Download().ToPixImage<byte>(Col.Format.RGBA)
            let clip = settings.Value.blackWhiteClip
            let res = CpuResults.computeClipPoints img (AVal.force clip.blackClipPercentile) (AVal.force clip.whiteClipPercentile)
            transact (fun () -> cpuResults.Value <- res)
            Log.line "[CPU] black %.3f  white %.3f  (%dms)" res.blackPoint res.whitePoint sw.ElapsedMilliseconds

        win.Keyboard.KeyDown(Keys.C).Values.Add(fun _ -> recomputeCpu ())

        let brightness = cval 0.0f
        let saturation = cval 0.0f
        let midtoneContrastAdjustment = cval 0.0f

        let adjustPass =
            Sg.fullScreenQuad
            |> Sg.texture (Symbol.Create "RgbCompositeTexture") sceneTexture
            |> Sg.uniform "Brightness" brightness
            |> Sg.uniform "Saturation" saturation
            |> Sg.uniform "MidtoneContrastAdjustment" midtoneContrastAdjustment
            |> Sg.uniform "Midpoint" (AVal.constant Midtone.init.mid)       // Sg or CoreSg, where s the difference??
            |> Sg.uniform "MidtoneLow" (AVal.constant Midtone.init.low)
            |> Sg.uniform "MidtoneHigh" (AVal.constant Midtone.init.high)
            |> Sg.uniform "HighlightAmount" (settings |> AVal.map (fun s -> s.highlightAdjustments.amount))
            |> Sg.uniform "ShadowAmount" (settings |> AVal.map (fun s -> s.shadowAdjustments.amount))
            |> Sg.uniform "BlackPoint" (cpuResults |> AVal.map (fun r -> Log.line "[uniform] black %.3f" r.blackPoint; r.blackPoint))
            |> Sg.uniform "WhitePoint" (cpuResults |> AVal.map (fun r -> Log.line "[uniform] white %.3f" r.whitePoint; r.whitePoint))
            |> Sg.texture "ShadowsHighlightsMaskTexture" verticalBlurredMask
            |> Sg.shader {
                do! DefaultSurfaces.trafo
                do! ShadowHighlightShader.hshColorsAdjustment
            }

        let changeMidtoneContrast (d : float32) =
            transact (fun _ -> midtoneContrastAdjustment.Value <- min 1.0f (max -1.0f (midtoneContrastAdjustment.Value + d)))
            Log.line "[midtoneContrastAdjustment] midtoneContrastAdjustment %.1f" midtoneContrastAdjustment.Value

        // Left/Right change the highlight amount in steps of 0.1
        let changeHighlightAmount (d : float32) =
            transact (fun _ ->
                let s = settings.Value
                let a = s.highlightAdjustments.amount + d |> max 0.0f |> min 1.0f
                settings.Value <- { s with highlightAdjustments = { s.highlightAdjustments with amount = a } })
            Log.line "[ShadowHighlight] highlight amount %.1f" settings.Value.highlightAdjustments.amount

        let shiftDown () =
            AVal.force (win.Keyboard.IsDown Keys.LeftShift)
            || AVal.force (win.Keyboard.IsDown Keys.RightShift)

        // clip values are in percent; 0.1 % per step, each end limited to 0..49.9 %
        let clipStep = 5.0f
        let clampClip v = v |> max 0.0f |> min 49.9f

        let logClip () =
            let c = settings.Value.blackWhiteClip
            Log.line "[Clip] black %.1f %%  white %.1f %%"
                (AVal.force c.blackClipPercentile) (AVal.force c.whiteClipPercentile)

        let changeBlackClip (d : float32) =
            transact (fun _ ->
                let s = settings.Value
                let v = clampClip (AVal.force s.blackWhiteClip.blackClipPercentile + d)
                settings.Value <- { s with blackWhiteClip = { s.blackWhiteClip with blackClipPercentile = cval v } })
            logClip ()

        let changeWhiteClip (d : float32) =
            transact (fun _ ->
                let s = settings.Value
                let v = clampClip (AVal.force s.blackWhiteClip.whiteClipPercentile + d)
                settings.Value <- { s with blackWhiteClip = { s.blackWhiteClip with whiteClipPercentile = cval v } })
            logClip ()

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

        // ---- greyscale mode ---------------------------------------------------------
        let greyscaleSg, showGreyscale = setupGreyscale win.Keyboard win.Sizes o.greyscale

        let showScene = showGreyscale |> AVal.map not

        let final =
            Sg.ofList [
                adjustPass  |> Sg.onOff (AVal.map2 (&&) enabled showScene)
                rawScene    |> Sg.onOff (AVal.map2 (fun e s -> not e && s) enabled showScene)
                greyscaleSg |> Sg.onOff showGreyscale
            ]

        win.RenderTask <- runtime.CompileRender(win.FramebufferSignature, final)
        win.Run()
        0

    let private runGreyscaleOnly (path : string) (samples : int) =
        use app = new OpenGlApplication()
        let win = app.CreateGameWindow(samples = samples)
        let runtime = win.Runtime

        let greyscaleSg, _ = setupGreyscale win.Keyboard win.Sizes (Some path)

        win.RenderTask <- runtime.CompileRender(win.FramebufferSignature, greyscaleSg)
        win.Run()
        0

    let run (o : Options) =
        Aardvark.Init()

        match o.opcs, o.greyscale with
        | [], Some path -> runGreyscaleOnly path o.samples
        | _             -> runOpc o