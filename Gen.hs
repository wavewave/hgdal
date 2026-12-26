{-# LANGUAGE OverloadedStrings #-}

module Main where

import qualified Data.Graph as G
import qualified Data.HashMap.Strict as HM
import Data.Maybe (fromMaybe)
import Data.Tree (drawForest)
import FFICXX.Generate.Builder (simpleBuilder)
import FFICXX.Generate.Code.Primitive
  ( bool_,
    charpp,
    cppclass,
    cppclass_,
    cstring,
    cstring_,
    double,
    double_,
    int,
    int_,
    uint,
    uint_,
    void_,
    voidp,
  )
import FFICXX.Generate.Config
  ( FFICXXConfig (..),
    SimpleBuilderConfig (..),
  )
import FFICXX.Generate.Dependency.Graph
  ( constructDepGraph,
    findDepCycles,
    gatherHsBootSubmodules,
    locateInDepCycles,
  )
import FFICXX.Generate.Type.Cabal (BuildType (..), Cabal (..), CabalName (..))
import FFICXX.Generate.Type.Class
  ( Arg (..),
    CTypes (CTDouble),
    Class (..),
    Function (..),
    ProtectedMethod (..),
    TLOrdinary (..),
    TopLevel (..),
    Variable (..),
  )
import FFICXX.Generate.Type.Config
  ( ModuleUnit (..),
    ModuleUnitImports (..),
    ModuleUnitMap (..),
    modImports,
  )
import FFICXX.Generate.Type.Module (TemplateClassImportHeader (..))
import FFICXX.Generate.Util.DepGraph (drawDepGraph)
import FFICXX.Runtime.Types (FFISafety (..))
import qualified Options.Applicative as OA
import System.Directory (getCurrentDirectory)
import System.Environment (getArgs)
import System.FilePath ((</>))
import System.IO (IOMode (..), hPutStrLn, stdout, withFile)

------------------------
-- import from stdcxx --
------------------------

stdcxx_cabal :: Cabal
stdcxx_cabal =
  Cabal
    { cabal_pkgname = CabalName "stdcxx",
      cabal_version = "0.7.0.1",
      cabal_cheaderprefix = "STD",
      cabal_moduleprefix = "STD",
      cabal_additional_c_incs = [],
      cabal_additional_c_srcs = [],
      cabal_additional_pkgdeps = [],
      cabal_license = Nothing,
      cabal_licensefile = Nothing,
      cabal_extraincludedirs = [],
      cabal_extralibdirs = [],
      cabal_extrafiles = [],
      cabal_pkg_config_depends = [],
      cabal_buildType = Simple
    }

deletable :: Class
deletable =
  AbstractClass
    { class_cabal = stdcxx_cabal,
      class_name = "Deletable",
      class_parents = [],
      class_protected = Protected [],
      class_alias = Nothing,
      class_funcs = [Destructor Nothing],
      class_vars = [],
      class_tmpl_funcs = []
    }

-----------------
-- start hgdal --
-----------------

cabal =
  Cabal
    { cabal_pkgname = CabalName "hgdal",
      cabal_version = "1.0.0.1",
      cabal_cheaderprefix = "HGDAL",
      cabal_moduleprefix = "GDAL",
      cabal_additional_c_incs = [],
      cabal_additional_c_srcs = [],
      cabal_additional_pkgdeps = [CabalName "stdcxx"],
      cabal_license = Just "BSD-3-Clause",
      cabal_licensefile = Just "LICENSE",
      cabal_extraincludedirs = [],
      cabal_extralibdirs = [],
      cabal_extrafiles = [],
      cabal_pkg_config_depends = ["gdal"],
      cabal_buildType = Simple
    }

gdalclass :: String -> [Class] -> [Function] -> Class
gdalclass n ps fs =
  Class
    { class_cabal = cabal,
      class_name = n,
      class_parents = ps,
      class_protected = Protected [],
      class_alias = Nothing,
      class_funcs = fs,
      class_vars = [],
      class_tmpl_funcs = [],
      class_has_proxy = False
    }

gDALMajorObject :: Class
gDALMajorObject =
  gdalclass
    "GDALMajorObject"
    [deletable]
    []

gDALDataset :: Class
gDALDataset =
  gdalclass
    "GDALDataset"
    [gDALMajorObject]
    [ Virtual FFIInterruptible (cppclass_ oGRLayer) "GetLayer" [int "iLayer"] Nothing,
      Virtual FFIInterruptible int_ "GetLayerCount" [] Nothing
    ]

oGRCurve :: Class
oGRCurve =
  gdalclass
    "OGRCurve"
    [oGRGeometry]
    [ Virtual FFIInterruptible int_ "getNumPoints" [] Nothing,
      Virtual FFIInterruptible (cppclass_ oGRPointIterator) "getPointIterator" [] Nothing
    ]

oGREnvelope :: Class
oGREnvelope =
  Class
    { class_cabal = cabal,
      class_name = "OGREnvelope",
      class_parents = [deletable],
      class_protected = Protected [],
      class_alias = Nothing,
      class_funcs =
        [ Constructor [] Nothing
        ],
      class_vars =
        [ Variable (Arg double_ "MinX"),
          Variable (Arg double_ "MaxX"),
          Variable (Arg double_ "MinY"),
          Variable (Arg double_ "MaxY")
        ],
      class_tmpl_funcs = [],
      class_has_proxy = False
    }

oGRFeature :: Class
oGRFeature =
  gdalclass
    "OGRFeature"
    [deletable]
    [ NonVirtual FFIInterruptible int_ {- GIntBig = Int64 -} "GetFID" [] Nothing,
      NonVirtual FFIInterruptible int_ "GetFieldCount" [] Nothing,
      NonVirtual FFIInterruptible int_ "GetFieldAsInteger" [int "i"] Nothing,
      NonVirtual FFIInterruptible int_ {- GIntBig = Int64 -} "GetFieldAsInteger64" [int "i"] Nothing,
      NonVirtual FFIInterruptible cstring_ "GetFieldAsString" [int "i"] Nothing,
      NonVirtual FFIInterruptible (cppclass_ oGRGeometry) "GetGeometryRef" [] Nothing
    ]

oGRFeatureDefn :: Class
oGRFeatureDefn =
  gdalclass
    "OGRFeatureDefn"
    [deletable]
    [ Virtual FFIInterruptible int_ "GetFieldCount" [] Nothing,
      Virtual FFIInterruptible (cppclass_ oGRFieldDefn) "GetFieldDefn" [int "i"] Nothing,
      Virtual FFIInterruptible int_ "GetGeomFieldCount" [] Nothing
    ]

oGRFieldDefn :: Class
oGRFieldDefn =
  gdalclass
    "OGRFieldDefn"
    [deletable]
    [ NonVirtual FFIInterruptible cstring_ "GetNameRef" [] Nothing,
      NonVirtual FFIInterruptible uint_ {- OGRFieldType = enum -} "GetType" [] Nothing
    ]

oGRGeometry :: Class
oGRGeometry =
  gdalclass
    "OGRGeometry"
    [deletable]
    [ Virtual FFIInterruptible uint_ {- OGRwkbGeometryType -} "getGeometryType" [] Nothing,
      Virtual FFIInterruptible void_ "getEnvelope" [cppclass oGREnvelope "psEnvelope"] Nothing,
      Virtual FFIInterruptible bool_ {- OGRBoolean -} "Intersects" [cppclass oGRGeometry "g"] Nothing,
      Virtual FFIInterruptible bool_ {- OGRBoolean -} "Equals" [cppclass oGRGeometry "g"] Nothing,
      Virtual FFIInterruptible bool_ {- OGRBoolean -} "Disjoint" [cppclass oGRGeometry "g"] Nothing,
      Virtual FFIInterruptible bool_ {- OGRBoolean -} "Touches" [cppclass oGRGeometry "g"] Nothing,
      Virtual FFIInterruptible bool_ {- OGRBoolean -} "Crosses" [cppclass oGRGeometry "g"] Nothing,
      Virtual FFIInterruptible bool_ {- OGRBoolean -} "Within" [cppclass oGRGeometry "g"] Nothing,
      Virtual FFIInterruptible bool_ {- OGRBoolean -} "Contains" [cppclass oGRGeometry "g"] Nothing,
      Virtual FFIInterruptible bool_ {- OGRBoolean -} "Overlaps" [cppclass oGRGeometry "g"] Nothing,
      Virtual FFIInterruptible (cppclass_ oGRGeometry) "Boundary" [] Nothing,
      Virtual FFIInterruptible double_ "Distance" [cppclass oGRGeometry "poOtherGeom"] Nothing,
      Virtual FFIInterruptible (cppclass_ oGRGeometry) "ConvexHull" [] Nothing,
      Virtual FFIInterruptible (cppclass_ oGRGeometry) "Buffer" [double "dfDist", int "nQuadSegs" {- default = 30 -}] Nothing,
      Virtual FFIInterruptible (cppclass_ oGRGeometry) "Intersection" [cppclass oGRGeometry "poOtherGeom"] Nothing,
      Virtual FFIInterruptible (cppclass_ oGRGeometry) "Union" [cppclass oGRGeometry "poOtherGeom"] Nothing,
      Virtual FFIInterruptible (cppclass_ oGRGeometry) "UnionCascaded" [] Nothing,
      Virtual FFIInterruptible (cppclass_ oGRGeometry) "Difference" [cppclass oGRGeometry "poOtherGeom"] Nothing,
      Virtual FFIInterruptible (cppclass_ oGRGeometry) "SymDifference" [cppclass oGRGeometry "poOtherGeom"] Nothing,
      Virtual FFIInterruptible int_ {- OGRErr -} "Centroid" [cppclass oGRPoint "poPoint"] Nothing,
      Virtual FFIInterruptible (cppclass_ oGRGeometry) "Simplify" [double "dTolerance"] Nothing,
      NonVirtual FFIInterruptible (cppclass_ oGRGeometry) "SimplifyPreserveTopology" [double "dTolerance"] Nothing,
      Virtual FFIInterruptible (cppclass_ oGRGeometry) "DelaunayTriangulation" [double "dfTolerance", int "bOnlyEdges"] Nothing,
      Virtual FFIInterruptible (cppclass_ oGRGeometry) "Polygonize" [] Nothing,
      Virtual FFIInterruptible double_ "Distance3D" [cppclass oGRGeometry "poOtherGeom"] Nothing,
      NonVirtual FFIInterruptible (cppclass_ oGRPolygon) "toPolygon" [] Nothing,
      NonVirtual FFIInterruptible (cppclass_ oGRMultiPolygon) "toMultiPolygon" [] Nothing
    ]

oGRGeometryCollection :: Class
oGRGeometryCollection =
  gdalclass
    "OGRGeometryCollection"
    [oGRGeometry]
    [ NonVirtual FFIInterruptible int_ "getNumGeometries" [] Nothing,
      NonVirtual FFIInterruptible (cppclass_ oGRGeometry) "getGeometryRef" [int "i"] Nothing
    ]

oGRLayer :: Class
oGRLayer =
  gdalclass
    "OGRLayer"
    [gDALMajorObject]
    [ Virtual FFIInterruptible (cppclass_ oGRFeature) "GetFeature" [int "nFID" {- GIntBig = 64 bit -}] Nothing,
      Virtual FFIInterruptible int_ {- GIntBit = 64 bit -} "GetFeatureCount" [int "bForce"] Nothing,
      Virtual FFIInterruptible (cppclass_ oGRFeatureDefn) "GetLayerDefn" [] Nothing,
      Virtual FFIInterruptible (cppclass_ oGRFeature) "GetNextFeature" [] Nothing,
      Virtual FFIInterruptible void_ "ResetReading" [] Nothing
    ]

oGRLinearRing :: Class
oGRLinearRing =
  gdalclass
    "OGRLinearRing"
    [oGRLineString]
    []

oGRLineString :: Class
oGRLineString =
  gdalclass
    "OGRLineString"
    [oGRSimpleCurve]
    []

oGRMultiPolygon :: Class
oGRMultiPolygon =
  gdalclass
    "OGRMultiPolygon"
    [oGRMultiSurface]
    []

oGRMultiSurface :: Class
oGRMultiSurface =
  gdalclass
    "OGRMultiSurface"
    [oGRGeometryCollection]
    []

oGRPoint :: Class
oGRPoint =
  gdalclass
    "OGRPoint"
    [oGRGeometry]
    [ Constructor [] Nothing,
      Constructor [double "x", double "y"] (Just "newOGRPoint2"),
      Constructor [double "x", double "y", double "z"] (Just "newOGRPoint3"),
      Constructor [double "x", double "y", double "z", double "m"] (Just "newOGRPoint4"),
      NonVirtual FFIInterruptible double_ "getX" [] Nothing,
      NonVirtual FFIInterruptible double_ "getY" [] Nothing,
      NonVirtual FFIInterruptible double_ "getZ" [] Nothing,
      NonVirtual FFIInterruptible double_ "getM" [] Nothing,
      NonVirtual FFIInterruptible void_ "setX" [double "xIn"] Nothing,
      NonVirtual FFIInterruptible void_ "setY" [double "yIn"] Nothing,
      NonVirtual FFIInterruptible void_ "setZ" [double "zIn"] Nothing,
      NonVirtual FFIInterruptible void_ "setM" [double "mIn"] Nothing
    ]

oGRPointIterator :: Class
oGRPointIterator =
  gdalclass
    "OGRPointIterator"
    [deletable]
    [ Virtual FFIInterruptible bool_ {- OGRBoolean -} "getNextPoint" [cppclass oGRPoint "pt"] Nothing
    ]

oGRPolygon :: Class
oGRPolygon =
  gdalclass
    "OGRPolygon"
    [oGRCurvePolygon]
    [ NonVirtual FFIInterruptible (cppclass_ oGRLinearRing) "getExteriorRing" [] Nothing
    ]

oGRCurvePolygon :: Class
oGRCurvePolygon =
  gdalclass
    "OGRCurvePolygon"
    [oGRSurface]
    []

oGRSimpleCurve :: Class
oGRSimpleCurve =
  gdalclass
    "OGRSimpleCurve"
    [oGRCurve]
    [ NonVirtual
        FFIInterruptible
        void_
        "getPoints"
        [ voidp "pabyX",
          int "nXStride",
          voidp "pabyY",
          int "nYStride",
          voidp "pabyZ",
          int "nZStride"
        ]
        Nothing
    ]

oGRSurface :: Class
oGRSurface =
  gdalclass
    "OGRSurface"
    [oGRGeometry]
    []

classes =
  [ gDALDataset,
    gDALMajorObject,
    oGRCurve,
    oGRCurvePolygon,
    oGREnvelope,
    oGRFeature,
    oGRFeatureDefn,
    oGRFieldDefn,
    oGRGeometry,
    oGRGeometryCollection,
    oGRLayer,
    oGRLinearRing,
    oGRLineString,
    oGRMultiPolygon,
    oGRMultiSurface,
    oGRPoint,
    oGRPointIterator,
    oGRPolygon,
    oGRSimpleCurve,
    oGRSurface
  ]

toplevelfunctions :: [TopLevel]
toplevelfunctions =
  [ TLOrdinary (TopLevelFunction FFIInterruptible void_ "GDALAllRegister" [] Nothing),
    TLOrdinary $
      TopLevelFunction
        FFIInterruptible
        (cppclass_ gDALDataset)
        "GDALOpenEx"
        [cstring "pszFilename", uint "nOpenFlags", charpp "papszAllowedDrivers", charpp "papszOpenOptions", charpp "papszSiblingFiles"]
        Nothing
  ]

templates = []

headers =
  [ ( MU_TopLevel,
      ModuleUnitImports
        { muimports_namespaces = [],
          muimports_headers = ["gdal.h"]
        }
    ),
    modImports "GDALMajorObject" [] ["gdal_priv.h"],
    modImports "GDALDataset" [] ["gdal_priv.h"],
    modImports "OGRCurve" [] ["ogr_geometry.h"],
    modImports "OGRCurvePolygon" [] ["ogr_geometry.h"],
    modImports "OGREnvelope" [] ["ogr_core.h"],
    modImports "OGRFeature" [] ["ogr_feature.h"],
    modImports "OGRFeatureDefn" [] ["ogr_feature.h"],
    modImports "OGRFieldDefn" [] ["ogr_feature.h"],
    modImports "OGRGeometry" [] ["ogr_geometry.h"],
    modImports "OGRGeometryCollection" [] ["ogr_geometry.h"],
    modImports "OGRLayer" [] ["ogrsf_frmts.h"],
    modImports "OGRLinearRing" [] ["ogr_geometry.h"],
    modImports "OGRLineString" [] ["ogr_geometry.h"],
    modImports "OGRMultiPolygon" [] ["ogr_geometry.h"],
    modImports "OGRMultiSurface" [] ["ogr_geometry.h"],
    modImports "OGRPoint" [] ["ogr_geometry.h"],
    modImports "OGRPointIterator" [] ["ogr_geometry.h"],
    modImports "OGRPolygon" [] ["ogr_geometry.h"],
    modImports "OGRSimpleCurve" [] ["ogr_geometry.h"],
    modImports "OGRSurface" [] ["ogr_geometry.h"]
  ]

extraLib = []

extraDep = []

data CLIMode
  = Gen (Maybe FilePath)
  | DepGraph (Maybe FilePath)

genMode :: OA.Mod OA.CommandFields CLIMode
genMode =
  OA.command "gen" $
    OA.info
      ( Gen
          <$> OA.optional
            (OA.strOption (OA.long "template" <> OA.short 't' <> OA.help "template directory"))
      )
      (OA.progDesc "Generate source code")

depGraphMode :: OA.Mod OA.CommandFields CLIMode
depGraphMode =
  OA.command "depgraph" $
    OA.info
      ( DepGraph
          <$> OA.optional
            (OA.strOption (OA.long "dotfile" <> OA.short 'f' <> OA.help "output dot file"))
      )
      (OA.progDesc "Generate dependency graph")

optsParser :: OA.ParserInfo CLIMode
optsParser =
  OA.info
    (OA.subparser (genMode <> depGraphMode) OA.<**> OA.helper)
    OA.fullDesc

main :: IO ()
main = do
  mode <- OA.execParser optsParser
  case mode of
    Gen mtmplDir -> do
      let tmplDir = fromMaybe "../template" mtmplDir
      cwd <- getCurrentDirectory
      let fficfg =
            FFICXXConfig
              { fficxxconfig_workingDir = cwd </> "tmp" </> "working",
                fficxxconfig_installBaseDir = cwd </> "hgdal",
                fficxxconfig_staticFileDir = tmplDir
              }
          sbcfg =
            SimpleBuilderConfig
              { sbcTopModule = "GDAL",
                sbcModUnitMap = ModuleUnitMap (HM.fromList headers),
                sbcCabal = cabal,
                sbcClasses = classes,
                sbcEnums = [],
                sbcTopLevels = toplevelfunctions,
                sbcTemplates = templates,
                sbcExtraLibs = extraLib,
                sbcCxxOpts = ["-std=c++17"],
                sbcExtraDeps = extraDep,
                sbcStaticFiles = ["LICENSE"]
              }
      simpleBuilder fficfg sbcfg
    DepGraph mdotFile -> do
      let allclasses = fmap Right classes <> fmap (Left . tcihTClass) templates
          drawAction h = do
            hPutStrLn h $
              drawDepGraph allclasses toplevelfunctions
      case mdotFile of
        Nothing -> drawAction stdout
        Just dotFile -> withFile dotFile WriteMode drawAction

{-
let (syms, m) = constructDepGraph allclasses toplevelfunctions
    depCycles = findDepCycles (syms, m)
print depCycles
print (locateInDepCycles ("GDAL.OGRGeometry.Interface", "GDAL.OGRPoint.Interface") depCycles)
print (gatherHsBootSubmodules depCycles)
-}
{-
    n = length syms
    bounds = (0, n - 1)
    gr = listArray bounds $ fmap (\i -> fromMaybe [] (L.lookup i m)) [0..n-1]
putStrLn $ drawForest (fmap (fmap show) (G.scc gr))
-}
