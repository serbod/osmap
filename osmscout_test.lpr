program osmscout_test;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}{$IFDEF UseCThreads}
  cthreads,
  {$ENDIF}{$ENDIF}
  Interfaces, // this includes the LCL widgetset
  Forms, MainForm, OsMapPainter, OsMapTypes, OsMapStyles, OsMapGeometry,
  OsMapObjects, OsMapParameters, OsMapObjTypes, OsMapTags, OsMapFiles,
  OsMapUtils, OsMapObjFeatures, OsMapStyleConfig, OsMapLabels, OsMapTransform,
  OsMapPainterAgg, OsMapProjection, OsMapManager, OsMapFormatMp, OsMapFormatPbf, OsMapPbfReader,
  OsMapDataFiles, PainterAggForm, PainterBgraForm, OsMapSceneOpenGL,
  OsMapPainterOpenGL, PainterOpenGLForm, OsMapProfile;

{$R *.res}

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.CreateForm(TForm1, Form1);
  Application.CreateForm(TFormPainterBGRA, FormPainterBGRA);
  Application.Run;
end.
