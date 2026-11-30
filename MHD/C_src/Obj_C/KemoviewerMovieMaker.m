//
//  KemoviewerMovieMaker.m
//  Kemoview_Cocoa
//
//  Created by Hiroaki Matsui on 11/09/01.
//  Copyright 2011 Dept. of Earth and Planetary Science, UC Berkeley. All rights reserved.
//

#import "KemoviewerMovieMaker.h"
#include "kemoviewer.h"

@implementation KemoviewerMovieMaker
@synthesize MovieFormatFlag;
@synthesize FramePerSecond;
@synthesize RotationAxisID;
@synthesize RotationIncrement;
@synthesize EvolutionStartStep;
@synthesize EvolutionEndStep;
@synthesize EvolutionIncrement;
@synthesize CurrentStep;
@synthesize NumTeetRotation;
@synthesize SnapshotFPS;
@synthesize AverageFPS;
@synthesize stepToDisplay;
@synthesize stepDisplayFlag;
-(id) init
{
    self.FramePerSecond = 12;
    self.RotationIncrement =  2;
    self.RotationAxisID = 3;
    self.EvolutionStartStep = 1;
    self.EvolutionEndStep =   1;
    self.EvolutionIncrement = 1;
    
    self.NumTeetRotation = 2;
    
    self.stepDisplayFlag = 0;
    self.stepToDisplay = 0.0;
    return self;
}

-(void) awakeFromNib
{
    NSUserDefaults* defaults = [_movie_defaults_controller defaults];
    MovieFormatFlag = [[defaults stringForKey:@"MovieFormatID"] intValue];
/*    printf("Tako Tako init %ld\n", MovieFormatFlag); */
    struct kemoviewer_type *kemo_sgl = [_kmv KemoViewPointer];
    kemoview_set_view_integer(MOVIE_FORMAT_FLAG, (int) MovieFormatFlag, kemo_sgl);
    return;
}

-(void) InitEvolutionStepByPSF:(int) id_model
                      kemoview:(struct kemoviewer_type *) kemo_sgl
{
    struct kv_string *psf_filehead = kemoview_alloc_kvstring();
    
    int i_file_step;
    kemoview_get_full_path_file_prefix_step(kemo_sgl, id_model,
                                            psf_filehead, &i_file_step);
    self.CurrentStep =        i_file_step;
    self.EvolutionStartStep = i_file_step;
    self.EvolutionEndStep =   i_file_step;
    
    kemoview_free_kvstring(psf_filehead);
};

// ---------------------------------
-(id) setRotation:(NSInteger) int_degree
             axis:(NSInteger) rotationaxis
         kemoview:(struct kemoviewer_type *) kemo_sgl
{
    kemoview_set_view_integer(ISET_ROTATE_AXIS, (int) rotationaxis, kemo_sgl);
    kemoview_set_view_integer(ISET_ROTATE_INCREMENT, (int) int_degree, kemo_sgl);
    kemoview_step_viewmatrix(IZERO, kemo_sgl);
    return self;
}

-(void) SaveQTMovieRotation:(NSInteger) MovieFormat
                 filePrefix:(NSString *) FilePrefix
                   kemoview:(struct kemoviewer_type *) kemo_sgl;
{
    NSInteger ied_deg = 360/self.RotationIncrement;
    NSInteger int_degree, icount;
    
    [_metalViewController refreshKemoViewTripleBuffersForRotation:kemo_sgl];

    if (MovieFormat == SAVE_QT_MOVIE){
        NSString *FileName = [FilePrefix stringByAppendingPathExtension:@"mov"];
        [_KemoviewQTMaker OpenQTMovieFile:FileName];
    }
    
    if(MovieFormat != NO_SAVE_FILE) self.stepDisplayFlag = 1;
    [[NSRunLoop mainRunLoop] runUntilDate:[NSDate dateWithTimeIntervalSinceNow:0.0]];
    for(icount = 0;icount<ied_deg;icount++){
        int_degree = (icount * self.RotationIncrement);
        self.CurrentStep = icount;
        self.stepToDisplay = (float) icount / (float) (ied_deg - 1);
        [[NSRunLoop mainRunLoop] runUntilDate:[NSDate dateWithTimeIntervalSinceNow:0.0]];
        [self setRotation:int_degree
                     axis:RotationAxisID
                 kemoview:kemo_sgl];

        if(MovieFormat == SAVE_QT_MOVIE) {
            CMTime frameTime = CMTimeMake((int64_t)icount, (int) self.FramePerSecond);
            [_KemoviewQTMaker AddKemoviewImageToMovie:frameTime
                                             kemoview:kemo_sgl];
        } else if (MovieFormat != 0) {
            NSString *numstring = [NSString stringWithFormat:@".%ld",icount];
            NSString *ImageFilehead =  [FilePrefix stringByAppendingString:numstring];
            [_kemoImageMaker SalectSaveKemoviewImageFile:MovieFormat
                                              filePrefix:ImageFilehead];
        }else if(icount % 20 != 0){
            [_metalView draw];
        }
        if(icount % 20 == 0) [_metalView draw];
    }
    self.stepDisplayFlag = 0;
    [[NSRunLoop mainRunLoop] runUntilDate:[NSDate dateWithTimeIntervalSinceNow:0.0]];

    if(MovieFormat == SAVE_QT_MOVIE){
        [_KemoviewQTMaker CloseKemoviewMovieFile];
    }
    
    kemoview_step_viewmatrix(IZERO, kemo_sgl);
    [self setRotation:IZERO
                 axis:RotationAxisID
             kemoview:kemo_sgl];
    [_metalView setNeedsDisplay:YES];
}

-(void) SaveQuiltMovieRotation:(NSInteger) MovieFormat
                    filePrefix:(NSString *) FilePrefix
                      kemoview:(struct kemoviewer_type *) kemo_sgl;
{
    NSInteger ied_deg = 360/self.RotationIncrement;
    NSInteger int_degree, icount;
    
    [_metalViewController refreshKemoViewTripleBuffersForRotation:kemo_sgl];

    if (MovieFormat == SAVE_QT_MOVIE){
        NSString *FileName = [FilePrefix stringByAppendingPathExtension:@"mov"];
        if([_KemoviewQTMaker OpenQuiltQTMovieFile:FileName
                                         kemoview:kemo_sgl] != 0) return;
    }
    
    if(MovieFormat != NO_SAVE_FILE) self.stepDisplayFlag = 1;
    [[NSRunLoop mainRunLoop] runUntilDate:[NSDate dateWithTimeIntervalSinceNow:0.0]];
    for(icount = 0;icount<ied_deg;icount++){
        int_degree = (icount * self.RotationIncrement);
        self.CurrentStep = icount;
        self.stepToDisplay = (float) icount / (float) (ied_deg - 1);
        [[NSRunLoop mainRunLoop] runUntilDate:[NSDate dateWithTimeIntervalSinceNow:0.0]];
        [self setRotation:int_degree
                     axis:RotationAxisID
                 kemoview:kemo_sgl];

        if (MovieFormat == SAVE_QT_MOVIE){
            CMTime frameTime = CMTimeMake((int64_t)icount, (int) self.FramePerSecond);
            [_KemoviewQTMaker AddKemoviewQuiltToMovie:frameTime
                                               degree:int_degree
                                                 axis:RotationAxisID
                                             kemoview:kemo_sgl];
        } else if (MovieFormat != 0) {
            NSString *numstring = [NSString stringWithFormat:@".%ld",icount];
            NSString *ImageFilehead =  [FilePrefix stringByAppendingString:numstring];
            [_kemoImageMaker SalectSaveKemoQuiltImageFile:MovieFormat
                                               filePrefix:ImageFilehead
                                                   degree:int_degree
                                                     axis:RotationAxisID
                                                 kemoview:kemo_sgl];
        }else if(icount % 20 != 0){
            [_metalView draw];
        }
        if(icount % 20 == 0) [_metalView draw];
    }
    self.stepDisplayFlag = 0;
    [[NSRunLoop mainRunLoop] runUntilDate:[NSDate dateWithTimeIntervalSinceNow:0.0]];

    if(MovieFormat == SAVE_QT_MOVIE) [_KemoviewQTMaker CloseKemoviewMovieFile];
    
    kemoview_step_viewmatrix(IZERO, kemo_sgl);
    [self setRotation:IZERO
                 axis:RotationAxisID
             kemoview:kemo_sgl];
    [_metalView setNeedsDisplay:YES];
}

-(void) ShowMetalRotation:(struct kemoviewer_type *) kemo_sgl
              numRotation:(NSInteger) rotCounts;
{
    struct timeval startwtime;
    struct timeval endwtime;
    double seq_time;
    double accum_time = 0.0;

    NSInteger ied_deg = 1 + rotCounts * 360/self.RotationIncrement;
    NSInteger int_degree, icount;
    
    [_metalViewController refreshKemoViewTripleBuffersForRotation:kemo_sgl];
    kemoview_set_view_integer(ISET_DRAW_MODE, MOVIE_DRAW, kemo_sgl);

    for(icount = 0;icount<ied_deg;icount++){
        int_degree = (icount * self.RotationIncrement);
        self.stepToDisplay = (float) icount / (float) (ied_deg - 1);
        self.CurrentStep = icount;
        [self setRotation:int_degree
                     axis:RotationAxisID
                 kemoview:kemo_sgl];

        gettimeofday( &startwtime, NULL );
        [_metalView draw];
        gettimeofday( &endwtime, NULL );
        seq_time = (double)( ( endwtime.tv_usec - startwtime.tv_usec ) / 1.0e6
                             + endwtime.tv_sec - startwtime.tv_sec );
        accum_time = accum_time + seq_time;
        self.SnapshotFPS = 1.0 / seq_time;
        self.AverageFPS =  (double) icount / accum_time;
    }
    
    kemoview_set_view_integer(ISET_DRAW_MODE, FULL_DRAW, kemo_sgl);
    kemoview_step_viewmatrix(IZERO, kemo_sgl);
    [self setRotation:IZERO
                 axis:RotationAxisID
             kemoview:kemo_sgl];
    [_metalView setNeedsDisplay:YES];
}

-(void) PreviewQuiltImages:(struct kemoviewer_type *) kemo_sgl
{
    [_metalViewController refreshKemoViewTripleBuffersForRotation:kemo_sgl];
    kemoview_set_view_integer(ISET_DRAW_MODE, MOVIE_DRAW, kemo_sgl);

    NSInteger num_step
        = (NSInteger) kemoview_get_quilt_nums(kemo_sgl, ISET_QUILT_NUM);

    for(self.CurrentStep = 0;self.CurrentStep<num_step;self.CurrentStep++){
        [_metalView DrawQuilt:(self.CurrentStep+1)
                       degree:IZERO
                         axis:IONE
                     kemoview:kemo_sgl];
    }
    
    [_metalView DrawQuilt:IZERO
                   degree:IZERO
                     axis:IONE
                 kemoview:kemo_sgl];
}

-(void) SaveQTmovieEvolution:(NSInteger)  MovieFormat
                  filePrefix:(NSString *) FilePrefix
                    kemoview:(struct kemoviewer_type *) kemo_sgl;
{
    int istep_current = kemo_sgl->istep_evo;
    NSInteger iframe;
    
    if(MovieFormat == SAVE_QT_MOVIE){
        NSString *Filename = [FilePrefix stringByAppendingPathExtension:@"mov"];
        [_KemoviewQTMaker OpenQTMovieFile:Filename];
    };
    
    kemoview_set_view_integer(ISET_DRAW_MODE, FULL_DRAW, kemo_sgl);
    kemoview_set_view_integer(ISET_ROTATE_INCREMENT, IZERO, kemo_sgl);
    kemoview_step_viewmatrix(IZERO, kemo_sgl);

    long num = self.EvolutionEndStep - self.EvolutionStartStep;
    self.stepDisplayFlag = 1;
    [[NSRunLoop mainRunLoop] runUntilDate:[NSDate dateWithTimeIntervalSinceNow:0.0]];
    for(self.CurrentStep = self.EvolutionStartStep;self.CurrentStep<self.EvolutionEndStep+1;self.CurrentStep++){
        self.stepToDisplay = (float) (self.CurrentStep - self.EvolutionStartStep) / (float) num;
        [[NSRunLoop mainRunLoop] runUntilDate:[NSDate dateWithTimeIntervalSinceNow:0.0]];

        if( ((self.CurrentStep-self.EvolutionStartStep)%self.EvolutionIncrement) == 0) {
            kemoview_viewer_evolution((int) self.CurrentStep, kemo_sgl);
            
            if(MovieFormat == SAVE_QT_MOVIE) {
                iframe = (self.CurrentStep - self.EvolutionStartStep) / self.EvolutionIncrement;
                CMTime frameTime = CMTimeMake((int64_t)iframe, (int) self.FramePerSecond);
                [_KemoviewQTMaker AddKemoviewImageToMovie:frameTime
                                                 kemoview:kemo_sgl];
            } else if (MovieFormat != NO_SAVE_FILE) {
                NSString *numstring = [NSString stringWithFormat:@".%ld",self.CurrentStep];
                NSString *ImageFilehead =  [FilePrefix stringByAppendingString:numstring];
                [_kemoImageMaker SalectSaveKemoviewImageFile:MovieFormat
                                                  filePrefix:ImageFilehead];
            }else if(self.CurrentStep % 20 != 0){
                [_metalView draw];
            }
            if(self.CurrentStep % 20 == 0) [_metalView draw];
        }
    }
    self.stepDisplayFlag = 0;
    [[NSRunLoop mainRunLoop] runUntilDate:[NSDate dateWithTimeIntervalSinceNow:0.0]];

    if (MovieFormat == SAVE_QT_MOVIE)[_KemoviewQTMaker CloseKemoviewMovieFile];
        
    kemoview_viewer_evolution(istep_current, kemo_sgl);
    self.CurrentStep = istep_current;
    [_metalView UpdateImage:kemo_sgl];
}

-(void) SaveQuiltMovieEvolution:(NSInteger) MovieFormat
                     filePrefix:(NSString *) FilePrefix
                       kemoview:(struct kemoviewer_type *) kemo_sgl;
{
    NSInteger iframe;
    int istep_current = kemo_sgl->istep_evo;
    
    if(MovieFormat == SAVE_QT_MOVIE){
        NSString *Filename = [FilePrefix stringByAppendingPathExtension:@"mov"];
        if([_KemoviewQTMaker OpenQuiltQTMovieFile:Filename
                                         kemoview:kemo_sgl] != 0) return;
    }
    
    kemoview_set_view_integer(ISET_DRAW_MODE, FULL_DRAW, kemo_sgl);
    kemoview_set_view_integer(ISET_ROTATE_INCREMENT, IZERO, kemo_sgl);
    kemoview_step_viewmatrix(IZERO, kemo_sgl);

    long num = self.EvolutionEndStep - self.EvolutionStartStep;
    self.stepDisplayFlag = 1;
    [[NSRunLoop mainRunLoop] runUntilDate:[NSDate dateWithTimeIntervalSinceNow:0.0]];
    for(self.CurrentStep = self.EvolutionStartStep;self.CurrentStep<self.EvolutionEndStep+1;self.CurrentStep++){
        self.stepToDisplay = (float) (self.CurrentStep - self.EvolutionStartStep) / (float) num;
        [[NSRunLoop mainRunLoop] runUntilDate:[NSDate dateWithTimeIntervalSinceNow:0.0]];

        if( ((self.CurrentStep-self.EvolutionStartStep)%self.EvolutionIncrement) == 0) {
            kemoview_viewer_evolution((int) self.CurrentStep, kemo_sgl);

            if(MovieFormat == SAVE_QT_MOVIE) {
                iframe = (self.CurrentStep - self.EvolutionStartStep) / self.EvolutionIncrement;
                CMTime frameTime = CMTimeMake((int64_t)iframe, (int) self.FramePerSecond);
                [_KemoviewQTMaker AddKemoviewQuiltToMovie:frameTime
                                                   degree:IZERO
                                                     axis:IONE
                                                 kemoview:kemo_sgl];
             }else if(MovieFormat != NO_SAVE_FILE){
                NSString *numstring = [NSString stringWithFormat:@".%ld",self.CurrentStep];
                NSString *ImageFilehead =  [FilePrefix stringByAppendingString:numstring];
                [_kemoImageMaker SalectSaveKemoQuiltImageFile:MovieFormat
                                                   filePrefix:ImageFilehead
                                                       degree:IZERO
                                                         axis:IONE
                                                     kemoview:kemo_sgl];
             }else if(self.CurrentStep % 20 != 0){
                 [_metalView draw];
             }
             if(self.CurrentStep % 20 == 0) [_metalView draw];
        }
    }
    self.stepDisplayFlag = 0;
    [[NSRunLoop mainRunLoop] runUntilDate:[NSDate dateWithTimeIntervalSinceNow:0.0]];

    if(MovieFormat == SAVE_QT_MOVIE) [_KemoviewQTMaker CloseKemoviewMovieFile];
    
    kemoview_viewer_evolution((int) istep_current, kemo_sgl);
    self.CurrentStep = istep_current;
    [_metalView UpdateImage:kemo_sgl];
}


// ---------------------------------

- (IBAction)SendToClipAsTIFF:(id)sender
{
    [_kemoImageMaker SendImageToClipboardAsTIFF];
}

// ---------------------------------

- (IBAction)GetRotationMovieFPS:(id)sender
{
    struct kemoviewer_type *kemo_sgl = [_kmv KemoViewPointer];
    [self ShowMetalRotation:kemo_sgl
                numRotation:self.NumTeetRotation];
}

- (IBAction)ShowRotationMovie:(id)sender;
{
    struct kemoviewer_type *kemo_sgl = [_kmv KemoViewPointer];
    [self ShowMetalRotation:kemo_sgl
                numRotation:1];
}

- (IBAction)ShowQuiltMovie:(id)sender;
{
    struct kemoviewer_type *kemo_sgl = [_kmv KemoViewPointer];
    [self PreviewQuiltImages:kemo_sgl];
}

- (IBAction)ShowEvolutionMovie:(id)sender;
{
    NSInteger CurrentMovieFormat = NO_SAVE_FILE;
	NSString *EmptyPrefix = [[NSString alloc] initWithUTF8String:" "];
    struct kemoviewer_type *kemo_sgl = [_kmv KemoViewPointer];
    
    if(kemoview_get_quilt_nums(kemo_sgl, ISET_QUILT_MODE) == 1){
        [self SaveQuiltMovieEvolution:CurrentMovieFormat
                           filePrefix:EmptyPrefix
                             kemoview:kemo_sgl];
    }else{
        [self SaveQTmovieEvolution:CurrentMovieFormat
                        filePrefix:EmptyPrefix
                          kemoview:kemo_sgl];
    }
}


- (void) SelectRotationMovieFile:(NSString *)RotateImageFilename
                        kemoview:(struct kemoviewer_type *) kemo_sgl
{
    NSUserDefaults* defaults = [_movie_defaults_controller defaults];

    NSString *RotateImageFileext =  [RotateImageFilename pathExtension];
    NSString *RotateImageFilehead = [RotateImageFilename stringByDeletingPathExtension];
    
    NSInteger CurrentMovieFormat = [_kemoImageMaker SetImageFileFormatID:RotateImageFileext];
    
    if(CurrentMovieFormat == SAVE_UNDEFINED){
        CurrentMovieFormat = kemoview_get_view_integer(kemo_sgl, MOVIE_FORMAT_FLAG);
    }
    
    kemoview_set_view_integer(ISET_DRAW_MODE, MOVIE_DRAW, kemo_sgl);
    if(kemoview_get_quilt_nums(kemo_sgl, ISET_QUILT_MODE) == 1){
        [self SaveQuiltMovieRotation:CurrentMovieFormat
                          filePrefix:RotateImageFilehead
                            kemoview:kemo_sgl];
    }else{
        [self SaveQTMovieRotation:CurrentMovieFormat
                       filePrefix:RotateImageFilehead
                         kemoview:kemo_sgl];
    }
}

- (void) SelectEvolutionMovieFile:(NSString *)EvolutionMovieFilename
                         kemoview:(struct kemoviewer_type *) kemo_sgl;

{
    NSUserDefaults* defaults = [_movie_defaults_controller defaults];
    NSString * EvolutionImageFileext =  [EvolutionMovieFilename pathExtension];
    NSString * EvolutionImageFilehead = [EvolutionMovieFilename stringByDeletingPathExtension];
    NSInteger CurrentMovieFormat = [_kemoImageMaker SetImageFileFormatID:EvolutionImageFileext];
    
    if(CurrentMovieFormat == SAVE_UNDEFINED){
        CurrentMovieFormat = kemoview_get_view_integer(kemo_sgl, MOVIE_FORMAT_FLAG);
    };

    if(kemoview_get_quilt_nums(kemo_sgl, ISET_QUILT_MODE) == 1){
        [self SaveQuiltMovieEvolution:CurrentMovieFormat
                           filePrefix:EvolutionImageFilehead
                             kemoview:kemo_sgl];
    }else{
        [self SaveQTmovieEvolution:CurrentMovieFormat
                        filePrefix:EvolutionImageFilehead
                          kemoview:kemo_sgl];
    }
    return;
}

- (IBAction)SaveRotationMovie:(id)sender;
{
    NSSavePanel *RotateImageSavePanelObj = [NSSavePanel savePanel];
    [RotateImageSavePanelObj beginSheetModalForWindow:window
                                    completionHandler:^(NSInteger RotateImageSaveInt){
        if (RotateImageSaveInt == NSModalResponseOK) {
            NSString *RotateImageFilename = [[ RotateImageSavePanelObj URL] path];
            [RotateImageSavePanelObj orderOut:nil];
            struct kemoviewer_type * kemo_sgl = [_kmv KemoViewPointer];
            [self SelectRotationMovieFile:RotateImageFilename
                                 kemoview:kemo_sgl];
        };
                                    }];
}

- (IBAction)SaveEvolutionMovie:(id)sender;
{
    NSSavePanel *EvolutionImageSavePanelObj = [NSSavePanel savePanel];
    [EvolutionImageSavePanelObj beginSheetModalForWindow:window
                                    completionHandler:^(NSInteger EvolutionImageSaveInt){
    if(EvolutionImageSaveInt == NSModalResponseOK){
        NSString *EvolutionMovieFilename = [[ EvolutionImageSavePanelObj URL] path];
        [EvolutionImageSavePanelObj orderOut:nil];
        struct kemoviewer_type * kemo_sgl = [_kmv KemoViewPointer];
        [self SelectEvolutionMovieFile:EvolutionMovieFilename
                              kemoview:kemo_sgl];
    };
                                    }];
}

- (IBAction)SetFramePerSecond:(id)sender;
{
    [_metalView setNeedsDisplay: YES];
    return;
}

- (IBAction)getMovieFormatFlag:(id)sender
{
    NSUserDefaults* defaults = [_movie_defaults_controller defaults];
    MovieFormatFlag = [[defaults stringForKey:@"MovieFormatID"] intValue];
    MovieFormatFlag = [[movieFormat_item selectedCell] tag];
    
    struct kemoviewer_type * kemo_sgl = [_kmv KemoViewPointer];
    kemoview_set_view_integer(MOVIE_FORMAT_FLAG, (int) MovieFormatFlag, kemo_sgl);
/*
    printf("Tako post %ld %d\n", MovieFormatFlag,
            kemoview_get_view_integer(kemo_sgl, MOVIE_FORMAT_FLAG));
*/
};

- (IBAction)SetEvolutionSteps:(id)sender{
    [_metalView setNeedsDisplay: YES];
    return;
};

- (IBAction)ChooseRotateAxis:(id)sender{
    RotationAxisID = [[rotationAxis selectedCell] tag];
};

@end
