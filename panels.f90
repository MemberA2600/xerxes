MODULE panels
    USE debugWindow
    USE engineConstants
    USE colors
    USE WINTERACTER
    USE RESID
    USE ImageFactory
    USE Screen

    IMPLICIT NONE

    PRIVATE
    PUBLIC                          :: drawPanels, initPanelImageFiles

    logical, parameter              :: printRoutineNames = .FALSE.
    
    type(imageFile)                 :: panelAva, panelTop, panelBottom, panelText, &
                                       fontNames, fontSpeech

    contains

    subroutine initPanelImageFiles()
        if (printRoutineNames) call writeOutDebug("initImageFiles")

        panelAva%name         = "PanelAva"
        panelAva%nameLen      = len_trim(panelAva%name)
        panelAva%fileName     = trim(panelAva%name) // ".xxp"

        panelTop%name         = "PanelTop"
        panelTop%nameLen      = len_trim(panelTop%name)
        panelTop%fileName     = trim(panelTop%name) // ".xxp"

        panelBottom%name      = "PanelBottom"
        panelBottom%nameLen   = len_trim(panelBottom%name)
        panelBottom%fileName  = trim(panelBottom%name) // ".xxp"

        panelText%name        = "PanelText"
        panelText%nameLen     = len_trim(panelText%name)
        panelText%fileName    = trim(panelText%name) // ".xxp"

        fontNames%name        = "FontNames"
        fontNames%nameLen     = len_trim(fontNames%name)
        fontNames%fileName    = trim(fontNames%name) // ".xxp"

        fontSpeech%name       = "FontSpeech"
        fontSpeech%nameLen    = len_trim(fontSpeech%name)
        fontSpeech%fileName   = trim(fontSpeech%name) // ".xxp"

        call panelAva%loadImage()
        call panelTop%loadImage()
        call panelBottom%loadImage()
        call panelText%loadImage()
        call fontNames%loadImage()
        call fontSpeech%loadImage()

    end subroutine

    subroutine drawPanels()
        if (printRoutineNames) call writeOutDebug("drawPanels")

        


    end subroutine

END MODULE panels
