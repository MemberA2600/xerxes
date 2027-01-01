MODULE GameMap
    USE, INTRINSIC :: ISO_C_BINDING
    USE debugWindow
    USE dataLoader
    USE WINTERACTER
    USE RESID
    USE subs
    USE engineConstants
    USE inpout
    USE dict
    USE ImageFactory
    USE sprite7up    
    USE gameobject    
    USE inputreader
    USE screen
    USE winapis
    USE KERNEL32, WinSleep => Sleep
    USE adlib
    USE TriggerAction
    USE areas
    USE panels
    USE realClock

    implicit none

    private
    public   :: openBasicSettingsWindow, mapBasicSettings, initMapTimer, &
                runGameLogic, doThingsOnMapEditor, closeMapEditor, UnitChooser, UnitAdderCheck, &
                setSelection, saveMap, loadMap, getUnitNameDialogLoop, isItaUnitSettingsDialog, &
                loadMapByNameAndRunIt, getMapTyp

    integer(1), parameter :: NORMAL_ADD = 0, LOAD_ADD = 1, FLUSH_ADD = 2    

    logical, parameter                                 :: printRoutineNames = .FALSE.                                                  
    logical                                            :: canKill = .FALSE., ADDERLOOP = .FALSE., MAPLOOP = .FALSE.
    character(NAME_MAX_LEN), dimension(:), allocatable :: baseFloorList, floorList, musicList, decoList, &
                                                          baseUnitList, playerList, actionList 
    character(NAME_MAX_LEN), dimension(4), parameter   :: weatherNamesKeys = (/ & 
                                                       "dayNorm", "nightNorm", "dayRain","nightRain" /) 
    character(NAME_MAX_LEN), dimension(4)              :: weatherNames

    integer(1), parameter :: DIV_FLOOR = 32, DIV_UNIT = 8
    integer(1), parameter :: typeNumWalk = 3, typeNumFight = 2, typeNumWatch = 1

    character(NAME_MAX_LEN), dimension(typeNumWalk), parameter :: typeNamesWalk =  &
                           (/ "floor", "floorDecoration", "commonUnit" /)

    character(NAME_MAX_LEN), dimension(typeNumFight), parameter :: typeNamesFight =  &
                           (/ "floor", "floorDecoration" /)

    character(NAME_MAX_LEN), dimension(typeNumWatch), parameter :: typeNamesWatch =  &
                           (/ "floor" /)

    character(NAME_MAX_LEN), dimension(:), allocatable :: typeNamesTrans
    character(NAME_MAX_LEN), dimension(:), allocatable :: unitNameList

    integer(1)                                           :: selectedType
    integer(4),              dimension(:,:), allocatable :: playerSteps
    character(NAME_MAX_LEN), dimension(:)  , allocatable :: followers

    character(2)                                       :: lastDir

    integer(1), parameter                              :: stepOnMap = 10
    integer(2), parameter                              :: COLOR_GREEN = 253, COLOR_RED = 241
    integer(1)                                         :: lastNum

    integer(1), parameter                              :: NO_SELECT          = 0, &
                                                          SELECT_FLOOR       = 1, &
                                                          SELECT_DECORATIONS = 2, &
                                                          SELECT_UNIT        = 3, &
                                                          SELECT_COMMON_UNIT = 3  
    

    integer(1)                                         :: selectMode = NO_SELECT
    character(NAME_MAX_LEN)                            :: autoSpawnerName, spawnPlayerName

    type(counterTimer)                                 :: timerC, movementIdle

    logical                                            :: placeActive     = .FALSE., allowed
    character(NAME_MAX_LEN)                            :: placeObjName
    type(objectData), pointer                          :: placeObj         
    type(imageFile) , pointer                          :: placeImg
    integer(1)                                         :: placeTyp, placeFilter
    integer(4)                                         :: XOnScreen, YOnScreen 

    type Map
         character(4)                          :: header
         integer(1)                            :: nameLen, typ = MAP_WALKING, &
                                                  defWeather = WEATHER_DAY_NORM, &
                                                  defFilter  = NO_FILTER      
         character(NAME_MAX_LEN)               :: name, musicPlaying, defaultMusic = ""
         integer(4)                            :: width, height
            
    end type

    logical                                    :: lockCameraToPlayer = .FALSE., paused = .FALSE.
    integer(1)                                 :: cameraFollowUnit   = 0
    integer(4)                                 :: cameraDestX = 0, cameraDestY = 0 

    type(spritePoz), pointer                   :: selectedUnit, playerOnMap
    type(map), target                          :: currentMap

    integer(1)                                 :: mapTypeOld, weatherOld, mapTypePrev
    integer(4)                                 :: widthOld, heightOld
    character(NAME_MAX_LEN)                    :: defaultFloorOld, defaultFloor, &
                                                  playerOnMapName = "" 
    type backUpData
         logical                                            :: active = .FALSE.
         character(NAME_MAX_LEN)                            :: playerName
         integer                                            :: playerX, playerY   
         character(NAME_MAX_LEN), dimension(:), allocatable :: followers
    end type

    type setUnitBuffer
         character(NAME_MAX_LEN)    :: name, oName
         integer(4)                 :: x, y
         integer(1)                 :: layerNum
    end type

    type(setUnitBuffer), dimension(:), allocatable :: SUBuff

    real                                        :: waitMulti 

    type(backUpData)                       :: backup
    type(Clock)                            :: elapsedTimeClock, attackClock, waitClock
    integer(8)                             :: elapsedSecBackUp    

    type(clock), dimension(:), allocatable :: customClocks

    logical                 :: waiting = .FALSE.
    integer(8)              :: waitingTriggerGRPNum = 0, waitingActionListNum = 0, waitingAction = 0
    character(NAME_MAX_LEN) :: waitingExternalAction = ""

    TYPE NPC
        character(NAME_MAX_LEN) :: name, primaryAction, secondaryAction
        integer(1)              :: mode
        logical                 :: first, flashing, looking
    END TYPE

    type(NPC), dimension(:), allocatable, target :: npcList

    integer(1), parameter       :: NPC_AFTER_FIRST = 1, NPC_AFTER_DISABLE = 2, NPC_AFTER_SECONDARY = 3
    integer(1)                  :: NPC_TYPE

    contains
!
!   Unit Stuff
!

    subroutine addToSUBUff(name, x, y, layerNum, oName)
         character(*)               :: name, oName
         integer(4)                 :: x, y
         integer(1)                 :: layerNum, rc
         integer(8)                 :: num, num2

         type(setUnitBuffer), dimension(:), allocatable :: temp

         if (printRoutineNames) call writeOutDebug("addToSUBUff")

         if (allocated(SUBuff) .EQV. .FALSE.) then
             allocate(SUBuff(SIZE_INIT), stat = rc) 
             if (rc /= 0) call displayDebug("Failed to init SUBuff!")

             do num = 1, SIZE_INIT, 1
                SUBuff(num)%name = ""
             end do   
         end if   

         num2 = 0

         do num = 1, size(SUBuff), 1
            if (SUBuff(num)%name == "") then
                num2 = num 
                exit
            end if
         end do   

         if (num2 == 0) then
             num2 = size(SUBuff)

             allocate(temp(num2 + SIZE_ADD), stat = rc) 
             if (rc /= 0) call displayDebug("Failed to init temp SUBuff!")

             temp(1:num2) = SUBuff
             call move_alloc(temp, SUBuff)

             do num = num2 + 1, size(SUBuff), 1
                SUBuff(num)%name = ""
             end do   

             num2 = num2 + 1
         end if   

         SUBuff(num2)%name     = name
         SUBuff(num2)%oName    = oName
         SUBuff(num2)%x        = x
         SUBuff(num2)%y        = y
         SUBuff(num2)%layerNum = layerNum

    end subroutine

    subroutine flushBuffer()
         integer(8)                 :: num
         integer(1)                 :: rc

         if (printRoutineNames) call writeOutDebug("flushBuffer")

         if (allocated(SUBuff) .EQV. .FALSE.) return

         do num = 1, size(SUBuff), 1
            if (SUBuff(num)%name /= "") then
                call setUnit(SUBuff(num)%name, SUBuff(num)%x, SUBuff(num)%y, & 
                             SUBuff(num)%layerNum, SUBuff(num)%oName, FLUSH_ADD)
            end if
         end do

         deallocate(SUBuff, stat = rc) 
         if (rc /= 0) call displayDebug("Failed to delete SUBuff!")

    end subroutine

    subroutine setUnit(name, x, y, layerNum, oName, loadType)
        type(objectData), pointer             :: obj
        integer(1)                            :: rc, loadType
        integer(1)                            :: layerNum
        integer(4)                            :: x, y
        character(*)                          :: name, oName
        character(NAME_MAX_LEN)               :: objName, n
        type(SpritePoz), pointer              :: p

        if (printRoutineNames) call writeOutDebug("setUnit")

        if (oName == "") then
            objName = name
        else
            objName = oName
        end if
        
        call getGameObjByName(obj, objName)

        n = name
        if (obj%objType == TYPE_AREA) then
            select case(loadType)
            case(LOAD_ADD)
                call addToSUBUff(name, x, y, layerNum, oName)
                return
            case(NORMAL_ADD)
                n = areaList(1)%name
            end select
        end if

        if (obj%unique) call removeByObjName(obj%name)

        select case(obj%objType)
        case(TYPE_FLOOR)
            if (layerNum == LAYER_BACKGROUND) then
                call createSpriteObjBackGround(n, obj%getEditorSprite(.TRUE., ""), &
                                               currentMap%defFilter, obj%name)
            else
                call createSpriteObjPlayGround(n, obj%getEditorSprite(.TRUE., ""), &
                                               x, y, currentMap%defFilter, obj%unique, obj%name)
            end if    
        case default
            if (getFly(obj) == 0) then
                call createSpriteObjPlayGround(n, obj%getEditorSprite(.TRUE., ""), &
                                               x, y, currentMap%defFilter, obj%unique, obj%name)
            else
                call createSpriteObjSky(n, obj%getEditorSprite(.TRUE., ""), x, y, &
                                              currentMap%defFilter, getFly(placeObj), obj%unique, obj%name)

            end if

        end select

        !call displayDebug("Name: " // name)
        !call displayDebugNumTxt("X: ", x)
        !call displayDebugNumTxt("Y: ", y)
        !call displayDebugNumTxt("Size: ", layerBlocks(LAYER_PLAYGROUND)%NextIndexP)

        select case(obj%objType)
        case (TYPE_AREA) 
            !call displayDebug(n // " " // returnSpriteName(n))
            call changeAllSpritesTo(n, objName, returnSpriteName(n), LAYER_PLAYGROUND)
        case(TYPE_NPC_1, TYPE_NPC_2)
            if (loadType == NORMAL_ADD) &
                call addOrUpdateNPCList(n, NPC_AFTER_SECONDARY, 0, "", "", "", 0)
        end select

    end subroutine

!
!   UnitList Stuff
 
    subroutine removeOutsiders(w, h)
        integer(1)                            :: b
        integer(4)                            :: w, h
        integer(8)                            :: ind
        logical                               :: was        
        if (printRoutineNames) call writeOutDebug("removeOutsiders")

        do b = 1, layerNum, 1
           was = .FALSE. 

           do ind = 1, layerBlocks(b)%nextIndexP, 1 
              if ((layerBlocks(b)%pozList(ind)%xw > w .OR.layerBlocks(b)%pozList(ind)%yh > h) .AND. &
                 (layerBlocks(b)%pozList(ind)%dontCountMe .EQV. .FALSE.)) then 

                  call layerBlocks(b)%pozList(ind)%killMe(.FALSE.)  
                  was = .TRUE.  
              end if  
           end do 
           if (was) call reorderPoz(b) 

        end do

    end subroutine

    subroutine removeByName(n)
        character(*)                          :: n
        integer(8)                            :: ind
        integer(1)                            :: b
        logical                               :: was        
        if (printRoutineNames) call writeOutDebug("removeByName")
        
        do b = 1, layerNum, 1
           do ind = 1, layerBlocks(b)%nextIndexP, 1 
              if (layerBlocks(b)%pozList(ind)%name == n.AND. &
                 (layerBlocks(b)%pozList(ind)%dontCountMe .EQV. .FALSE.)) then 

                  call layerBlocks(b)%pozList(ind)%killMe(.FALSE.)  
                  was = .TRUE.  

              end if  
           end do 
           if (was) call reorderPoz(b) 

        end do

    end subroutine

    subroutine removeByNameAndType(n, t)
        integer(1)                            :: t
        character(*)                          :: n
        integer(8)                            :: ind
        integer(1)                            :: b
        logical                               :: was        
        if (printRoutineNames) call writeOutDebug("removeByNameAndType")
        
        do b = 1, layerNum, 1
           do ind = 1, layerBlocks(b)%nextIndexP, 1 
              if (layerBlocks(b)%pozList(ind)%typFlag == t.AND. &
                  layerBlocks(b)%pozList(ind)%name    == n.AND. &
                 (layerBlocks(b)%pozList(ind)%dontCountMe .EQV. .FALSE.)) then 

                  call layerBlocks(b)%pozList(ind)%killMe(.FALSE.)  
                  was = .TRUE.  

              end if  
           end do 
           if (was) call reorderPoz(b) 

        end do

    end subroutine

    subroutine removeByType(t)
        integer(1)                            :: t
        integer(8)                            :: ind
        integer(1)                            :: b
        logical                               :: was        
        if (printRoutineNames) call writeOutDebug("removeByType")
        
        do b = 1, layerNum, 1
           do ind = 1, layerBlocks(b)%nextIndexP, 1 
              if (layerBlocks(b)%pozList(ind)%typFlag == t.AND. &
                 (layerBlocks(b)%pozList(ind)%dontCountMe .EQV. .FALSE.)) then 

                  call layerBlocks(b)%pozList(ind)%killMe(.FALSE.)  
                  was = .TRUE.  

              end if  
           end do 
           if (was) call reorderPoz(b) 

        end do

    end subroutine

    subroutine removeByObjName(n)
        character(*)                          :: n
        integer(8)                            :: ind
        integer(1)                            :: b
        logical                               :: was        
        if (printRoutineNames) call writeOutDebug("removeByObjName")
        
        do b = 1, layerNum, 1
           do ind = 1, layerBlocks(b)%nextIndexP, 1 
              if (layerBlocks(b)%pozList(ind)%objectD%name == n .AND. &
                 (layerBlocks(b)%pozList(ind)%dontCountMe .EQV. .FALSE.)) then 

                  call layerBlocks(b)%pozList(ind)%killMe(.FALSE.)  
                  was = .TRUE.  

              end if  
           end do 
           if (was) call reorderPoz(b) 

        end do

    end subroutine

!
!   Map Stuff
!

    subroutine initMapTimer()
        real                            :: xMulti, yMulti        
        if (printRoutineNames) call writeOutDebug("initMapTimer")

        waitMulti = getMulti()
        call timerC%timerStart(PERFECT_WAIT)

    end subroutine

    function getMulti() result(r)
        integer(2), dimension(4)        :: window
        real                            :: xMulti, yMulti, r      
        if (printRoutineNames) call writeOutDebug("getMulti")

        window = getWindowDim()

        r = standards(9,1) / Window(1) / 2.5
        if (r < 1  )  r = 1
        if (r > 1.75) r = 1.75

    end function 

    function openBasicSettingsWindow(load) result(success)
       logical                 :: load

       integer(1)              :: success
       INTEGER                 :: ITYPE, selectedFloor, selectedWeather, musicVal
       TYPE(WIN_MESSAGE)       :: MESSAGE
       integer(1)              :: num 
       integer(2)              :: ind 
       integer                 :: w, h, m 
       logical                 :: nope 
       integer(8)              :: indP
       if (printRoutineNames) call writeOutDebug("openBasicSettingsWindow")

       success           = 0
       canKill           = .FALSE.
       placeActive       = .FALSE.

       do
         if (WInfoDialog(CurrentDialog) == 0) exit
         call sleep(1)
       end do 
       
       if (load) call DROPALLUNITS() 

       call getUnitNames(baseFloorList, TYPE_FLOOR, COLLECT_BASEFLOOR) 
       call getMusicList(musicList) 

       CALL WDialogLoad(IDD_MAP_BASICSETTINGS)
       CALL WDialogTitle(getWordInCurrentLang("basicSettings")) 

       CALL WDialogPutString(ID_MAP_BASICSETTINGS_OK, getWordInCurrentLang("ok")) 

       selectMode            = NO_SELECT 
       nullify(selectedUnit) 

       if (load) then
           CALL WDialogPutString(ID_MAP_BASICSETTINGS_Cancel, getWordInCurrentLang("load")) 
           call dropAllUnits() 
           call initMapTimer() 

           currentMap%typ        = MAP_WALKING 
           currentMap%defWeather = WEATHER_DAY_NORM
           currentMap%width      = wOfScreenBuffer
           currentMap%height     = hOfScreenBuffer
           defaultFloor          = "Grass"
           currentMap%name       = map_default 
   
           autoSpawnerName       = "" 
           spawnPlayerName       = ""
           lastNum               = 1 
           waitMulti             = getMulti()
       else 
           CALL WDialogPutString(ID_MAP_BASICSETTINGS_Cancel, getWordInCurrentLang("cancel")) 
           defaultFloor          = layerBlocks(LAYER_BACKGROUND)%pozList(1)%name
       end if
 
       mapTypeOld      = currentMap%typ 
       mapTypePrev     = currentMap%typ  
       weatherOld      = currentMap%defWeather  
       widthOld        = currentMap%width
       heightOld       = currentMap%height 
       defaultFloorOld = defaultFloor 

       CALL WDialogPutString(ID_MAP_BASICSETTINGS_NAME_LABEL, getWordInCurrentLang("mapName")) 
       CALL WDialogPutString(ID_MAP_BASICSETTINGS_TYPE_LABEL, getWordInCurrentLang("mapType")) 

       CALL WDialogPutString(IDF_MAP_TYPE_RADIO1, getWordInCurrentLang("walking")) 
       CALL WDialogPutString(IDF_MAP_TYPE_RADIO2, getWordInCurrentLang("fighting")) 
       CALL WDialogPutString(IDF_MAP_TYPE_RADIO3, getWordInCurrentLang("watching")) 

       CALL WDialogPutString(ID_MAP_BASICSETTINGS_WSIZE_L, getWordInCurrentLang("width")) 
       CALL WDialogPutString(ID_MAP_BASICSETTINGS_HSIZE_L, getWordInCurrentLang("height")) 

       CALL WDialogPutString(ID_MAP_BASICSETTINGS_FLOOR_L,   getWordInCurrentLang("defaultFloorType")) 
       CALL WDialogPutString(ID_MAP_BASICSETTINGS_WEATHER_L, getWordInCurrentLang("defaultWeather")) 
       CALL WDialogPutString(ID_MAP_BASICSETTINGS_MUSIC_L , getWordInCurrentLang("defaultMusic")) 
       CALL WDialogPutString(ID_MAP_BASICSETTINGS_MUSIC_C , getWordInCurrentLang("clear")) 

       call wDialogPutMenu(IDF_MAP_DEFAULT_FLOOR, baseFloorList, size(baseFloorList), 0)  
        
       do num = 1, size(weatherNames), 1
          weatherNames(num) = getWordInCurrentLang(weatherNamesKeys(num))
       end do 

       call wDialogPutMenu(IDF_MAP_DEFAULT_WEATHER, weatherNames, size(weatherNames), 0)  
       call wDialogPutMenu(IDF_MAP_DEFAULT_MUSIC  , musicList   , size(musicList   ), 0)  

       select case(mapTypeOld) 
       case(MAP_WALKING) 
            call WDialogPutRadioButton(IDF_MAP_TYPE_RADIO1)
       case(MAP_FIGHTING) 
            call WDialogPutRadioButton(IDF_MAP_TYPE_RADIO2)
       case(MAP_WATCHING) 
            call WDialogPutRadioButton(IDF_MAP_TYPE_RADIO3)
       end select  

       CALL WDialogPutString( ID_MAP_BASICSETTINGS_NAME, currentMap%name  )        
       CALL WDialogPutInteger(IDF_MAP_WSIZE            , currentMap%width   / wOfScreenBuffer)        
       CALL WDialogPutInteger(IDF_MAP_HSIZE            , currentMap%height  / hOfScreenBuffer)        

       do selectedFloor = 1, size(baseFloorList), 1
          if (baseFloorList(selectedFloor) == defaultFloor) exit   
       end do  

       selectedWeather = weatherOld
 
       call WDialogPutOption(IDF_MAP_DEFAULT_FLOOR  , selectedFloor) 
       call WDialogPutOption(IDF_MAP_DEFAULT_WEATHER, selectedWeather) 

       musicVal = 0 
       do ind = 1, size(musicList), 1 
          if (musicList(ind) == currentMap%defaultMusic) then 
              musicVal = ind
              exit    
          end if  
       end do 

       call WDialogPutOption(IDF_MAP_DEFAULT_MUSIC  , musicVal) 
       nope = .FALSE. 

       do
          CALL WDialogSelect(IDD_MAP_BASICSETTINGS)
          CALL WDialogShow(ITYPE=Modal)     
    
          if (WinfoDialog(CurrentDialog) == IDD_MAP_BASICSETTINGS) then 
              SELECT CASE (WinfoDialog(ExitButton))  
                  CASE(ExitField) 
                     nope = .TRUE.
                     EXIT
                  CASE(ID_MAP_BASICSETTINGS_Cancel) 
                     EXIT
                  CASE(ID_MAP_BASICSETTINGS_OK)
                     success = 1
                     EXIT
                  CASE(ID_MAP_BASICSETTINGS_MUSIC_C)
                     call WDialogPutOption(IDF_MAP_DEFAULT_MUSIC, 0) 
                  END SELECT
              end if
       end do 

       if (success == 1) then  

           call WDialogGetRadioButton(IDF_MAP_TYPE_RADIO1, m)
           CALL Wdialoggetinteger(IDF_MAP_WSIZE, w)
           CALL Wdialoggetinteger(IDF_MAP_HSIZE, h)        
    
           w = w * wOfScreenBuffer
           h = h * hOfScreenBuffer
    
           currentMap%width  = w
           currentMap%height = h
           currentMap%typ    = m
    
           call WDialogGetMenu(IDF_MAP_DEFAULT_FLOOR  , selectedFloor) 
           call WDialogGetMenu(IDF_MAP_DEFAULT_WEATHER, selectedWeather) 
    
           currentMap%defWeather = selectedWeather    
    
           CALL wDialogGetString(ID_MAP_BASICSETTINGS_NAME, currentMap%name) 

           if ((defaultFloorOld /= baseFloorList(selectedFloor)) .OR. (load)) then 
               if (load .EQV. .FALSE.) call layerBlocks(LAYER_BACKGROUND)%pozList(1)%killMe(.FALSE.) 
               call setUnit(baseFloorList(selectedFloor), 1, 1, LAYER_BACKGROUND, "", NORMAL_ADD)
           end if 

           if (selectedWeather /= weatherOld) then
               call setDefaultFilter(selectedWeather) 

               call setWeather(selectedWeather)
           end if  

           if (currentMap%width /= widthOld .OR. currentMap%height /= heightOld .OR. (load)) then
               call removeOutsiders(currentMap%width, currentMap%height)

               call setSize(currentMap%width, currentMap%height) 
           end if 

           call WDialogGetMenu(IDF_MAP_DEFAULT_MUSIC, musicVal) 

           If (musicVal > 0) then 
               currentMap%defaultMusic = musicList(musicVal) 
           else
               currentMap%defaultMusic = ""
           end if 

           call removeTriggersAndActions() 
       else 
           if ((load) .AND. (nope .EQV. .FALSE.)) then
               if (loadMap()) success = 1
           end if 
       end if 
         
       canKill = .TRUE.        

    end function

    subroutine setDefaultFilter(w)
        integer(1)          :: w
        if (printRoutineNames) call writeOutDebug("setDefaultFilter")

        !call displayDebugNum(w)

        select case(w)
        case(WEATHER_NIGHT_NORM)    
             currentMap%defFilter = FILTER_BLUE
        case(WEATHER_NIGHT_RAIN)    
             currentMap%defFilter = FILTER_BLUE
        case default
             currentMap%defFilter = NO_FILTER
        end select

    end subroutine

    subroutine mapBasicSettings()
        integer(4)                  :: mapType
        if (printRoutineNames) call writeOutDebug("mapBasicSettings")

        if (canKill .EQV. .TRUE.) then 
            CALL WDialogUnLoad()
            canKill = .FALSE.
        else
            if (WinfoDialog(CurrentDialog) == IDD_MAP_BASICSETTINGS) then
                call WDialogGetRadioButton(IDF_MAP_TYPE_RADIO1, mapType)
    
                if (mapType /= mapTypePrev) then
                    select case(mapType)
                    case(MAP_WALKING)
                         CALL WDialogFieldState(IDF_MAP_WSIZE, ENABLED) 
                         CALL WDialogFieldState(IDF_MAP_HSIZE, ENABLED) 
                    case default
                         CALL WDialogFieldState(IDF_MAP_WSIZE, DISABLED) 
                         CALL WDialogFieldState(IDF_MAP_HSIZE, DISABLED) 
    
                         CALL Wdialogputinteger(IDF_MAP_WSIZE, 1)
                         CALL Wdialogputinteger(IDF_MAP_HSIZE, 1)
                    end select
                end if
    
                mapTypePrev = mapType
            end if
        end if

    end subroutine

    subroutine runGameLogic()
        integer(4)                     :: camXDiff, camYDiff, camXAdd, camYAdd, num
        if (printRoutineNames) call writeOutDebug("runGameLogic")
       
        if (WinfoDialog(CurrentDialog) == 0) then
            call runTriggers(.FALSE.)
            elapsedSecBackUp = elapsedTimeClock%getClockTimeAsSec()
            call addPointerByName(playerOnMap, LAYER_PLAYGROUND, playerOnMapName) 

            call passer()

            select case(currentMap%typ) 
            case(MAP_WALKING) 
                if (waiting) call waitClock%runClock()

                if (paused .EQV. .FALSE.) then
                    call elapsedTimeClock%runClock()

                    call standIdleChange()
                    do while (movementIdle%timerEnded())
                        call movePlayerWalking()
                        movementIdle%started = (movementIdle%started + &
                                                movementIdle%diffCheck ) 
                        if (allocated(followers)) then
                            if (size(followers) > 0) call followersFollow()
                        end if
                    end do

                    call attackClock%runClock()

                    if (allocated(customClocks)) then
                        do num = 1, size(customClocks), 1
                           call customClocks(num)%runClock() 
                        end do
                    end if
                end if

                if (lockCameraToPlayer .EQV. .TRUE.) then
                    call getAndcorrectCameraPoz(playerOnMap%x, playerOnMap%y, cameraDestX, cameraDestY)                 
                end if

                if (cameraDestX /= getOffsetX() .OR. cameraDestY /= getOffsetY()) then
                    if (cameraFollowUnit == 0) then
                        call setOffSet(cameraDestX, cameraDestY)
                    else
                        camXDiff = cameraDestX - getOffsetX()
                        camYDiff = cameraDestY - getOffsetY()
    
                        if (abs(camXDiff) <= cameraFollowUnit .AND. abs(camYDiff) <= cameraFollowUnit) then
                            call setOffSet(cameraDestX, cameraDestY)                    
                        else
                            if (abs(camXDiff) > abs(camYDiff)) then
                                camXAdd = cameraFollowUnit
                                camYAdd = nint(real(cameraFollowUnit) * &
                                              real(abs(camYDiff)) / real(abs(camXDiff)))
                            else
                                camYAdd = cameraFollowUnit
                                camXAdd = nint(real(cameraFollowUnit) * &
                                              real(abs(camXDiff)) / real(abs(camYDiff)))
                            end if

                            if (camXDiff < 0) camXAdd = camXAdd * -1
                            if (camYDiff < 0) camYAdd = camYAdd * -1
    
                            call AddToOffSet(camXAdd, camYAdd)                    
    
                        end if    
                    end if
                end if

                call checkPlayerInAreas(LAYER_PLAYGROUND)
                call checkForClosestUnitToInteractWith(LAYER_PLAYGROUND)
            end select

        end if
    end subroutine
    
    subroutine checkForClosestUnitToInteractWith(b)
        integer(1)               :: b
        integer(4)               :: closestDist, tempDist
        integer(1), parameter    :: maxDist = 55, lookDist = 110
        integer(8)               :: ind
        integer(4)               :: x1, x2, y1, y2
        type(SpritePoz), pointer :: that, closest, f
        type(NPC)      , pointer :: p1
        logical                  :: flash

        if (printRoutineNames) call writeOutDebug("checkForClosestUnitToInteractWith")
        if (waiting)                     return
        if (waitingExternalAction /= "") return

        if (checkBigTextBuffer()) return

        closestDist = int(maxDist, 4)**2 + 1
        nullify(closest)

        do ind = 1, layerBlocks(b)%nextIndexP, 1
           that => layerBlocks(b)%pozList(ind) 
 
           if (that%dontCountMe) cycle    
           if (that%hitBoxW <= 0 .OR. that%hitBoxH <= 0) cycle


           if ((associated(layerblocks(b)%spriteList(that%ind)%imageF) .EQV. .FALSE.) .OR. &
                          (layerblocks(b)%spriteList(that%ind)%active  .EQV. .FALSE.)) cycle

           if ((that%x < getOffsetX() .OR. that%x > getOffsetX() + wOfScreenBuffer)  .AND. &   
               (that%y < getOffsetY() .OR. that%y > getOffsetY() + hOfScreenBuffer)) cycle 
           
           if (that%typFlag /= TYPE_NPC_1 .AND. that%typFlag /= TYPE_NPC_2) cycle 
            
           if (that%typFlag == TYPE_NPC_1 .OR. that%typFlag == TYPE_NPC_2) then
               if (getActionForNPC(that%name) == "") cycle 
           end if  

           call calculateHBXY(playerOnMap, x1, y1, layerblocks(b)%spriteList(playerOnMap%ind)%w, &
                                                   layerblocks(b)%spriteList(playerOnMap%ind)%h)

           call calculateHBXY(that , x2, y2, layerblocks(b)%spriteList(that%ind)%w, &
                                             layerblocks(b)%spriteList(that%ind)%h)

           tempDist = (x2 - x1)**2 + (y2 - y1)**2

           if (tempDist < int(lookDist, 4)**2) then
               select case(that%typFlag) 
               case(TYPE_NPC_1, TYPE_NPC_2)
                    CALL getNPCbyName(p1, that%name, .TRUE.)  
                    if (p1%looking) call makeUnitFacing(that, playerOnMap)
               end select 
           end if             

           if (tempDist < closestDist .AND. tempDist <= int(maxDist, 4)**2) then
               closest     => that
               closestDist = tempDist
           end if
       end do

       if (associated(closest)) then
           select case(closest%typFlag) 
           case(TYPE_NPC_1, TYPE_NPC_2)
                CALL getNPCbyName(p1, closest%name, .TRUE.)  
           end select  

           if (getInGameControl(PRESS_ATTACK) .EQV. .FALSE.) then
 
               if (layerblocks(b)%spriteList(closest%ind)%tempFilter          == -1 .AND. & 
                   layerblocks(b)%spriteList(closest%ind)%tempFilterCountDown ==  0       &
                   ) then  
    
                   flash = .TRUE. 
    
                   select case(closest%typFlag) 
                   case(TYPE_NPC_1, TYPE_NPC_2)  
                        flash = p1%flashing 
                   end select 
    
                   if (flash) call layerblocks(b)%spriteList(closest%ind)%addTempFilter(FILTER_GREEN, 10, 45)
               end if 
           else 

               select case(closest%typFlag) 
               case(TYPE_NPC_1, TYPE_NPC_2) 
                    waitingExternalAction = getActionForNPC(closest%name)
                    p1%first = .FALSE.                        

                    call makeUnitFacing(playerOnMap, closest)
                    call makeUnitFacing(closest, playerOnMap)

                    if (allocated(followers)) then
                        if (size(followers) > 0) then
                            do ind = 1, size(followers), 1
                               if (followers(ind) == "") cycle
                               call addPointerByName(f, LAYER_PLAYGROUND, followers(ind))
                               call makeUnitFacing(f, closest)
                            end do
                        end if
                    end if

                    call runAction(waitingExternalAction)
                        
                    if (.not. waiting) waitingExternalAction = ""
               end select 
          end if
       end if 

    end subroutine

    subroutine makeUnitFacing(unit, lookAt)
        type(spritePoz), pointer :: unit, lookAt
        type(spritePoz)          :: dummy1, dummy2
        character(2)             :: newDir
        integer(4)               :: x1, y1, x2, y2
        integer(4)               :: dx, dy, sector
        real                     :: angle
    
        if (printRoutineNames) call writeOutDebug("makeUnitFacing")
    
        if (.not. associated(unit ))  return
        if (.not. associated(lookAt)) return
        
        dummy1 = unit
        dummy2 = lookAt
        
        call setHitBox(dummy1, &
            layerBlocks(unit%bufferNum)%spriteList(unit%ind)%w, &
            layerBlocks(unit%bufferNum)%spriteList(unit%ind)%h, &
            .TRUE.)
        
        call setHitBox(dummy2, &
            layerBlocks(lookAt%bufferNum)%spriteList(lookAt%ind)%w, &
            layerBlocks(lookAt%bufferNum)%spriteList(lookAt%ind)%h, &
            .TRUE.)
        
        call dummy1%getHitBoxCenter(x1, y1)
        call dummy2%getHitBoxCenter(x2, y2)
        
        dx = x2 - x1
        dy = y2 - y1
    
        if (dx == 0 .AND. dy == 0) return
    
        angle = atan2(real(dy), real(dx))
        sector = modulo(nint(angle / (acos(-1.0) / 4.0)), 8)
    
        select case(sector)
        case(0)
            newDir = "E"
        case(1)
            newDir = "SE"
        case(2)
            newDir = "S"
        case(3)
            newDir = "SW"
        case(4)
            newDir = "W"
        case(5)
            newDir = "NW"
        case(6)
            newDir = "N"
        case(7)
            newDir = "NE"
        end select
    
        if (layerBlocks(unit%bufferNum)%spriteList(unit%ind)%imageF%name == &
            unit%objectD%getSprite("stand" // trim(newDir))) return

        call unit%changeSprite( &
            unit%objectD%getSprite("stand" // trim(newDir)))
    
        call unit%idleCounter%timerRestart()
    
        if (associated(unit, playerOnMap)) lastDir = newDir
    
    end subroutine

    subroutine checkPlayerInAreas(b)
        integer(1)                  :: b
        integer(8)                  :: num, num2      
        character(NAME_MAX_LEN)     :: action

        if (printRoutineNames) call writeOutDebug("checkPlayerInAreas")
        if (allocated(areaList) .EQV. .FALSE.) return
        if (waiting) return
        if (checkBigTextBuffer()) return

        do num = 1, size(areaList), 1
           if (areaList(num)%name /= "") then 
               areaList(num)%playerInside = .FALSE. 

               do num2 = 1, layerBlocks(b)%nextIndexP, 1
                  if (layerBlocks(b)%pozList(num2)%name    == areaList(num)%name .AND. &
                      layerBlocks(b)%pozList(num2)%typFlag == TYPE_AREA) then

                      if ((areaList(num)%delete) .OR. (areaList(num)%timer%timerEnded())) then 
                          areaList(num)%playerInside = layerBlocks(b)%pozList(num2)%checkCollision(playerOnMap, .TRUE.)
                          if (areaList(num)%playerInside) then 
                              if (areaList(num)%action /= "") then

                                  call runAreaThings(layerBlocks(b)%pozList(num2)%name)
                                  call addPointerByName(playerOnMap, LAYER_PLAYGROUND, playerOnMapName)

                                  action = areaList(num)%action  
                                  waitingExternalAction = action
                                  call runAction(action)
                                  if (.not. waiting) waitingExternalAction = ""

                                  return  
                              end if  
                              exit
                          end if
                      end if  
                  end if  
               end do 
           end if 
        end do

    end subroutine

    subroutine runTriggers(mapStarted)
        logical, intent(in) :: mapStarted
        logical             :: passed
        integer(8)          :: ind, ind2, startIndex, endIndex, triggerCount, startIndex2, startIndex3
        if (printRoutineNames) call writeOutDebug("runTriggers")
    
        if (.not. allocated(actions )) return

        if (checkBigTextBuffer()) return

        if (waiting .EQV. .FALSE.) then
            waitingTriggerGRPNum = 0
            waitingActionListNum = 0
            waitingAction        = 0
        else
            if (waitClock%getClockTimeAsSec() > 0) return
            paused = .FALSE.
            
            call passer()
        end if

        if (waitingTriggerGRPNum == 0) then
            if (waitingExternalAction /= "") then
                call runAction(waitingExternalAction)
            
                if (.not. waiting) waitingExternalAction = ""
            
                return
            end if

            startIndex2 = 1
        else    
            startIndex2 = waitingTriggerGRPNum 
        end if

        if (.not. allocated(triggers )) return

        triggerGroups: &
        do ind = startIndex2, size(triggers), 1

            if (waiting .EQV. .FALSE.) then
                if (allocated(triggers(ind)%triggerList) .EQV. .FALSE.)    cycle triggerGroups
                if (allocated(triggers(ind)%actions)     .EQV. .FALSE.)    cycle triggerGroups
                if ((triggers(ind)%deactiv) .AND. (triggers(ind)%oneTime)) cycle triggerGroups
    
                triggerCount = size(triggers(ind)%triggerList, kind=8)
                if (triggerCount == 0) cycle triggerGroups
        
                if (any(triggers(ind)%triggerList%typ == TRIGGER_TYPE_NEVER)) &
                    cycle triggerGroups

                startIndex = 1
                do while (startIndex <= triggerCount)
                    endIndex = startIndex
                    do while (endIndex < triggerCount)
                        if (.not. triggers(ind)%triggerList(endIndex)%OR) exit
                        endIndex = endIndex + 1
                    end do
        
                    do ind2 = startIndex, endIndex
                        select case(triggers(ind)%triggerList(ind2)%typ)
                        case(TRIGGER_TYPE_STARTMAP) 
                            passed = mapStarted
                        case(TRIGGER_TYPE_NEVER)
                            cycle triggerGroups
                        case default
                            passed = checkTrigger(triggers(ind)%triggerList(ind2))
                        end select

                        if (passed) exit
                    end do
        
                    if (passed .EQV. .FALSE.) cycle triggerGroups
    
                    startIndex = endIndex + 1
                end do
            end if
    
            if (waitingActionListNum == 0) then
                startIndex3 = 1    
            else
                startIndex3 = waitingActionListNum
            end if

            waitingActionListNum = 0

            do ind2 = startIndex3, size(triggers(ind)%actions)
               call runAction(triggers(ind)%actions(ind2))
               if (waiting) then
                   waitingTriggerGRPNum = ind
                   waitingActionListNum = ind2 
                   exit triggerGroups
               end if  
            end do

            if (triggers(ind)%oneTime) triggers(ind)%deactiv = .TRUE. 

        end do triggerGroups

        if (waiting .EQV. .FALSE.) then
            waitingTriggerGRPNum = 0
            waitingActionListNum = 0
            waitingAction        = 0
        end if

    end subroutine

    function checkTrigger(t) result(r)
        logical                   :: r 
        type(trigger)             :: t
        character(:), allocatable :: paramC1, paramC2, paramC3, paramC4, paramC5
        integer(2)                :: paramI1, paramI2, paramI3, paramI4, paramI5
        integer(1), dimension(3)  :: typs
        integer(1)                :: checkType, typ1, typ2, rc
        type(area), pointer       :: area
        integer(4)                :: x1, y1, x2, y2
        integer(8)                :: seconds1, seconds2, dist, distLimit        
        type(spritePoz), pointer  :: p1, p2        
        type(spritePoz)           :: dummy1, dummy2


        if (printRoutineNames) call writeOutDebug("checkTrigger")

        r = .FALSE.

        select case(t%typ)
        case(TRIGGER_TYPE_PRESS)
             paramI1 = t%paramList(1)%getAsInt()

            if (paramI1 >= PRESS_LEFT .AND. paramI1 <= PRESS_MENU) then
                r = getInGameControl(paramI1)
            end if
        case(TRIGGER_TYPE_ALWAYS)
             r = .TRUE.
        case(TRIGGER_TYPE_NEVER)
             r = .FALSE.
        case(TRIGGER_TYPE_EVERY)
             paramI1 = t%paramList(1)%getAsInt()
             paramI2 = t%paramList(2)%getAsInt()
             paramI3 = t%paramList(3)%getAsInt()

             seconds1 = elapsedTimeClock%getClockTimeAsSec()
             seconds2 = paramI1 * 3600 + paramI2 * 60 + paramI3

            if (seconds2 == 0) then
                r = .TRUE.
            else if (seconds2 > 0) then
                if (seconds1 /= elapsedSecBackUp .AND. seconds1 > 0) then
                    if (modulo(seconds1, seconds2) == 0) r = .TRUE.
                end if
            end if
        case(TRIGGER_TYPE_ELAPSEDTIME)
             paramI1 = t%paramList(1)%getAsInt()
             paramI2 = t%paramList(2)%getAsInt()
             paramI3 = t%paramList(3)%getAsInt()

             seconds1 = elapsedTimeClock%getClockTimeAsSec()
             seconds2 = paramI1 * 3600 + paramI2 * 60 + paramI3

             !call writeOutData("Elapsed", seconds1)   
             !call writeOutData("Trigger", seconds2)   

             if (seconds1 >= seconds2) r = .TRUE.   

        case(TRIGGER_TYPE_ENTER)
             paramC1 = t%paramList(1)%getAsChar()

             call getAreaByName(paramC1 , area)   
             if (associated(area)) then
                 if (area%playerInside) r = .TRUE.
             end if

             deallocate(paramC1, stat = rc) 

        case(TRIGGER_TYPE_DISTANCE)
             paramC1 = t%paramList(1)%getAsChar()
             paramC2 = t%paramList(2)%getAsChar()
             paramC3 = t%paramList(3)%getAsChar()
             paramI4 = t%paramList(4)%getAsInt()
        
             nullify(p1)
             nullify(p2)
        
             call addPointerByName(p1, LAYER_PLAYGROUND, paramC1)
             call addPointerByName(p2, LAYER_PLAYGROUND, paramC2)
        
             if (associated(p1) .AND. associated(p2) .AND. paramI4 >= 0) then
        
                 dummy1 = p1
                 dummy2 = p2
        
                 call setHitBox(dummy1, &
                     layerBlocks(p1%bufferNum)%spriteList(p1%ind)%w, &
                     layerBlocks(p1%bufferNum)%spriteList(p1%ind)%h, &
                     .TRUE.)
        
                 call setHitBox(dummy2, &
                     layerBlocks(p2%bufferNum)%spriteList(p2%ind)%w, &
                     layerBlocks(p2%bufferNum)%spriteList(p2%ind)%h, &
                     .TRUE.)
        
                 call dummy1%getHitBoxCenter(x1, y1)
                 call dummy2%getHitBoxCenter(x2, y2)
        
                 dist = (int(x2, 8) - x1)**2 + &
                        (int(y2, 8) - y1)**2
        
                 distLimit = int(paramI4, 8)**2
        
                 select case(paramC3)
                 case(equal)
                      r = (dist == distLimit)
                 case(notEqual)
                      r = (dist /= distLimit)
                 case(largerThan)
                      r = (dist >  distLimit)
                 case(largerOrEqual)
                      r = (dist >= distLimit)
                 case(smallerThan)
                      r = (dist <  distLimit)
                 case(smallerOrEqual)
                      r = (dist <= distLimit)
                 end select
             end if

        case(TRIGGER_TYPE_IFVALUE)
             paramC1 = t%paramList(1)%getAsChar()
             paramC2 = t%paramList(2)%getAsChar()
             paramC3 = t%paramList(3)%getAsChar()

             typs   = getTyps(paramC1, .TRUE.)
           
             if (typs(3) == TYPE_VARIABLE) then
                 if (typs(1) == VAR_INT) then 
                    paramI1 = getMapVarAsInt(paramC1)
                 else   
                    paramC1 = getMapVarAsChar(paramC1)
                 end if
             else
                 if (typs(1) == VAR_INT) then 
                    paramI1 = t%paramList(1)%getAsInt()
                 end if
             end if        
             typ1   = typs(1)
             typ2   = typs(2)

             typs   = getTyps(paramC3, .TRUE.)
           
             if (typs(3) == TYPE_VARIABLE) then
                 if (typs(1) == VAR_INT) then 
                    paramI3 = getMapVarAsInt(paramC3)
                 else   
                    paramC3 = getMapVarAsChar(paramC3)
                 end if
             else
                 if (typs(1) == VAR_INT) then 
                    paramI3 = t%paramList(3)%getAsInt()
                 end if
             end if          

             if (typs(1) == typ1) then
                 if (typ1 == VAR_INT) then
                     if (typ2 /= typs(2)) then    
                         call displayDebug("Compared values not compatible!#1 " // typText(paramC1, .TRUE.) // " " // typText(paramC3, .TRUE.))   
                     else   
                            
                         if (typ2 == TYPE_EMPTY) then
                             select case(paramC2)
                             case(equal)
                                 r = (paramI1 == paramI3)
                             case(notEqual)
                                 r = (paramI1 /= paramI3)
                             case(largerThan)   
                                 r = (paramI1 >  paramI3)
                             case(largerOrEqual)   
                                 r = (paramI1 >= paramI3)
                             case(smallerThan)
                                 r = (paramI1 <  paramI3)
                             case(smallerOrEqual)      
                                 r = (paramI1 <= paramI3)            
                             end select   
                          else
                             select case(paramC2)
                             case(equal)
                                 r = (paramI1 == paramI3)
                             case(notEqual)
                                 r = (paramI1 /= paramI3)   
                             case default
                                 call displayDebug("Not valid compare type found! " // paramC2)   
                             end select 
                          end if  
                     end if
                 else
                     select case(paramC2)
                     case(equal)
                         r = (paramC1 == paramC3)
                     case(notEqual)
                         r = (paramC1 /= paramC3)   
                     case default
                         call displayDebug("Not valid compare type found! " // paramC2)   
                     end select   
                 end if  
             else   
                 call displayDebug("Compared values not compatible!#2 " // typText(paramC1, .TRUE.) // " " // typText(paramC3, .TRUE.))   
             end if   

             deallocate(paramC1, stat = rc) 
             deallocate(paramC2, stat = rc) 
             deallocate(paramC3, stat = rc) 

        end select
    end function

    subroutine passer()
        if (printRoutineNames) call writeOutDebug("passer")

        call elapsedTimeClock%pauseClock(paused)

        call passThings(currentMap%typ, paused, &
                        currentMap%defFilter, currentMap%defWeather)


    end subroutine


    subroutine runAction(actionName) 
        character(*)              :: actionName
        integer(8)                :: ind, ind2, startInd, t
        character(:), allocatable :: paramC1, paramC2, paramC3, paramC4, paramC5, paramC6, paramC7
        integer(4)                :: paramI1, paramI2, paramI3, paramI4, paramI5, exponentStep 
        integer(2), dimension(3)  :: typs, typs3
        integer(1)                :: rc   
        logical                   :: oneMapOnly, skip 
        type(spritePoz), pointer  :: p1, p2        

        if (printRoutineNames) call writeOutDebug("actionName")

        do ind     = 1, size(actions), 1
           if (actionName /= actions(ind)%name) cycle 
           if (.not. allocated(actions(ind)%actionList)) return

           if (waitingAction == 0) then
               startInd = 1
           else
               startInd = waitingAction 
           end if

           waitingAction = 0
           waiting       = .FALSE.

           do ind2 = startInd, size(actions(ind)%actionList), 1  
              select case(actions(ind)%actionList(ind2)%typ)
              case(ACTION_TYPE_FLASH)
                  paramC1 = actions(ind)%actionList(ind2)%paramList(1)%getAsChar()
                  paramI2 = actions(ind)%actionList(ind2)%paramList(2)%getAsInt()

                  call addPointerByName(p1, LAYER_PLAYGROUND, paramC1)

                  if (associated(p1)) &
                  call layerBlocks(LAYER_PLAYGROUND)%spriteList(p1%ind)%addTempFilter(paramI2, 0, 0)  

                  deallocate(paramC1, stat = rc) 

              case(ACTION_TYPE_LOOK)
                  paramC1 = actions(ind)%actionList(ind2)%paramList(1)%getAsChar()
                  paramC2 = actions(ind)%actionList(ind2)%paramList(2)%getAsChar()
              
                  nullify(p1)
                  call addPointerByName(p1, LAYER_PLAYGROUND, paramC1)
                
                  if (associated(p1) .AND. any(paramC2 == directions)) then
               
                      call p1%changeSprite( &
                           p1%objectD%getSprite("stand" // trim(paramC2)))
                
                      call p1%idleCounter%timerRestart()
                
                      if (p1%typFlag == TYPE_PLAYER_MAP) lastDir = paramC2
                
                  end if
                
                  deallocate(paramC1, stat = rc)
                  deallocate(paramC2, stat = rc)

              case(ACTION_TYPE_LOOKAT)
                  paramC1 = actions(ind)%actionList(ind2)%paramList(1)%getAsChar()
                  paramC2 = actions(ind)%actionList(ind2)%paramList(2)%getAsChar()

                  call addPointerByName(p1, LAYER_PLAYGROUND, paramC1)
                  call addPointerByName(p2, LAYER_PLAYGROUND, paramC2)  

                  if (associated(p1) .AND. associated(p2)) then
                     call makeUnitFacing(p1, p2)  
                  end if

                  deallocate(paramC1, stat = rc) 
                  deallocate(paramC2, stat = rc) 
              case(ACTION_TYPE_NIGHT)
                  paramI1 = actions(ind)%actionList(ind2)%paramList(1)%getAsInt()
            
                  currentMap%defWeather = ibclr(currentMap%defWeather - 1, 0) + paramI1 + 1
            
                  call setWeather(currentMap%defWeather)
                  call setDefaultFilter(currentMap%defWeather)
                  call passer()              

              case(ACTION_TYPE_RAIN)
                  currentMap%defWeather = ibset(currentMap%defWeather - 1, 1) + 1
 
                  call setWeather(currentMap%defWeather)
                  call setDefaultFilter(currentMap%defWeather)
                  call passer()              

              case(ACTION_TYPE_CLEARW)
                  currentMap%defWeather = ibclr(currentMap%defWeather - 1, 1) + 1
            
                  call setWeather(currentMap%defWeather)
                  call setDefaultFilter(currentMap%defWeather)
                  call passer()              

              case(ACTION_TYPE_PAUSE)
                   paramI1 = actions(ind)%actionList(ind2)%paramList(1)%getAsInt()
                   paused  = (paramI1 == 1) 

                   if (paused .EQV. .FALSE.) then
                       call setTextPanelActive(.FALSE.)
                   else  
                       call stopMovingAll() 
                   end if  

              case(ACTION_TYPE_TEXT) 
                   paramC1 = actions(ind)%actionList(ind2)%paramList(getLang()+1)%getAsChar()
                   paramI2 = actions(ind)%actionList(ind2)%paramList(4)%getAsInt()
                   paramC3 = actions(ind)%actionList(ind2)%paramList(5)%getAsChar()

                   paused = .TRUE.
                   call setTextPanelActive(.TRUE.)
                   call setBigTextBuffer(paramC1, paramI2, paramC3) 
   
                   deallocate(paramC1, stat = rc) 
                   deallocate(paramC3, stat = rc) 
                   call stopMovingAll() 

                   waitingAction = ind2 + 1
                   waiting       = .TRUE.
                   call passer()

                   return

              case(ACTION_TYPE_AVA)
                   paramI1 = actions(ind)%actionList(ind2)%paramList(1)%getAsInt()
                   paramC2 = actions(ind)%actionList(ind2)%paramList(2)%getAsChar()
                   paramC3 = actions(ind)%actionList(ind2)%paramList(3)%getAsChar()
                   !paramI4 = actions(ind)%actionList(ind2)%paramList(4)%getAsInt()
                   paramC4 = actions(ind)%actionList(ind2)%paramList(4)%getAsChar()
                   paramC5 = actions(ind)%actionList(ind2)%paramList(5)%getAsChar()

                   paused = .TRUE.

                   call setAva(paramI1, paramC2, paramC3, paramC4, paramC5)  

                   deallocate(paramC2, stat = rc)
                   deallocate(paramC3, stat = rc)  
                   deallocate(paramC4, stat = rc)  
                   deallocate(paramC5, stat = rc)  

              case(ACTION_TYPE_DELAVA)
                   paramI1 = actions(ind)%actionList(ind2)%paramList(1)%getAsInt()

                   call delAva(paramI1)   
              case(ACTION_TYPE_DISABLEAREA)
                   call runAreaThings(actions(ind)%actionList(ind2)%paramList(1)%getAsChar())

              case(ACTION_TYPE_SPAWNPLAYER)
                   call spawnPlayerAtSpawner(actions(ind)%actionList(ind2)%paramList(2)%getAsChar(), &
                                             actions(ind)%actionList(ind2)%paramList(1)%getAsChar()  )
                   lockCameraToPlayer = .TRUE.
                   cameraFollowUnit   = 0

              case(ACTION_TYPE_ADDFOLLOWER)
                   call addToFollowers(actions(ind)%actionList(ind2)%paramList(1)%getAsChar())

              case(ACTION_TYPE_SETVALUE)
                   paramC1 = actions(ind)%actionList(ind2)%paramList(1)%getAsChar()
                   paramC2 = actions(ind)%actionList(ind2)%paramList(2)%getAsChar()                    
                   paramC3 = actions(ind)%actionList(ind2)%paramList(3)%getAsChar()                    

                   typs = getTyps(paramC3, .TRUE.) 
                   if (typs(2) /= TYPE_BOOL) then 
                       call displayDebug("setValue's third param is not a boolean! " // paramC3) 
                   else 
                       oneMapOnly = (boolToIntStr(paramC3) == "T") 
                   end if 
                
                   typs = getTyps(paramC1, .TRUE.) 
                   if (typs(3) /= TYPE_VARIABLE .AND. typs(1) /= VAR_CHAR) then
                       call displayDebug("setValue's first param is not a variable name or new name! " // paramC1) 
                   else
                       typs = getTyps(paramC2, .TRUE.) 
  
                       if (typs(1) == VAR_INT) then
                           if (typs(2) == TYPE_BOOL) then
                               call setMapVarAsBool(paramC1, paramC2, oneMapOnly) 
                           else 
                               paramI2 = actions(ind)%actionList(ind2)%paramList(2)%getAsInt()   
                               call setMapVarAsInt(paramC1, int(paramI2, 2), oneMapOnly) 
                           end if 
                       else 
                           call setMapVarAsChar(paramC1, paramC2, oneMapOnly) 
                       end if 
                   end if   
        
                   deallocate(paramC1, stat = rc) 
                   deallocate(paramC2, stat = rc)
                   deallocate(paramC3, stat = rc)  
                
              case(ACTION_TYPE_MATH)
                   paramC1 = actions(ind)%actionList(ind2)%paramList(1)%getAsChar()
                   paramC2 = actions(ind)%actionList(ind2)%paramList(2)%getAsChar()                    
                   paramC3 = actions(ind)%actionList(ind2)%paramList(3)%getAsChar()         
                   paramC4 = actions(ind)%actionList(ind2)%paramList(4)%getAsChar()         

                   typs  = getTyps(paramC1, .TRUE.) 
                   typs3 = getTyps(paramC3, .TRUE.) 

                   if (typs(1) /= VAR_INT .OR. typs(2) == TYPE_BOOL) then
                       call displayDebug("param1 is not an integer!" // paramC1) 
                   else 
                       if (typs3(1) /= VAR_INT .OR. typs3(2) == TYPE_BOOL) then
                           call displayDebug("param3 is not an integer!" // paramC3) 
                       else 
                           if (typs(3) == TYPE_VARIABLE) then 
                               paramI1 = getMapVarAsInt(paramC1) 
                           else
                               paramI1 = strToNum(paramC1)     
                           end if 

                           if (typs3(3) == TYPE_VARIABLE) then 
                               paramI3 = getMapVarAsInt(paramC3) 
                           else
                               paramI3 = strToNum(paramC3)     
                           end if 

                           skip = .FALSE. 
                           select case(paramC2) 
                           case(add) 
                                paramI2 = paramI1 + paramI3 
                           case(minus)
                                paramI2 = paramI1 - paramI3
                           case(multi)
                                paramI2 = paramI1 * paramI3 
                           case(divide)
                                if (paramI3 /= 0) then
                                    paramI2 = paramI1 / paramI3 
                                else
                                    call displayDebug("Zero Division! " // paramC1 // " " // paramC3 )
                                    skip = .TRUE.
                                end if
                           case(modul)
                                if (paramI3 /= 0) then
                                    paramI2 = modulo(paramI1, paramI3) 
                                 else
                                    call displayDebug("Zero Mod Division! " // paramC1 // " " // paramC3 )
                                    skip = .TRUE.
                                end if
                           case(power)
                                if (paramI3 < 0) then
                                    call displayDebug("Negative exponent in integer power!")
                                    skip = .TRUE.
                                else
                                    paramI2 = 1
                                
                                    do exponentStep = 1, paramI3
                                        paramI2 = paramI2 * paramI1
                               
                                        if (paramI2 < -32768 .or. paramI2 > 32767) then
                                            call displayDebug("Power overflow! " // paramC1 // " " // paramC3)
                                            skip = .TRUE.
                                            exit
                                        end if
                                    end do
                                end if      
                            case(root)   
                                if (paramI3 /= 0) then
                                    if (paramI1 < 0 .OR. paramI3 < 0) then
                                        call displayDebug("Negative Integer on Root! " // paramC1 // " " // paramC3 )
                                        skip = .TRUE.
                                    else
                                        paramI2 = paramI1 ** (1.0 / real(paramI3)) 
                                    end if
                                else
                                    call displayDebug("Zero Division on Root! " // paramC1 // " " // paramC3 )
                                    skip = .TRUE.
                                end if
                           end select 

                           if (skip .EQV. .FALSE.) then 
                               if (paramI2 > 32767 .OR. paramI2 < -32768) then
                                   call displayDebug("Overlow! " // paramC1 // " " // paramC2 // " " // paramC3)
                                   skip = .TRUE.
                               end if 
                           end if
                                             
                           if (skip .EQV. .FALSE.) then 
                               call setMapVarAsInt(paramC4, int(paramI2, 2), (getOneMapOnlySettings(paramC1) .OR. getOneMapOnlySettings(paramC3)) ) 
                           end if 
                       end if 
                   end if 

                   deallocate(paramC1, stat = rc) 
                   deallocate(paramC2, stat = rc) 
                   deallocate(paramC3, stat = rc) 
              case(ACTION_TYPE_DEBUG) 
                   paramC1 = actions(ind)%actionList(ind2)%paramList(1)%getAsChar()
                   paramC2 = actions(ind)%actionList(ind2)%paramList(2)%getAsChar()                     
                   typs  = getTyps(paramC2, .TRUE.) 

                   if (typs(3) == TYPE_VARIABLE) then
                       paramC2 = getMapVarAsChar(paramC2) 
                   end if 

                   call displayDebug(paramC1 // ": " // paramC2) 

                   deallocate(paramC1, stat = rc) 
                   deallocate(paramC2, stat = rc) 
              case(ACTION_TYPE_WAIT) 
                   if (ind2 /= size(actions(ind)%actionList)) then 
                       paramI1 = actions(ind)%actionList(ind2)%paramList(1)%getAsInt()
                       paramI2 = actions(ind)%actionList(ind2)%paramList(2)%getAsInt()
                       paramI3 = actions(ind)%actionList(ind2)%paramList(3)%getAsInt()

                       t = 3600 * paramI1 + 60 * paramI2 + paramI3 

                       if (t > 0) then 
                           waitingAction = ind2 + 1
                           waiting       = .TRUE. 
                           call waitClock%startClock("Waiting", paramI1, paramI2, paramI3, .TRUE., 0, 0, 0)

                           return 
                       end if 
                   end if 

              end select
           end do 
        
           if (waiting .EQV. .FALSE.) waitingAction = 0
           call passer()

           return 
        end do

    end subroutine

    subroutine stopMovingAll()
        integer(1)                :: ind    
        type(SpritePoz), pointer  :: follower
        if (printRoutineNames) call writeOutDebug("stopMovingAll")        

        call stopMoving(playerOnMap)
    
        if (allocated(followers)) then
            if (size(followers) > 0) then
                do ind = 1, size(followers), 1
                   if (followers(ind) == "") cycle
                   call addPointerByName(follower, LAYER_PLAYGROUND, followers(ind))
                   call stopMoving(follower) 
                end do
            end if
        end if

        call reorderPoz(LAYER_PLAYGROUND)
        call addPointerByName(playerOnMap, LAYER_PLAYGROUND, playerOnMapName)
    end subroutine

    subroutine stopMoving(p) 
        type(SpritePoz), pointer  :: p
        character(2)              :: dir
        character(NAME_MAX_LEN)   :: n
        if (printRoutineNames) call writeOutDebug("stopMoving")

        n   = layerBlocks(p%bufferNum)%spriteList(p%ind)%imageF%name
        dir = getDirFromName(n)

        call p%changeSprite(p%objectD%getSprite("stand" // trim(dir)))
        call p%idleCounter%timerRestart()

    end subroutine

    subroutine followersFollow()
        integer                   :: ind
        type(SpritePoz), pointer  :: follower
        integer(4)                :: destX, destY, dx, dy, step
        integer(2)                :: pixelAdd1, pixelAdd2
        character(2)              :: dir, prevDir
        character(NAME_MAX_LEN)   :: spriteBaseName, currentSpriteBaseName, n
        if (printRoutineNames) call writeOutDebug("followersFollow")
    
        do ind = 1, size(followers)
            if (followers(ind) == "") cycle
            call addPointerByName(follower, LAYER_PLAYGROUND, followers(ind))
    
            destX = playerSteps(ind * FOLLOWER_STEP, 1)
            destY = playerSteps(ind * FOLLOWER_STEP, 2)
    
            pixelAdd1 = 0
            pixelAdd2 = 0
            dir = ""
    
            if (destX /= -1) then
                dx = destX - follower%x
                dy = destY - follower%y
                step = getSpeed() / 7
    
                if (dx /= 0 .and. dy /= 0 .and. step > 0) then
                    step = max(1_4, step * 3 / 4)
                end if
    
                pixelAdd1 = int(sign(min(abs(dx), step), dx), kind=2)
                pixelAdd2 = int(sign(min(abs(dy), step), dy), kind=2)
            end if
    
            if (pixelAdd2 > 0) then
                dir = "S"
            else if (pixelAdd2 < 0) then
                dir = "N"
            end if
    
            if (pixelAdd1 > 0) then
                dir = trim(dir) // "E"
            else if (pixelAdd1 < 0) then
                dir = trim(dir) // "W"
            end if
    
            n = layerBlocks(follower%bufferNum)%spriteList(follower%ind)%imageF%name
            prevDir = getDirFromName(n)
    
            if (stringHas(n, "Stand")) then
                currentSpriteBaseName = "stand"
            else
                currentSpriteBaseName = "walk"
            end if
    
            if (dir /= "") then
                call follower%changeXY(pixelAdd1, pixelAdd2)
                spriteBaseName = "walk"
            else
                dir = prevDir
                spriteBaseName = "stand"
            end if
    
            if (spriteBaseName /= currentSpriteBaseName .or. dir /= prevDir) then
                call follower%changeSprite(follower%objectD%getSprite(trim(spriteBaseName) // trim(dir)))
                call follower%idleCounter%timerRestart()
            end if
    
            call reorderPoz(follower%bufferNum)
            call addPointerByName(playerOnMap, LAYER_PLAYGROUND, playerOnMapName)
        end do
    end subroutine

    subroutine movePlayerWalking()
        integer(4)              :: lastX, lastY, lastXW, lastYH
        integer(2)              :: pixelAdd 
        character(2)            :: dir
        character(NAME_MAX_LEN) :: spriteBaseName, currentSpriteBaseName, n 
        if (printRoutineNames) call writeOutDebug("movePlayerWalking")

        lastX  = playerOnMap%x
        lastY  = playerOnMap%y
        lastXW = playerOnMap%xw
        lastYH = playerOnMap%yh

        pixelAdd = getSpeed() / 7

        dir            = ""
        spriteBaseName = ""

        n = layerBlocks(playerOnMap%bufferNum)%spriteList(playerOnMap%ind)%imageF%name

        if      (stringHas(n, "Stand")) then 
                 currentSpriteBaseName = "stand" 
        else                               
                 currentSpriteBaseName = "walk" 
        end if
 
        if      (getInGameControl(PRESS_UP   )) then 
                 dir = "N"
        else if (getInGameControl(PRESS_DOWN )) then 
                 dir = "S"
        end if    
        
        if      (getInGameControl(PRESS_LEFT )) then 
                 dir = trim(dir) // "W"
        else if (getInGameControl(PRESS_RIGHT)) then 
                 dir = trim(dir) // "E"
        end if

        if (len_trim(dir) == 2) pixelAdd = pixelAdd * 3 / 4
            
        if (getInGameControl(PRESS_LEFT )) call playerOnMap%changeXY(- pixelAdd, 0) 
        if (getInGameControl(PRESS_RIGHT)) call playerOnMap%changeXY(  pixelAdd, 0)  
        if (getInGameControl(PRESS_UP   )) call playerOnMap%changeXY(0 ,- pixelAdd) 
        if (getInGameControl(PRESS_DOWN )) call playerOnMap%changeXY(0 ,  pixelAdd) 

        if (dir /= "") then
            if (playerOnMap%checkAllCollisions(.TRUE.)) then
                playerOnMap%x  = lastX    
                playerOnMap%y  = lastY  
                playerOnMap%xw = lastXW    
                playerOnMap%yh = lastYH    
    
                spriteBaseName = "stand"    
            else
                spriteBaseName = "walk"  
                if (allocated(playerSteps)) call shiftPlayerPozArray()
  
            end if
        else
            spriteBaseName = "stand"    
            dir = lastDir   
        end if

        if ((spriteBaseName /= "" .AND. spriteBaseName /= currentSpriteBaseName) .OR. dir /= lastDir) then
            lastDir = dir
            call playerOnMap%changeSprite(playerOnMap%objectD%getSprite(trim(spriteBaseName)  // trim(dir)))
            call playerOnMap%idleCounter%timerRestart()
        end if
        call reorderPoz(playerOnMap%bufferNum)
        call addPointerByName(playerOnMap, LAYER_PLAYGROUND, playerOnMapName)             
        
        !call appendDebug(abs(playerOnMap%x - LastX))            
        !call appendDebug(abs(playerOnMap%y - LastY))            
 
    end subroutine

    subroutine shiftPlayerPozArray()
        integer(2)              :: num
        if (printRoutineNames) call writeOutDebug("shiftPlayerPozArray")

        do num = size(playerSteps, 1), 2, -1
           playerSteps(num, 1) = playerSteps(num - 1, 1)
           playerSteps(num, 2) = playerSteps(num - 1, 2)

        end do

        call addPointerByName(playerOnMap, LAYER_PLAYGROUND, playerOnMapName)             
        playerSteps(1, 1) = playerOnMap%x
        playerSteps(1, 2) = playerOnMap%y

    end subroutine

    subroutine getAndcorrectCameraPoz(X, Y, cX, cY)
        integer(4)                  :: X , Y
        integer(4), intent(out)     :: cX, cY
        if (printRoutineNames) call writeOutDebug("getAndcorrectCameraPoz")

        cX = X - (wOfScreenBuffer / 2)
        cY = Y - (hOfScreenBuffer / 2)

        if (cX < 0) cx = 0
        if (cY < 0) cy = 0

        if (cX > currentMap%width  - wOfScreenBuffer) cX = currentMap%width  - wOfScreenBuffer
        if (cY > currentMap%height - hOfScreenBuffer) cY = currentMap%height - hOfScreenBuffer
    end subroutine

    subroutine standIdleChange()
        integer(1)              :: b
        integer(8)              :: ind    

        if (printRoutineNames) call writeOutDebug("standIdleChange")

        do b = 1, layerNum, 1
           do ind = 1, layerBlocks(b)%nextIndexP, 1 
              if (layerBlocks(b)%pozList(ind)%dontCountMe .EQV. .FALSE.) then 

                 if ((layerBlocks(b)%spriteList(layerBlocks(b)%pozList(ind)%ind)%active  .EQV. .FALSE.) .OR. &
           associated(layerBlocks(b)%spriteList(layerBlocks(b)%pozList(ind)%ind)%imageF) .EQV. .FALSE.) cycle

                 if (layerBlocks(b)%pozList(ind)%typFlag /= TYPE_PLAYER_MAP    .AND. &
                     layerBlocks(b)%pozList(ind)%typFlag /= TYPE_NPC_1         .AND. &
                     layerBlocks(b)%pozList(ind)%typFlag /= TYPE_FOLLOWER_MAP) cycle

                 if (stringHas(layerBlocks(b)%spriteList(layerBlocks(b)%pozList(ind)%ind)%imageF%name, "Stand")) then
                     if (layerBlocks(b)%pozList(ind)%idleCounter%timerEnded()) then 
                         call layerBlocks(b)%pozList(ind)%idleCounter%timerRestart()   
                         if (layerBlocks(b)%spriteList(layerBlocks(b)%pozList(ind)%ind)%flashing) cycle

                         if (randInt(0, 255) > 248) call layerBlocks(b)%pozList(ind)%changeSpriteEditor()
                     end if
                 end if
              end if  
           end do 

        end do

    end subroutine

    subroutine doThingsOnMapEditor()
        real                :: rX, rY
        logical             :: first
        if (printRoutineNames) call writeOutDebug("doThingsOnMapEditor")

        if (WinfoDialog(CurrentDialog) == 0 .OR. (placeActive)) then
            if (getInGameControl(PRESS_LEFT )) call addToOffSet(-1 * stepOnMap ,              0 )
            if (getInGameControl(PRESS_RIGHT)) call addToOffSet(     stepOnMap ,              0 )
            if (getInGameControl(PRESS_UP   )) call addToOffSet( 0             , -1 * stepOnMap )
            if (getInGameControl(PRESS_DOWN )) call addToOffSet( 0             ,      stepOnMap )

            call standIdleChange()
            MAPLOOP = .FALSE.

            if ((placeActive .EQV. .FALSE.) .AND. selectMode > NO_SELECT .AND. (ADDERLOOP .EQV. .FALSE.)) then
                 MAPLOOP = .TRUE.
                 if (clicked()) then
                    nullify(selectedUnit)

                    call setRxRy(rX, rY, .FALSE.)   
                    if (rx >= 0.0 .AND. rx <= 1.0 .AND. rY >= 0.0 .AND. rY <= 1.0) then
                        !call displayDebugNum(selectMode)

                        select case(selectMode)
                        case(SELECT_FLOOR)
                            call setXYOnScreen(rX, rY, DIV_FLOOR) 
                            call setSelectedPointer(TYPE_FLOOR, LAYER_PLAYGROUND)
                        case(SELECT_DECORATIONS)
                            call setXYOnScreen(rX, rY, DIV_FLOOR) 
                            call setSelectedPointer(TYPE_FLOOR_DECORATION, LAYER_PLAYGROUND)
                        case(SELECT_UNIT)
                            call setXYOnScreen(rX, rY, DIV_UNIT) 
                            call setSelectedPointer(TYPE_COMMON_UNIT, LAYER_PLAYGROUND)
                        end select
                    end if
                 end if
                   
                 first = .TRUE.   
                 if (associated(selectedUnit)) then
                     do 
                        call timerCT()  
                        call putSpritesOnBuffer(.TRUE.) 

                      ! x, y, w, h, c, b, fill, s   
                         call drawRectangle(selectedUnit%x - getOffsetX()        - 1, &
                                            selectedUnit%y - getOffsetY()        - 1, &
                                            selectedUnit%xw - selectedUnit%x     + 2, &
                                            selectedUnit%yh - selectedUnit%y     + 2, &
                                            changeRGB(COLOR_GREEN,                                    &
                                            flashing(lastNum / waitMulti), flashing(lastNum / waitMulti), flashing(lastNum / waitMulti)), & 
                                            LAYER_FOREGROUND, .FALSE., 1)
                        call buffer2Real()
                        if (deleted()) then
                            select case(selectedUnit%objectD%objType)
                            case(TYPE_PLAYER_SPAWNER) 
                                if (autoSpawnerName == selectedUnit%name) then
                                    autoSpawnerName = ""  
                                    spawnPlayerName = ""                      
                                end if 
                            case(TYPE_NPC_1, TYPE_NPC_2) 
                                call deleteNPCFromList(selectedUnit%name)
                            end select

                            call selectedUnit%killMe(.TRUE.)
                            nullify(selectedUnit)
                            !call displayDebugNum(layerBlocks(LAYER_PLAYGROUND)%NextIndexP)

                            exit
                        else if (cancelled()) then
                            nullify(selectedUnit)
                            exit
                        else if (first) then
                             first = .FALSE.   
                             if (selectedUnit%objectD%triggerable .EQV. .TRUE.) then
                                 select case(selectedUnit%objectD%objType)
                                 case(TYPE_PLAYER_SPAWNER)   
                                      call getUnitNameDialog(IDD_UNIT_SETTINGS_P_SPAWNER) 
                                 case(TYPE_AREA)   
                                      call getUnitNameDialog(IDD_UNIT_SETTINGS_AREA) 
                                 case(TYPE_NPC_1, TYPE_NPC_2)   
                                      NPC_TYPE = selectedUnit%objectD%objType  
                                      call getUnitNameDialog(IDD_UNIT_SETTINGS_NPC)  
                                 case default   
                                      call getUnitNameDialog(IDD_UNIT_SETTINGS_NAME_ONLY)  
                                 end select   
                            end if
                        end if

                     end do
                end if
            else
                nullify(selectedUnit)
            end if
            MAPLOOP = .FALSE.

        end if

    end subroutine

    subroutine timerCT()
        if (printRoutineNames) call writeOutDebug("timerCT")

        if (timerC%timerEnded()) then
            call timerC%timerRestart()  
            lastNum = lastNum + 1
            
            if (lastNum > (9 * waitMulti)-1 ) lastNum = 1 
        end if
    end subroutine     

    subroutine setSelectedPointer(typ, b)
        integer(1)              :: typ, b
        integer(8)              :: ind
        integer(4)              :: mapX, mapY
        if (printRoutineNames) call writeOutDebug("setSelectedPointer")

        nullifY(selectedUnit)

        mapX = XOnScreen + getOffsetX()
        mapY = YOnScreen + getOffsetY()

        do ind = 1, layerBlocks(b)%nextIndexP, 1
        
           if (mapX >= layerBlocks(b)%pozList(ind)%x                         .AND. &
               mapY >= layerBlocks(b)%pozList(ind)%y                         .AND. &
               mapX <= layerBlocks(b)%pozList(ind)%xw                        .AND. &
               mapY <= layerBlocks(b)%pozList(ind)%yh                        .AND. &
              (typ       == layerBlocks(b)%pozList(ind)%typFlag              .OR.  &
              (typ       == TYPE_COMMON_UNIT                                 .AND. & 
               layerBlocks(b)%pozList(ind)%typFlag /= TYPE_FLOOR             .AND. & 
               layerBlocks(b)%pozList(ind)%typFlag /= TYPE_FLOOR_DECORATION)).AND. &
              (layerBlocks(b)%pozList(ind)%dontCountMe .EQV. .FALSE.       )) then 
               selectedUnit => layerBlocks(b)%pozList(ind)
               return 
           end if 
        end do 
    
    end subroutine

    subroutine closeMapEditor()
        if (printRoutineNames) call writeOutDebug("closeMapEditor")

        call dropAllUnits()
        call eraseBuff()
    end subroutine

    subroutine setUnitChooserRollDown()
       integer(1)                                         :: num, rc
       integer                                            :: typeNum  
       if (printRoutineNames) call writeOutDebug("setUnitChooserRollDown")

       if (allocated(typeNamesTrans)) then
           deallocate(typeNamesTrans, stat = rc)  
           if (rc /= 0) call displayDebug("Failed to deallocate translated type names!")  
       end if

       select case(currentMap%typ) 
       case(MAP_WALKING)  
            typeNum   =  typeNumWalk
       case(MAP_FIGHTING)  
            typeNum   =  typeNumFight
       case(MAP_WATCHING)     
            typeNum   =  typeNumWatch
       end select 

       allocate(typeNamesTrans(typeNum), stat = rc)  
       if (rc /= 0) call displayDebug("Failed to allocate translated type names!")  

       select case(currentMap%typ) 
       case(MAP_WALKING)  
            typeNum   =  typeNumWalk

            do num = 1, typeNum, 1
               typeNamesTrans(num) = getWordInCurrentLang(typeNamesWalk(num))  
            end do 
       case(MAP_FIGHTING)  
            typeNum   =  typeNumFight

            do num = 1, typeNum, 1
               typeNamesTrans(num) = getWordInCurrentLang(typeNamesFight(num))  
            end do 
       case(MAP_WATCHING)     
            typeNum   =  typeNumWatch

            do num = 1, typeNum, 1
               typeNamesTrans(num) = getWordInCurrentLang(typeNamesWatch (num))  
            end do 

       end select 

       call wDialogPutMenu(IDF_UNITTYPES, typeNamesTrans, typeNum, 1)  

    end subroutine

    subroutine UnitChooser()
       TYPE(WIN_MESSAGE)       :: MESSAGE
       integer                 :: noWeather 

       if (printRoutineNames) call writeOutDebug("UnitChooser")

       canKill           = .FALSE.

       do
         if (WInfoDialog(CurrentDialog) == 0) exit
         call sleep(1)
       end do 
       
       selectMode            = NO_SELECT 
       nullify(selectedUnit) 
       selectedType          = 1

       call getUnitNames(floorList    , TYPE_FLOOR           , COLLECT_NORMAL   ) 
       call getUnitNames(decoList     , TYPE_FLOOR_DECORATION, COLLECT_NORMAL   ) 
       call getUnitNames(baseUnitList , TYPE_EMPTY           , COLLECT_LEFTOVERS)
 
       CALL WDialogLoad(IDD_ADD_UNIT)
       CALL WDialogTitle(getWordInCurrentLang("addUnit")) 

       CALL WDialogPutString(ID_FloorSelect    , getWordInCurrentLang("select")) 
       CALL WDialogPutString(ID_FloorExit      , getWordInCurrentLang("exit")) 
       CALL WDialogPutString(IDF_NO_WEATHER_BOX, getWordInCurrentLang("noWeather")) 

       call wDialogPutMenu(IDF_UNITBOX, floorList, size(floorList), 1)  
       call setUnitChooserRollDown() 

       do
          CALL WDialogSelect(IDD_ADD_UNIT)
          CALL WDialogShow(ITYPE=Modal)     
    
          if (WinfoDialog(CurrentDialog) == IDD_ADD_UNIT) then 
              SELECT CASE (WinfoDialog(ExitButton))  
                  CASE(ExitField) 
                     EXIT
                  CASE(ID_FloorSelect) 
                     placeActive   = .TRUE.

                     select case(selectedType)
                     case(SELECT_FLOOR)
                        placeTyp   = TYPE_FLOOR
                     case(SELECT_DECORATIONS)   
                        placeTyp   = TYPE_FLOOR_DECORATION
                     case default
                        placeTyp   = TYPE_COMMON_UNIT
                     end select

                     call WMessageEnable(MouseButDown, Disabled)
                     call WMessageEnable(MouseButUp,   Disabled)

                     call WDialogGetCheckBox(IDF_NO_WEATHER_BOX, noWeather)
                     if (noWeather == 1) then   
                         !weatherOld      = currentMap%defWeather  
                         call setWeather(WEATHER_DAY_NORM)
                         placeFilter = NO_FILTER
                     else
                         placeFilter = currentMap%defFilter
                     end if 

                     call WMenuSetState(ID_MAPEDITOR , ItemEnabled, 0)  
                     call WMenuSetState(ID_SoundInput, ItemEnabled, 0)  

                     call doThePlacer()

                     if (noWeather == 1) call setWeather(currentMap%defWeather)

                     call WMessageEnable(MouseButDown, ENABLED)
                     call WMessageEnable(MouseButUp,   ENABLED)
                     call WMenuSetState(ID_MAPEDITOR , ItemEnabled, 1)  
                     call WMenuSetState(ID_SoundInput, ItemEnabled, 1)  

                     placeActive       = .FALSE.
                  CASE(ID_FloorExit)
                     EXIT
                  END SELECT
              end if
       end do 

       canKill = .TRUE.
       
       select case(selectedType) 
       case(SELECT_FLOOR)
           selectMode = SELECT_FLOOR
       case(SELECT_DECORATIONS)   
           selectMode = SELECT_DECORATIONS
       case default 
           selectMode = SELECT_UNIT 
       end select

    end subroutine

    function clicked() result(r)
        logical :: r
        if (printRoutineNames) call writeOutDebug("clicked")

        r = (isAKeyPressed(BUTTON_ENTER)    .OR.&
             getInGameControl(PRESS_ATTACK) .OR.&
             isAKeyPressed(BUTTON_MOUSE_L))
    end function

    function cancelled() result(r)
        logical :: r       
        if (printRoutineNames) call writeOutDebug("cancelled")

        r = (isAKeyPressed(BUTTON_ESC) .OR. isAKeyPressed(BUTTON_MOUSE_R))
    end function

    function deleted() result(r)
        logical :: r       
        if (printRoutineNames) call writeOutDebug("deleted")

        r = (isAKeyPressed(BUTTON_DELETE))
    end function

    subroutine doThePlacer()
        integer                 :: lastX, lastY
        if (printRoutineNames) call writeOutDebug("doThePlacer")
   
        lastX = -1
        lastY = -1

        DO
            call WinSleep(10)
            call doThingsOnMapEditor()
            if (cancelled()) exit
            call putSpritesOnBuffer(.TRUE.)
            call placerDraw()
            call buffer2Real()
            call readinput()

            if (clicked() .AND. (lastX /= XonScreen .OR. lastY /= YonScreen) .AND. (allowed)) then

                select case(placeTyp) 
                case(TYPE_FLOOR) 
                   call deleteAllOnXY(XonScreen + getOffSetX(), &
                                      YonScreen + getOffSetY(), TYPE_FLOOR           , LAYER_PLAYGROUND)
    
                   !call deleteAllOnXY(XonScreen + getOffSetX(), &
                   !                   YonScreen + getOffSetY(), TYPE_FLOOR_DECORATION, LAYER_PLAYGROUND)
                   call setUnit(placeObj%name, XonScreen + getOffSetX(), & 
                                 YonScreen + getOffSetY(), LAYER_PLAYGROUND, placeObj%name, NORMAL_ADD) 

                case(TYPE_FLOOR_DECORATION) 

                    call deleteAllOnXY(XonScreen + getOffSetX(), &
                                       YonScreen + getOffSetY(), TYPE_FLOOR_DECORATION, LAYER_PLAYGROUND)
                    call setUnit(placeObj%name, XonScreen + getOffSetX(), & 
                                 YonScreen + getOffSetY(), LAYER_PLAYGROUND, placeObj%name, NORMAL_ADD) 

                case default 
                    call setUnit(getUnitName(), XonScreen + getOffSetX(), & 
                                 YonScreen + getOffSetY(), LAYER_PLAYGROUND, placeObj%name, NORMAL_ADD) 

                end select

                lastX = XonScreen 
                lastY = YonScreen 

            end if

        END DO

    end subroutine

    function getUnitName() result(unitName)
        character(NAME_MAX_LEN) :: unitName
        if (printRoutineNames) call writeOutDebug("getUnitName")

        unitName = placeObj%name
        !call displayDebug(unitName)
        !if (placeObj%triggerable) call displayDebug("Triggerable!")
        !if (placeObj%unique)      call displayDebug("Unique!")
        !call displayDebug("----------------")

        if (placeObj%triggerable .EQV. .FALSE.) return

        if (placeObj%unique .EQV. .FALSE.) then    
            call getNextName(unitName)
        else
            if (isNameOK(unitName, placeObj, "") .EQV. .FALSE.) call getNextName(unitName)
        end if

    end function

    subroutine getNextName(unitName)
        character(NAME_MAX_LEN), intent(inout) :: unitName
        integer(2)                             :: num
        character(NAME_MAX_LEN)                :: tempName
        if (printRoutineNames) call writeOutDebug("getNextName")

        do num = 1, 999, 1
           write(tempName, "(A, I3.3)") trim(unitName), num 

           if (isNameOK(tempName, placeObj, "")) then
               unitName = tempName
               exit 
           end if  
        end do

    end subroutine

    function isNameOK(unitName, objectD, currentName) result(r)
        character(*)            :: unitName, currentName
        logical                 :: r
        type(objectData)        :: objectD    
        integer(8)              :: ind
        if (printRoutineNames) call writeOutDebug("isNameOK")

        r = .FALSE.

        if (len_trim(unitName) < 5) return 

        if (currentName == unitName) then
            r = .TRUE.
            return
        end if 
       
        if (objectD%name         == unitName        .AND. &
           (objectD%unique      .EQV. .FALSE.)      .AND. &
           (objectD%triggerable .EQV. .TRUE. )    ) return

        do ind = 1, layerBlocks(LAYER_PLAYGROUND)%nextIndexP, 1
            
             if ((layerBlocks(LAYER_PLAYGROUND)%pozList(ind)%dontCountMe                                           .EQV. .TRUE. )  .OR. &
                 (layerBlocks(LAYER_PLAYGROUND)%spriteList(layerBlocks(LAYER_PLAYGROUND)%pozList(ind)%ind)%active  .EQV. .FALSE.)  .OR. & 
      (associated(layerBlocks(LAYER_PLAYGROUND)%spriteList(layerBlocks(LAYER_PLAYGROUND)%pozList(ind)%ind)%imageF) .EQV. .FALSE.)) cycle  
             
             if  (layerBlocks(LAYER_PLAYGROUND)%pozList(ind)%name == unitName) return

        end do   

        r = .TRUE.

    end function

    subroutine getUnitNameDialog(dialogNum) 
        TYPE(WIN_MESSAGE)                                  :: MESSAGE
        character(NAME_MAX_LEN)                            :: unitName, newName, prim, sec
        integer                                            :: dialogNum, num
        integer(1)                                         :: rc
        integer(4)                                         :: bigNum, radio, checkbox, primary, secondary, checkbox2
        type(Area)      , pointer                          :: areaP
        type(objectData), pointer                          :: objectP 
        type(NPC)       , pointer                          :: p

        if (printRoutineNames) call writeOutDebug("getUnitNameDialog")

        if (allocated(unitNameList)) then 
            deallocate(unitNameList, stat = rc)
            if (rc /= 0) call displayDebug("Failed to deallocate possible names for name rolldown!")
        end if

        canKill           = .FALSE.
        unitName = selectedUnit%name

        do
          if (WInfoDialog(CurrentDialog) == 0) exit
          call sleep(1)
        end do 

        CALL WDialogLoad(dialogNum)
        CALL WDialogTitle(getWordInCurrentLang("unitSettings")) 

        CALL WDialogPutString(IDF_UNIT_NAME, getWordInCurrentLang("unitName")) 
        CALL WDialogPutString(ID_UNITOK    , getWordInCurrentLang("ok")) 

        select case(dialogNum)
        case (IDD_UNIT_SETTINGS_P_SPAWNER)
              CALL WDialogPutString(ID_UnitName  , unitName) 
              call getUnitNames(playerList, TYPE_PLAYER_MAP, COLLECT_NORMAL) 
              call wDialogPutMenu(IDF_AUTOSPAWN            , playerList, size(playerList), 0)  
              CALL WDialogPutString(ID_UNITClear           , getWordInCurrentLang("clear")) 
              CALL WDialogPutString(IDF_AUTOSPAWN_LABEL    , getWordInCurrentLang("autoSpawn")) 

              if (autoSpawnerName == unitName) then  
                  do num = 1, size(playerList), 1
                     if (spawnPlayerName ==  playerList(num)) then
                         call WDialogPutOption(IDF_AUTOSPAWN, num)
                         exit   
                     end if   
                  end do    
              end if  
        case (IDD_UNIT_SETTINGS_AREA) 
             call getAreaNames(unitNameList) 

             if (allocated(unitNameList)) then 
                call wDialogPutMenu(ID_UnitNameRoll, unitNameList, size(unitNameList), 0)  

                do bigNum = 1, size(unitNameList), 1   
                   if (unitName == unitNameList(bigNum)) then 
                       call WDialogPutOption(ID_UnitNameRoll, bigNum) 
                   end if 
                end do
             end if
        case (IDD_UNIT_SETTINGS_NPC)
              CALL WDialogPutString(IDF_PRIMARY_ACTION_L, getWordInCurrentLang("primaryAction")) 
              CALL WDialogPutString(IDF_AFTER_FIRST_L   , getWordInCurrentLang("afterPrimaryAction")) 
              CALL WDialogPutString(IDF_AFTER_FIRST_1   , getWordInCurrentLang("playFirstAction"))
              CALL WDialogPutString(IDF_AFTER_FIRST_2   , getWordInCurrentLang("disable"))
              CALL WDialogPutString(IDF_AFTER_FIRST_3   , getWordInCurrentLang("playSecondaryAction")) 
              CALL WDialogPutString(ID_UNITClear        , getWordInCurrentLang("clear")) 
              CALL WDialogPutString(ID_Reset            , getWordInCurrentLang("reset")) 

              CALL WDialogPutString(ID_UnitName  , unitName) 
              CALL getNPCbyName(p, unitName, .FALSE.)  

              call getAllActionNames(actionList)  

              if (allocated(actionList)) then
                  call wDialogPutMenu(IDF_PRIMARY_ACTION  , actionList, size(actionList), 0)  
                  call wDialogPutMenu(IDF_SECONDARY_ACTION, actionList, size(actionList), 0)  
              end if  
              call resetNPC(p)       

        case default
              CALL WDialogPutString(ID_UnitName  , unitName) 
        end select     

        do
          CALL WDialogSelect(dialogNum)
          CALL WDialogShow(ITYPE=Modal)     

          if (isItaUnitSettingsDialog()) then 
              SELECT CASE (WinfoDialog(ExitButton))  
                  CASE(ExitField) 
                     if (dialogNum == IDD_UNIT_SETTINGS_AREA) then   
                         EXIT
                     end if

                     CALL WDialogGetString(ID_UnitName, unitName)
                     if (isNameOK(unitName, selectedUnit%objectD, selectedUnit%name)) EXIT
                  CASE(ID_UnitOK)
                     EXIT
                  CASE(ID_UnitClear)
                     select case(dialogNum)
                     case (IDD_UNIT_SETTINGS_P_SPAWNER) 
                          call WDialogPutOption(IDF_AUTOSPAWN, 0) 
                     case (IDD_UNIT_SETTINGS_AREA) 

                     case(IDD_UNIT_SETTINGS_NPC)
                          call hardResetNPC()       
                     end select 
                  CASE(ID_RESET)   
                     select case(dialogNum)
                     case(IDD_UNIT_SETTINGS_NPC)
                          call resetNPC(p)       
                     end select 
                  END SELECT
              end if
        end do   

        select case(dialogNum)
        case (IDD_UNIT_SETTINGS_P_SPAWNER) 
              CALL WDialogGetString(ID_UnitName, unitName)
              selectedUnit%name = unitName 

              call WDialogGetMenu(IDF_AUTOSPAWN, num)
              if (num > 0) then
                  autoSpawnerName = unitName  
                  spawnPlayerName = playerList(num)
              else  
                  if (autoSpawnerName == unitName) then
                      autoSpawnerName = ""  
                      spawnPlayerName = ""                      
                  end if    
              end if  
        case (IDD_UNIT_SETTINGS_AREA) 
              call WDialogGetMenu(ID_UnitNameRoll, bigNum)

              if (selectedUnit%name /= unitNameList(bigNum)) then  
                  nullify(areaP)  
                  nullify(objectP)  

                  call getAreaByName(unitNameList(bigNum), areaP)
                  call getGameObjByName(objectP, "Area")
                  if ((associated(areaP)) .AND. (associated(objectP))) then
                      call selectedUnit%changeSprite(objectP%getSprite(sixColors(areaList(bigNum)%color)))  
                  end if   

              end if

              selectedUnit%name = unitNameList(bigNum)  

        case (IDD_UNIT_SETTINGS_NPC)
              CALL WDialogGetString(ID_UnitName, unitName)
              selectedUnit%name = unitName 
            
              if (associated(p)) then  
                  if (unitName /= p%name) then
                      newName  = unitName
                      unitName = p%name
                  else
                      newName  = ""   
                  end if    
              else
                  newName  = ""   
              end if  
              call WDialogGetRadioButton(IDF_AFTER_FIRST_1   , radio    )
              call WDialogGetCheckBox(   IDF_Flashing        , checkBox )
              call WDialogGetCheckBox(   IDF_Looking         , checkBox2)
              call WDialogGetMenu(       IDF_PRIMARY_ACTION  , primary  )
              call WDialogGetMenu(       IDF_SECONDARY_ACTION, secondary)

              if (primary > 0) then
                  prim = actionList(primary)
              else
                  prim = ""
              end if

              if (secondary> 0) then
                  sec = actionList(secondary)
              else
                  sec = ""
              end if          

              call addOrUpdateNPCList(unitName, radio, checkBox, prim, sec, newName, checkBox2)                

        case default
              CALL WDialogGetString(ID_UnitName, unitName)
              selectedUnit%name = unitName 
        end select 
    
        canKill = .TRUE.

    end subroutine

    subroutine hardResetNPC()
        call WDialogPutOption(     IDF_PRIMARY_ACTION  , 0)
        call WDialogPutOption(     IDF_SECONDARY_ACTION, 0)
        call WDialogPutRadioButton(IDF_AFTER_FIRST_1)
        call WDialogPutCheckBox(   IDF_Flashing, DISABLED)
        call WDialogPutCheckBox(   IDF_Looking , DISABLED)
    end subroutine

    subroutine resetNPC(p)
        type(NPC), pointer  :: p

        if (associated(p) .EQV. .FALSE.) then
            call hardResetNPC()
        else
            call putOnRollDown(IDF_PRIMARY_ACTION  , actionList, p%primaryAction) 
            call putOnRollDown(IDF_SECONDARY_ACTION, actionList, p%secondaryAction) 

            if (p%flashing) then
                call WDialogPutCheckBox(IDF_Flashing, ENABLED)
            else
                call WDialogPutCheckBox(IDF_Flashing, DISABLED)
            end if

            if (p%looking) then
                if (NPC_TYPE /= TYPE_NPC_2) call WDialogPutCheckBox(IDF_LOOKING, ENABLED)
            else
                call WDialogPutCheckBox(IDF_LOOKING, DISABLED)
            end if

            call WDialogPutRadioButton(IDF_AFTER_FIRST_1 - 1 + p%mode)
        end if

        call setNPCFields()

    end subroutine

    subroutine setNPCFields()
        integer          :: option, primary, newState

        call WDialogGetMenu(IDF_PRIMARY_ACTION, primary)

        if (primary == NOTHING_SELECTED) then
            call WDialogPutOption( IDF_SECONDARY_ACTION, 0) 
            call WDialogFieldState(IDF_SECONDARY_ACTION, DISABLED)
            call WDialogPutCheckBox(IDF_Flashing, DISABLED)
            call WDialogPutCheckBox(IDF_Looking , DISABLED)
            newState = DISABLED    
        else
            call WDialogGetRadioButton(IDF_AFTER_FIRST_1, option)
            newState = ENABLED

            if (option == NPC_AFTER_SECONDARY) then
                call WDialogFieldState(IDF_SECONDARY_ACTION, ENABLED)
            else
                call WDialogFieldState(IDF_SECONDARY_ACTION, DISABLED)
                call WDialogPutOption(IDF_SECONDARY_ACTION, 0)
            end if

        end if

        call WDialogFieldState(IDF_AFTER_FIRST_1, newState)
        call WDialogFieldState(IDF_AFTER_FIRST_2, newState)
        call WDialogFieldState(IDF_AFTER_FIRST_3, newState)
        call WDialogFieldState(IDF_FLASHING     , newState)
        if (NPC_TYPE == TYPE_NPC_1) then
            call WDialogFieldState(IDF_LOOKING, newState)
        else
            call WDialogPutCheckBox(IDF_LOOKING, DISABLED)
            call WDialogFieldState(IDF_LOOKING, DISABLED)
        end if
            end subroutine

    subroutine putOnRollDown(rollDown, list, c)
        character(*)                                       :: c
        character(NAME_MAX_LEN), dimension(:), allocatable :: list
        integer                                            :: rollDown
        integer(4)                                         :: num
   
        if (allocated(list) .AND. c /= "") then
            do num = 1, size(list)
                if (list(num) == c) then
                    call WDialogPutOption(rollDown, num)
                    return
                end if
            end do
        end if
    
        call WDialogPutOption(rollDown, 0)

    end subroutine

    function isItaUnitSettingsDialog() result(r)
        logical :: r
        if (printRoutineNames) call writeOutDebug("isItaUnitSettingsDialog")

        r = (WinfoDialog(CurrentDialog) == IDD_UNIT_SETTINGS_NAME_ONLY          .OR. & 
             WinfoDialog(CurrentDialog) == IDD_UNIT_SETTINGS_AREA               .OR. &      
             WinfoDialog(CurrentDialog) == IDD_UNIT_SETTINGS_NPC                .OR. &                 
             WinfoDialog(CurrentDialog) == IDD_UNIT_SETTINGS_P_SPAWNER )
   
    end function    

    subroutine getUnitNameDialogLoop()
        character(NAME_MAX_LEN) :: unitName
        integer(1)              :: rc

        if (printRoutineNames) call writeOutDebug("getUnitNameDialogLoop")

        if (canKill .EQV. .TRUE.) then 
            if (WinfoDialog(CurrentDialog) == IDD_UNIT_SETTINGS_AREA) then
                if (allocated(unitNameList)) then 
                    deallocate(unitNameList, stat = rc)
                    if (rc /= 0) call displayDebug("Failed to deallocate possible names for name rolldown!")
                end if
            end if

            CALL WDialogUnLoad()
            canKill = .FALSE.
        else
            if (WinfoDialog(CurrentDialog) == IDD_UNIT_SETTINGS_AREA) then
               call WDialogFieldState(ID_UnitOK, ENABLED)  
               return 
            end if
    
            if (isItaUnitSettingsDialog()) then 
                CALL WDialogGetString(ID_UnitName, unitName)

                if (canKill .EQV. .FALSE. .AND. (associated(selectedUnit))) then
                    if (isNameOK(unitName, selectedUnit%objectD,  selectedUnit%name)) then
                        call WDialogFieldState(ID_UnitOK, ENABLED)  
                    else
                        call WDialogFieldState(ID_UnitOK, DISABLED)  
                    end if
                end if

                select case(WinfoDialog(CurrentDialog))
                case(IDD_UNIT_SETTINGS_NPC)
                     if (NPC_TYPE /= TYPE_NPC_1) call WDialogPutCheckBox(IDF_Looking, DISABLED)
                     call setNPCFields()
                end select
            end if

        end if 
 
    end subroutine

    subroutine deleteAllOnXY(x, y, typ, b)
        integer(4)          :: x, y
        integer(8)          :: ind
        integer(1)          :: b, typ
        if (printRoutineNames) call writeOutDebug("deleteAllOnXY")

        do ind = 1, layerBlocks(b)%nextIndexP, 1 
           if (layerBlocks(b)%pozList(ind)%x == x .AND.layerBlocks(b)%pozList(ind)%y == y .AND. &
              (layerBlocks(b)%pozList(ind)%typFlag == typ .OR. typ == TYPE_EMPTY)         .AND. &
              (layerBlocks(b)%pozList(ind)%dontCountMe .EQV. .FALSE.)) then 
               call layerBlocks(b)%pozList(ind)%killMe(.TRUE.)  
               exit 
           end if  
        end do 
   
    end subroutine    

    subroutine setRxRy(rx, ry, peek)
        USE IFWIN

        type(T_POINT)       :: mousePos
        integer(BOOL)       :: rc
        integer(HANDLE)     :: hWnd
        TYPE(WIN_MESSAGE)   :: MESSAGE
        logical             :: peek

        integer             :: X , Y, iType
        real, intent(out)   :: rX, rY
        if (printRoutineNames) call writeOutDebug("setRxRy")

        rX = -1.0
        rY = -1.0

        rc = GetCursorPos(mousePos)
        
        if (rc /= 0) then
            hWnd = GetActiveWindow()
            rc = ScreenToClient(hWnd, mousePos)
            if (peek) call WMessagePeek(itype, message)

            if (rc /= 0) then
                X  = mousePos%x        
                Y  = mousePos%y 

                call IGrUnitsFromPixels(X, Y, rX, rY)   
                rY = 1.0 - rY  
            end if
        end if


    end subroutine

    subroutine setXYOnScreen(rX, rY, divider)
        real                :: rX, rY
        integer             :: X , Y
        integer(2)          :: divider
        if (printRoutineNames) call writeOutDebug("setXYOnScreen")

        X = min(wOfScreenBuffer - 1, int(   rX  * wOfScreenBuffer))
        Y = min(hOfScreenBuffer, int((1.0 - rY) * hOfScreenBuffer))

        if (divider > 1) then
            XOnScreen = X + getOffsetX()
            YOnScreen = Y + getOffsetY()
        
            XOnScreen = XOnScreen - modulo(XOnScreen, int(divider))
            YOnScreen = YOnScreen - modulo(YOnScreen, int(divider))
        
            XOnScreen = XOnScreen - getOffsetX()
            YOnScreen = YOnScreen - getOffsetY()
        else
            XOnScreen = X
            YOnScreen = Y
        end if
    end subroutine

    subroutine placerDraw()
        real                :: rX, rY
        integer(2)          :: color
        integer(1)          :: filter 
        if (printRoutineNames) call writeOutDebug("placerDraw")

        call setRxRy(rX, rY, .TRUE.)

        if (rx >= 0.0 .AND. rx <= 1.0 .AND. rY >= 0.0 .AND. rY <= 1.0) then
   
           select case(placeTyp) 
           case(TYPE_FLOOR) 
               call setXYOnScreen(rX, rY, DIV_FLOOR) 
  
           case(TYPE_FLOOR_DECORATION) 
               call setXYOnScreen(rX, rY, DIV_FLOOR) 

           case(TYPE_COMMON_UNIT) 
               call setXYOnScreen(rX, rY, DIV_UNIT) 
    
           end select

           if (checkForPossibleOverlaps(LAYER_PLAYGROUND   , &
                                        XOnScreen + getOffsetX(), &
                                        YOnScreen + getOffsetY(), &
                                        placeImg%img%width, placeImg%img%height, &
                                        placeTyp, getFly(placeObj), placeImg)) then
               color   = COLOR_RED
               filter  = FILTER_RED2
               allowed = .FALSE. 
           else 
               color  = COLOR_GREEN
               filter = placeFilter
               allowed = .TRUE. 
           end if 

           call drawSpriteWithRectagle(XOnScreen, YOnScreen , &
                                                   color, 1, placeImg, filter )  

        end if
  
    end subroutine

    function getFly(obj) result(r)   
        type(objectData)                    :: obj
        integer(2)                          :: r
        integer(2), dimension(3), parameter :: cList = (/ FLY_INIT_GROUND,   &
                                                          FLY_INIT_HOVERING, & 
                                                          FLY_INIT_FYLING    /) 
        if (printRoutineNames) call writeOutDebug("getFly")
        r = cList(obj%flyType) 

    end function 

    subroutine drawSpriteWithRectagle(x, y, c, s, img, f)
        type(imageFile) , pointer :: img
        integer(4)                :: x, y
        integer(2)                :: c
        integer(1)                :: s, f
        if (printRoutineNames) call writeOutDebug("drawSpriteWithRectagle")

        call timerCT()
        if (getFly(placeObj) == 0) then
            call img%addToScreenBuffer(1, LAYER_FOREGROUND, x, y, f) 
        else
            call img%addToScreenBuffer(1, LAYER_FOREGROUND, x, y, FILTER_SHADOW) 
            call img%addToScreenBuffer(1, LAYER_FOREGROUND, x, y - getFly(placeObj), f) 
        end if

      ! x, y, w, h, c, b, fill, s   
        call drawRectangle(x - s, y - s, img%img%width + (s*2), img%img%height + (s*2), changeRGB(c, &
                           flashing(lastNum / waitMulti ), flashing(lastNum / waitMulti ), flashing(lastNum / waitMulti )), &
                           LAYER_FOREGROUND, .FALSE., s)

    end subroutine

    subroutine UnitAdderCheck()
        integer(4)                :: selectedUnit, status
        character(NAME_MAX_LEN)   :: selectedUnitName, spriteName
        type(objectData), pointer :: obj         
        type(imageFile) , pointer :: img
        integer(4)                :: selectedTypeTemp 
        if (printRoutineNames) call writeOutDebug("UnitAdderCheck")

        if (canKill .EQV. .TRUE.) then 
            CALL WDialogUnLoad()
            canKill = .FALSE.
        else
           ADDERLOOP = .FALSE. 

           if (WinfoDialog(CurrentDialog) == IDD_ADD_UNIT .AND. (placeActive .EQV. .FALSE.)) then
               if (mouseOverSelect()) then 
                   call putSpritesOnBuffer(.TRUE.) 
                   call drawSpriteWithRectagle(9, 9, COLOR_GREEN, 1, placeImg, NO_FILTER)
                   call buffer2Real()
               else 
                   ADDERLOOP = .TRUE. 
    
                   call WDialogGetMenu(IDF_UNITTYPES, selectedTypeTemp) 
    
                   if (selectedTypeTemp /= selectedType) then
                       selectedType = selectedTypeTemp 
    
                       select case(selectedType)
                       case(SELECT_FLOOR)   
                          call wDialogPutMenu(IDF_UNITBOX, floorList, size(floorList), 1)  
                          selectMode = SELECT_FLOOR  
                 
                       case(SELECT_DECORATIONS)   
                          call wDialogPutMenu(IDF_UNITBOX, decoList, size(decoList), 1)  
                          selectMode = SELECT_DECORATIONS
    
                       case(SELECT_COMMON_UNIT)   
                          call wDialogPutMenu(IDF_UNITBOX, baseUnitList, size(baseUnitList), 1)  
                          selectMode = SELECT_UNIT
    
                       end select 
                   end if 
    
                   call putSpritesOnBuffer(.TRUE.) 
    
                   call WDialogGetMenu(IDF_UNITBOX, selectedUnit) 
    
                   select case(selectedType)
                   case(SELECT_FLOOR)   
                        selectedUnitName = floorList(selectedUnit)
                   case(SELECT_DECORATIONS)   
                        selectedUnitName = decoList(selectedUnit)
                   case(SELECT_COMMON_UNIT)   
                        selectedUnitName = baseUnitList(selectedUnit)
                   end select 
    
                   if (placeActive) then
                      ADDERLOOP = .FALSE. 
                      return 
                   end if
         
                   if (layerBlocks(LAYER_BACKGROUND)%pozList(1)%name == selectedUnitName .OR. &
                      (selectedUnitName == "Area" .AND. (areaListEmpty()))                    &                     
                       ) then
                       call WDialogFieldState(ID_FloorSelect, DISABLED) 
                   else
                       call WDialogFieldState(ID_FloorSelect, ENABLED) 
    
                       call getGameObjByName(obj, selectedUnitName) 
                       spriteName =  obj%getEditorSprite(.TRUE., FIX_SPRITE) 
                       call getImageFileByName(img, spriteName) 
    
                       placeImg     => img 
                       placeObjName =  selectedUnitName
                       placeObj     => obj
    
                       call drawSpriteWithRectagle(9, 9, COLOR_GREEN, 1, img, NO_FILTER)
        
                   end if  
                   if (placeActive) then
                      ADDERLOOP = .FALSE. 
                      return 
                   end if
      
                   call buffer2Real()
    
                end if
                ADDERLOOP = .FALSE. 
            end if
        end if
    end subroutine

    logical function mouseOverSelect()
        use ifwin
        implicit none
    
        integer(HANDLE) :: dialogHandle, buttonHandle
        type(T_RECT)    :: rect
        type(T_POINT)   :: mouse
        logical(4)      :: rc

        if (printRoutineNames) call writeOutDebug("mouseOverSelect")
   
        mouseOverSelect = .FALSE.
    
        dialogHandle = GetForegroundWindow()
        if (dialogHandle == 0) return
    
        buttonHandle = GetDlgItem(dialogHandle, ID_FloorSelect)
        if (buttonHandle == 0) return
    
        rc = GetWindowRect(buttonHandle, rect)
        if (.not. rc) return
    
        rc = GetCursorPos(mouse)
        if (.not. rc) return
    
        mouseOverSelect = mouse%x >= rect%left  .AND. &
                          mouse%x <  rect%right .AND. &
                          mouse%y >= rect%top   .AND. &
                          mouse%y <  rect%bottom
    
    end function

    subroutine setSelection(s)
        integer(1)              :: s
        if (printRoutineNames) call writeOutDebug("setSelection")

        selectMode = s

    end subroutine

    subroutine saveMap()
        integer(1)                            :: rc, temp
        character(MAX_PATH_LEN)               :: fname
        integer(2), dimension(:), allocatable :: fullD
        integer(8)                            :: siz, ind, ind2, numOfUnits, sizT, sizA
        integer                               :: areaCount, npcCount                                   
        if (printRoutineNames) call writeOutDebug("saveMap")

        fname = FileDialog("map\", .TRUE., "xxm ")  

        if (fname == "") return

      !-----------------  
      ! File Format:
      !----------------- 
      ! ## HEADER ##
      ! 4 bytes: 'MAP '
      ! 1 BYTE : Name Len
      ! X BYTES: Name

      siz = 4 + 1 + len_trim(currentMap%name)
      ! 4 BYTE : Width
      ! 4 BYTE : Height  
      ! 1 BYTE : Map Type

      siz = siz + 4 + 4 + 1  
      ! 1 BYTE : Basic Floor Name Len
      ! X BYTES: Basic Floor Name  
      ! 1 BYTE : Weather
      ! 1 BYTE : Default Music Name Len
      ! X BYTES: Default Music Name 

      siz = siz + 1 + len_trim(defaultFloor) + 1 + 1 + len_trim(currentMap%defaultMusic) 

      ! 4 BYTES: Number of Units

      siz = siz + 4
      numOfUnits = 0
                                   
      do ind = 1, layerBlocks(LAYER_PLAYGROUND)%nextIndexP, 1
        
         if ((layerBlocks(LAYER_PLAYGROUND)%pozList(ind)%dontCountMe                                           .EQV. .TRUE. )  .OR. &
             (layerBlocks(LAYER_PLAYGROUND)%spriteList(layerBlocks(LAYER_PLAYGROUND)%pozList(ind)%ind)%active  .EQV. .FALSE.)  .OR. & 
  (associated(layerBlocks(LAYER_PLAYGROUND)%spriteList(layerBlocks(LAYER_PLAYGROUND)%pozList(ind)%ind)%imageF) .EQV. .FALSE.)) cycle  
  
              numOfUnits = numOfUnits + 1  

      ! 1 BYTE:  Unit Name Len  
      ! X BYTES: Unit Name 
      ! 1 BYTE:  Obj  Name Len  
      ! X BYTES: Obj  Name 
      ! 4 BYTES. X
      ! 4 BYTES. Y
               
              siz = siz + 1 + len_trim(layerBlocks(LAYER_PLAYGROUND)%pozList(ind)%name) &
                        + 1 + len_trim(layerBlocks(LAYER_PLAYGROUND)%pozList(ind)%objectD%name) &
                        + 4 + 4

      end do  

      ! 1 BYTE:  autoSpawnerName Len  
      ! X BYTES: autoSpawnerName 
      ! 1 BYTE:  spawnPlayerName Len  
      ! X BYTES: spawnPlayerName 
        
      siz = siz + 1 + len_trim(autoSpawnerName) + 1 + len_trim(spawnPlayerName)  
         
      !  
      !  8 BYTES: TriggerText Len
      !  X BYTES: TriggerText
      !  8 BYTES:  ActionText Len
      !  X BYTES:  ACtionText      
      !  

      if (allocated(triggerText)) then
          sizT = len_trim(triggerText)
      else  
          sizT = 0
      end if

      if (allocated(actionText)) then
          sizA = len_trim(actionText)
      else  
          sizA = 0
      end if       

      siz = siz + 8 + sizT + 8 + sizA
          
      !
      ! 4 BYTES: Size of AreaList
      ! For every item:     
      ! -- 1 BYTE : Size of Area Name
      ! -- X BYTES: Name of Area
      ! -- 1 BYTE : Size of Action Name
      ! -- X BYTES: Name of Action (if it is present)
      ! -- 2 BYTES: cooldown
      ! -- 1 BYTE : color / delete
      !

      siz = siz + 4
      areaCount = 0

      if (allocated(areaList)) then
          do ind = 1, size(areaList), 1
             if (areaList(ind)%name == "") cycle
             areaCount = areaCount + 1
             siz = siz + 1 + len_trim(areaList(ind)%name) + 1 + len_trim(areaList(ind)%action) + 2 + 1 
          end do    
      end if    

      !  
      ! 4 bytes: Number of NPCs 
      ! For every item  
      ! -- 1 BYTE : Size of NPC Name
      ! -- X BYTES: Name of NPC
      ! -- 1 BYTE : Size of First  Action
      ! -- X BYTES: Name of First  Action   
      ! -- 1 BYTE : Size of Second Action
      ! -- X BYTES: Name of Second Action 
      ! -- 1 BYTE : Mode
      ! -- 1 BYTE : Flags  
      !  

      siz = siz + 4
      npcCount = 0

      if (allocated(npcList)) then
          do ind = 1, size(npcList), 1  
             siz      = siz + 5 + len_trim(npcList(ind)%name           ) + &
                                  len_trim(npcList(ind)%primaryAction  ) + &
                                  len_trim(npcList(ind)%secondaryAction)    
             npcCount = npcCount + 1

          end do  
      end if                                      

      allocate(fullD(siz), stat = rc)  
      if (rc /= 0) call displayDebug("Failed to allocate bytes for saving the Map!")  

      fullD = 0
      call writeChars2Bin(fullD, MAP_FILE_TYPE, 1, 4)

      ind = 5  
      call putName(fullD, ind, trim(currentMap%name))
 
      call WriteInt4ToData(fullD, ind, currentMap%width )  
      call WriteInt4ToData(fullD, ind, currentMap%height)  
  
      fullD(ind)    = currentMap%typ 
      ind = ind + 1       

      call putName(fullD, ind, trim(defaultFloor))

      fullD(ind)    = currentMap%defWeather
      ind = ind + 1  

      call putName(fullD, ind, trim(currentMap%defaultMusic))

      call WriteInt4ToData(fullD, ind, numOfUnits)  

      do ind2 = 1, layerBlocks(LAYER_PLAYGROUND)%nextIndexP, 1
        
         if ((layerBlocks(LAYER_PLAYGROUND)%pozList(ind2)%dontCountMe                                           .EQV. .TRUE. )  .OR. &
             (layerBlocks(LAYER_PLAYGROUND)%spriteList(layerBlocks(LAYER_PLAYGROUND)%pozList(ind2)%ind)%active  .EQV. .FALSE.)  .OR. & 
  (associated(layerBlocks(LAYER_PLAYGROUND)%spriteList(layerBlocks(LAYER_PLAYGROUND)%pozList(ind2)%ind)%imageF) .EQV. .FALSE.)) cycle  
  
         call putName(fullD, ind, trim(layerBlocks(LAYER_PLAYGROUND)%pozList(ind2)%name))
         call putName(fullD, ind, trim(layerBlocks(LAYER_PLAYGROUND)%pozList(ind2)%objectD%name))

         call WriteInt4ToData(fullD, ind, layerBlocks(LAYER_PLAYGROUND)%pozList(ind2)%x)  
         call WriteInt4ToData(fullD, ind, layerBlocks(LAYER_PLAYGROUND)%pozList(ind2)%y)  

      end do  

      call putName(fullD, ind, trim(autoSpawnerName))
      call putName(fullD, ind, trim(spawnPlayerName))

      call WriteInt8ToData(fullD, ind, sizT)  

      if (allocated(triggerText) .AND. sizT > 0) then  
          call writeChars2Bin(fullD, triggerText, ind, sizT)
          ind = ind + sizT  
      end if  

      call WriteInt8ToData(fullD, ind, sizA)  

      if (allocated(actionText)  .AND. sizA > 0) then  
          call writeChars2Bin(fullD, actionText, ind, sizA)
          ind = ind + sizA    
      end if   

      call WriteInt4ToData(fullD, ind, areaCount)  
 
      if (allocated(areaList)) then   
          do ind2 = 1, size(areaList), 1
             if (areaList(ind2)%name == "") cycle
             call putName(fullD, ind, trim(areaList(ind2)%name))
             call putName(fullD, ind, trim(areaList(ind2)%action))
    
             if (areaList(ind2)%delete) then
                call WriteInt2ToData(fullD, ind, -32768)         
             else
                call WriteInt2ToData(fullD, ind, areaList(ind2)%coolDown)         
             end if
       
             fullD(ind) = areaList(ind2)%color 
             ind = ind + 1
    
          end do    
      end if
  
      call WriteInt4ToData(fullD, ind, npcCount)  

      do ind2 = 1, npcCount, 1  
         call putName(fullD, ind, trim(npcList(ind2)%name           ))
         call putName(fullD, ind, trim(npcList(ind2)%primaryAction  ))
         call putName(fullD, ind, trim(npcList(ind2)%secondaryAction))

         fullD(ind) = npcList(ind2)%mode  
         ind        = ind + 1   

         fullD(ind) = merge(1, 0, npcList(ind2)%flashing) 
         if (npcList(ind2)%looking) fullD(ind) = fullD(ind) + 2 
         ind        = ind + 1   

      end do  

      call writeBin2File(fname, fullD, .TRUE., .TRUE.)

    end subroutine

    subroutine resetMapSettings()
        integer(1)         :: rc
        if (printRoutineNames) call writeOutDebug("resetMapSettings")

        lockCameraToPlayer = .FALSE.
        cameraFollowUnit      = 0
        cameraDestX           = 0
        cameraDestY           = 0
        playerOnMapName       = ""
        autoSpawnerName       = ""
        spawnPlayerName       = ""
        waitingExternalAction = ""
        waiting               = .FALSE.

        nullify(playerOnMap)

        if (allocated(playerSteps)) then
            deallocate(playerSteps, stat = rc)
            if (rc /= 0) call displayDebug("Failed to deallocate playerSteps!")

            deallocate(followers, stat = rc)
            if (rc /= 0) call displayDebug("Failed to deallocate followers!")

        end if 

        if (allocated(npcList)) then
            deallocate(npcList, stat = rc)
            if (rc /= 0) call displayDebug("Failed to deallocate NPC List!")
        end if

        call removeTriggersAndActions()

    end subroutine 

    subroutine addOrUpdateNPCList(name, mode, flash, primary, secondary, newName, look)
        character(*)                         :: name, primary, secondary, newName
        integer                              :: mode, flash, look
        type(NPC), pointer                   :: p
        integer                              :: rc
        type(NPC), dimension(:), allocatable :: tempList
        if (printRoutineNames) call writeOutDebug("addOrUpdateNPCList")

        call getNPCbyName(p, name, .FALSE.)
    
        if (.not. associated(p)) then
    
            if (.not. allocated(npcList)) then
                allocate(npcList(1), stat = rc)
            else
                allocate(tempList(size(npcList) + 1), stat = rc)
    
                if (rc == 0) then
                    tempList(1:size(npcList)) = npcList
                    call move_alloc(tempList, npcList)
                end if
            end if
    
            if (rc /= 0) then
                call displayDebug("Failed to allocate NPC List!")
                return
            end if
    
            p => npcList(size(npcList))
    
        end if
        if (newName == "") then
            p%name      = name
        else
            p%name      = newName
        end if

        p%flashing      = (flash /= 0)
        p%looking       = (look  /= 0)
        p%mode          = mode
        p%primaryAction = primary
        p%first         = .TRUE.
    
        if (mode == NPC_AFTER_SECONDARY) then
            p%secondaryAction = secondary
        else
            p%secondaryAction = ""
        end if
    
    end subroutine

    function getActionForNPC(name) result(r)
        character(*)                :: name
        character(NAME_MAX_LEN)     :: r
        type(NPC), pointer          :: p

        if (printRoutineNames) call writeOutDebug("getActionForNPC")

        r = ""
        call getNPCbyName(p, name, .TRUE.)

        if (associated(p) .EQV. .FALSE.) return

        if (p%first) then
            r = p%primaryAction
        else
            select case(p%mode)
            case(NPC_AFTER_FIRST)
                r = p%primaryAction
            case(NPC_AFTER_DISABLE)
                r = ""
            case(NPC_AFTER_SECONDARY)
                r = p%secondaryAction
            end select

        end if

    end function

    subroutine deleteNPCFromList(name)
        character(*)                         :: name
        integer(8)                           :: ind, n
        type(NPC), dimension(:), allocatable :: tempList
        integer                              :: rc
        if (printRoutineNames) call writeOutDebug("deleteNPCFromList")
    
        if (.not. allocated(npcList)) return
    
        n = size(npcList)
        if (n == 1) then
            deallocate(npcList, stat = rc)
            if (rc /= 0) then
                call displayDebug("Failed to deallocate NPC List!")
                return
            end if  
            return
        end if          

        do ind = 1, n
    
            if (npcList(ind)%name /= name) cycle
    
            allocate(tempList(n - 1), stat = rc)
    
            if (rc /= 0) then
                call displayDebug("Failed to allocate temp NPC List!")
                return
            end if
    
            tempList(1:ind-1) = npcList(1:ind-1)
            tempList(ind:n-1) = npcList(ind+1:n)
    
            call move_alloc(tempList, npcList)
    
            return
    
        end do
    
    end subroutine

    subroutine getNPCbyName(p, name, must)
        character(*)        :: name
        integer(8)          :: ind        
        type(NPC), pointer  :: p
        logical             :: must

        if (printRoutineNames) call writeOutDebug("getNPCbyName")

        nullify(p)

        if (allocated(npcList) .EQV. .FALSE.) return

        do ind = 1, size(npcList), 1
           if (npcList(ind)%name == name) then 
               p => npcList(ind)
               return 
           end if  
        end do

        if (must) call displayDebug("Couldn't find NPC " // trim(name) // " for Add/Update!!")

    end subroutine


    subroutine addToFollowers(n)
        character(*), intent(in) :: n
        character(NAME_MAX_LEN), allocatable :: tempFollowers(:)
        integer(4), allocatable :: tempSteps(:, :)
        type(SpritePoz), pointer :: p
        integer :: rc, num, insertNum, followerCount
        integer :: oldRows, requiredRows, stepRow
        if (printRoutineNames) call writeOutDebug("addToFollowers")
    
        followerCount = 0
        if (allocated(followers)) followerCount = size(followers)
    
        ! Reuse an empty slot, or prepare a larger follower list.
        insertNum = followerCount + 1
        do num = 1, followerCount
            if (followers(num) == "") then
                insertNum = num
                exit
            end if
        end do
    
        if (insertNum > followerCount) then
            allocate(tempFollowers(insertNum), stat=rc)
            if (rc /= 0) then
                call displayDebug("Failed to allocate followers!")
                return
            end if
    
            if (followerCount > 0) then
                tempFollowers(1:followerCount) = followers
            end if
        end if
    
        ! Count history rows along the first dimension.
        oldRows = 0
        if (allocated(playerSteps)) oldRows = size(playerSteps, 1)
        requiredRows = max(followerCount, insertNum) * FOLLOWER_STEP
    
        if (requiredRows > oldRows) then
            allocate(tempSteps(requiredRows, 2), stat=rc)
            if (rc /= 0) then
                call displayDebug("Failed to allocate playerSteps!")
                return
            end if
    
            if (oldRows > 0) then
                tempSteps(1:oldRows, :) = playerSteps
            end if
            tempSteps(oldRows + 1:requiredRows, :) = -1
            call move_alloc(tempSteps, playerSteps)
        end if
    
        if (allocated(tempFollowers)) call move_alloc(tempFollowers, followers)
        followers(insertNum) = n
    
        ! A unit already on the map can start following from its current position.
        nullify(p)
        call setPointerByName(LAYER_PLAYGROUND, n, p, .FALSE.)
        if (associated(p)) return
    
        stepRow = insertNum * FOLLOWER_STEP
        if (playerSteps(stepRow, 1) > -1) then
            call setUnit(n, playerSteps(stepRow, 1), &
                            playerSteps(stepRow, 2), LAYER_PLAYGROUND, "", NORMAL_ADD)
            return
        end if
    
        ! If its own history slot is empty, try the other slots in order.
        do num = 1, size(followers)
            stepRow = num * FOLLOWER_STEP
            if (playerSteps(stepRow, 1) > -1) then
                call setUnit(n, playerSteps(stepRow, 1), &
                                playerSteps(stepRow, 2), LAYER_PLAYGROUND, "", NORMAL_ADD)
                return
            end if
        end do
    
        call addPointerByName(playerOnMap, LAYER_PLAYGROUND, playerOnMapName)
        call setUnit(n, playerOnMap%x, playerOnMap%y, LAYER_PLAYGROUND, "", NORMAL_ADD)
    end subroutine

    subroutine removeFromFollowers(n)
        character(*)               :: n
        integer(2)                 :: num
        type(SpritePoz), pointer   :: p
        if (printRoutineNames) call writeOutDebug("removeFromFollowers")

        nullify(p)

        do num = 1, size(followers), 1
           call setPointerByName(LAYER_PLAYGROUND, n, p, .TRUE.)
           if (associated(p)) then
               followers(num:size(followers)-1) = followers(num+1:size(followers))  
               followers(size(followers))       = "" 

               return 
           end if 
        end do

    end subroutine

    subroutine loadMapByNameAndRunIt(n)
        character(*)                           :: n
        logical                                :: r    
        integer(1)                             :: ind, rc
        if (printRoutineNames) call writeOutDebug("loadMapByNameAndRunIt")
    
        paused = .TRUE.
        call initMapVars()
        call resetMapSettings()
        r = loadMapFile(n, .TRUE.)

        if (r .EQV. .FALSE.) then 
            call displayDebug("Failed to load map " // n // "!")
            return
        end if
        
        if (backup%active) then
            autoSpawnerName = ""
            spawnPlayerName = ""

            call spawnPlayerAtXY(backup%playerName, backUp%playerX, backUp%playerY)
            if (allocated(backup%followers)) then
                do ind = 1, size(backup%followers), 1
                   call addToFollowers(backup%followers(ind))  
                end do

                deallocate(backup%followers, stat = rc)
                if (rc /= 0) call displayDebug("Failed to deallocate followers backup!")
            
            end if

            lockCameraToPlayer = .TRUE.
            cameraFollowUnit   = 0
        end if

        backup%active = .FALSE.

        if (autoSpawnerName /= "" .AND. spawnPlayerName /= "") then
            call spawnPlayerAtSpawner(autoSpawnerName, spawnPlayerName)
            lockCameraToPlayer = .TRUE.
            cameraFollowUnit   = 0
        end if

        call playMusic("")
        call movementIdle%timerStart(PERFECT_WAIT * 6)

        waiting = .FALSE.
        paused  = .FALSE.
        waitingTriggerGRPNum = 0
        waitingActionListNum = 0
        waitingAction        = 0

        call runTriggers(.TRUE.)
        if (playerOnMapName == "" .AND. currentMap%typ /= MAP_WATCHING) call displayDebug("No Player Unit set!")

    end subroutine 

    subroutine createBackUp()
        integer(1)          :: rc
        if (printRoutineNames) call writeOutDebug("createBackUp")

        backUp%active     = .TRUE.
        backUp%playerName = playerOnMapName
        call addPointerByName(playerOnMap, LAYER_PLAYGROUND, playerOnMapName) 
        backUp%playerX    = playerOnMap%X
        backUp%playerY    = playerOnMap%Y

        if (allocated(backup%followers)) then
            deallocate(backup%followers, stat = rc)
            if (rc /= 0) call displayDebug("Failed to deallocate followers backup!")
        end if

        if (allocated(followers)) then
            call move_alloc(followers, backup%Followers)    
        end if    

    end subroutine

    subroutine playMusic(title)
        character(*)                        :: title
        character(MAX_PATH_LEN)             :: music
        if (printRoutineNames) call writeOutDebug("playMusic")

        if (title == "") then
            music = currentMap%defaultMusic
        else    
            music = title    
        end if

        if (music /= currentMap%musicPlaying .AND. music /= "") then
            call playAdlibbyName(music) 
            currentMap%musicPlaying  = music
        end if

    end subroutine 

    subroutine spawnPlayerAtSpawner(spawnerName, playerUnit)
        character(*)              :: spawnerName, playerUnit
        logical                   :: fighting
        type(SpritePoz) , pointer :: spawner
        type(ObjectData), pointer :: obj
        type(imageFile) , pointer :: img
        
        integer(4)                :: centerX, centerY, spawnX, spawnY
        if (printRoutineNames) call writeOutDebug("spawnPlayerAtSpawner")
        
        call setPointerByName(LAYER_PLAYGROUND, spawnerName, spawner, .TRUE.)
        playerOnMapName          = playerUnit

        call spawner%getHitBoxCenter(centerX, centerY)

        call getGameObjByName(  obj, playerOnMapName)
        call getImageFileByName(img, obj%getSprite("standS"))
        
        spawnX = centerX   - img%img%width  / 2
        spawnY = centerY   - img%img%height 

        call setUnit(playerOnMapName, spawnX, spawnY, LAYER_PLAYGROUND, obj%name, NORMAL_ADD)
        call addPointerToLastSpritePoz(playerOnMap, LAYER_PLAYGROUND)
        call removeByType(TYPE_PLAYER_SPAWNER)

    end subroutine

    subroutine spawnPlayerAtXY(playerUnit, X, Y)
        character(*)              :: playerUnit
        integer(4)                :: X, Y
        logical                   :: fighting
        type(ObjectData), pointer :: obj
        type(imageFile) , pointer :: img
        if (printRoutineNames) call writeOutDebug("spawnPlayerAtXY")
        
        call getGameObjByName(  obj, playerOnMapName)
        call getImageFileByName(img, obj%getSprite("standS"))

        call setUnit(playerOnMapName, X, Y, LAYER_PLAYGROUND, obj%name, NORMAL_ADD)
        call addPointerToLastSpritePoz(playerOnMap, LAYER_PLAYGROUND)
        call removeByType(TYPE_PLAYER_SPAWNER)

    end subroutine

    function loadMap() result(r)
        logical                                :: r
        character(MAX_PATH_LEN)                :: fname
        if (printRoutineNames) call writeOutDebug("loadMap")
       
        r = .FALSE.

        fname = FileDialog("map\", .FALSE., "xxm ")    
        if (fname /= "") then
            call resetMapSettings()
            r = loadMapFile(fname, .FALSE.)
        end if    

    end function 

    function loadMapFile(fname, addCwD) result(r)
        logical                                :: r
        character(*)                           :: fname
        integer(2), dimension(:), allocatable  :: d
        character(4)                           :: headerTyp
        integer(2)                             :: nameLen, nameLen2
        integer(8)                             :: siz, offset, sizT, sizA, temp
        integer(1)                             :: stat
        logical                                :: addCwd
        integer(4)                             :: numOfUnits, x, y, numOfAll, num
        character(MAX_PATH_LEN)                :: uName, oName, areaName, actionName, &
                                                  npcName, firstA, secondA   
        logical                                :: dbg = .FALSE.
        if (printRoutineNames) call writeOutDebug("loadMapFile")

        paused = .TRUE.
        call resetTimers()

        if (addCwd) then
            call loadBinary(trim(CWD()) // "\map\" // trim(fname) // ".xxm", d, siz, .TRUE.)
        else
            call loadBinary(fname, d, siz, .TRUE.)
        end if

        offset = 1
        call read4CharFromBin(d, siz, offset, headerTyp)  

        if (headerTyp /= MAP_FILE_TYPE) then
            call displayDebug("This is not a valid Xerxes Map file!")
            return
        end if    

        call getName(d, offset, nameLen, currentMap%name)
    
        currentMap%nameLen = nameLen

        if (currentMap%name == MAP_DEFAULT) call displayDebug(trim(fname) // " has the default MAP name!")

        currentMap%width  = ReadInt4FromData(d, offset )
        currentMap%height = ReadInt4FromData(d, offset )

        if (dbg) then
            call displayDebug(currentMap%name   )
            call displayDebugNum(currentMap%width  )
            call displayDebugNum(currentMap%height )
        end if

        call setSize(currentMap%width, currentMap%height) 
        call DROPALLUNITS() 
        call dropAreas()

        currentMap%typ = d(offset)
        offset = offset + 1

        call getName(d, offset, nameLen, defaultFloor)
        if (dbg) call displayDebug(defaultFloor   )

        call setUnit(defaultFloor, 1, 1, LAYER_BACKGROUND, "", LOAD_ADD)

        currentMap%defWeather = d(offset)
        call setDefaultFilter(currentMap%defWeather)

        offset = offset + 1
        call setWeather(currentMap%defWeather)

        if (dbg) call displayDebug("**Weather Done**")

        call getName(d, offset, nameLen, currentMap%defaultMusic)

        if (dbg) call displayDebug(currentMap%defaultMusic)

        numOfUnits = ReadInt4FromData(d, offset )
        if (dbg) call displayDebugNum(numOfUnits)

        do while(numOfUnits > 0)
            call getName(d, offset, nameLen , uName)
            call getName(d, offset, nameLen2, oName)

            !call getGameObjByName(obj, oName)

            x = ReadInt4FromData(d, offset )
            y = ReadInt4FromData(d, offset )
           
            if (dbg) then
                call displayDebug(uName(1:nameLen) // " (" // oName(1:nameLen2) // ")")
                call displayDebugNum(x)
                call displayDebugNum(y)
            end if

            call setUnit(uName(1:nameLen), x, y, LAYER_PLAYGROUND, oName(1:nameLen2), LOAD_ADD)

            numOfUnits = numOfUnits - 1
            if (dbg) call displayDebugNum(numOfUnits)
            if (numOfUnits == 0) exit
        end do

        call getName(d, offset, nameLen, autoSpawnerName)
        call getName(d, offset, nameLen, spawnPlayerName)

        sizT = ReadInt8FromData(d, offset)

        if (sizT > 0) then
            triggerText = readLongText(d, sizT, offset)
        end if

        sizA = ReadInt8FromData(d, offset)

        if (sizA > 0) then
            actionText = readLongText(d, sizA, offset)
        end if

        numOfAll = ReadInt4FromData(d, offset)
        call dropAreas()

        do num = 1, numOfAll, 1
           call getName(d, offset, nameLen, areaName)
           call getName(d, offset, nameLen, actionName )

           temp = ReadInt2FromData(d, offset)
           if (temp == -32768) then
              temp = addNewArea(areaName, actionName, 0   , .TRUE. , d(offset), NOTHING_SELECTED)  
           else 
              temp = addNewArea(areaName, actionName, temp, .FALSE., d(offset), NOTHING_SELECTED)  
           end if  
           offset = offset + 1   

        end do        

        if (allocated(npcList)) then
            deallocate(npcList, stat = stat)
            if (stat /= 0) call displayDebug("Failed to deallocate NPC List!")
        end if
            
        numOfAll = ReadInt4FromData(d, offset)
        if (numOfAll > 0) then
            allocate(npcList(numOfAll), stat = stat)
            if (stat /= 0) call displayDebug("Failed to allocate NPC List!")
    
            do num = 1, numOfAll, 1
               call getName(d, offset, nameLen, npcName)
               call getName(d, offset, nameLen, firstA)
               call getName(d, offset, nameLen, secondA)
    
               npcList(num)%name            = npcName
               npcList(num)%primaryAction   = firstA
               npcList(num)%secondaryAction = secondA
    
               npcList(num)%first           = .TRUE. 
               npcList(num)%mode            = d(offset) 
               offset                       = offset + 1
     
               npcList(num)%flashing        = btest(d(offset) , 0)
               npcList(num)%looking         = btest(d(offset) , 1)
               offset                       = offset + 1
                 
            end do
        end if


        if (offset /= siz + 1) then
            call displayDebug("Map deserialization size mismatch!")
            r = .FALSE.
            return
        end if

        call flushBuffer()

        call elapsedTimeClock%startClock("Elapsed Time", 0, 0, 0, .FALSE., 0, 0, 0)
!       call attackClock%startClock("Attack", 0, 0, 0, .TRUE., 0, 0, 0)
        elapsedSecBackUp = 0
        call compile(.FALSE., currentMap%typ)
        call passer()

        if (dbg) call displayDebug("Done.")
        r = .TRUE.

    end function 

    function getMapTyp() result(r)
        integer(1)      :: r
        if (printRoutineNames) call writeOutDebug("getMapTyp")
    
        r = currentMap%typ

    end function

    subroutine resetTimers()
        integer(1)              :: rc

        call elapsedTimeClock%setClockTimeAsSec(0)
        call elapsedTimeClock%pauseClock(.TRUE.)

        call attackClock%setClockTimeAsSec(0)
        call attackClock%pauseClock(.TRUE.)

        if (allocated(customClocks)) then
            deallocate(customClocks, stat = rc)
            if (rc /= 0) call displayDebug("Failed to deallocate Custom Clocks!")
        end if

    end subroutine

    subroutine addCustomClock(n, hours, mins, seconds, decr, maxH, maxM, maxS)
        character(*)                           :: n
        integer(2)                             :: hours, mins, seconds, maxH, maxM, maxS
        logical                                :: decr
        integer(1)                             :: rc
        type(Clock), dimension(:), allocatable :: temp        
        integer                                :: nextOne, num

        if (allocated(customClocks)) then
            nextOne = 0

            do num = 1, size(customClocks), 1    
               if (customClocks(num)%deleted .EQV. .TRUE.) then
                   nextOne = num                      
                   exit
               end if  
            end do
            
            if (nextOne == 0) then
                nextOne = size(customClocks) + 1

                allocate(temp(nextOne), stat = rc)
                if (rc /= 0) call displayDebug("Failed to allocate temp Custom Clocks!")
            
                temp(1:nextOne) = customClocks
                call move_alloc(temp, customClocks)
            end if
        else        
            allocate(customClocks(1), stat = rc)
            if (rc /= 0) call displayDebug("Failed to allocate init Custom Clocks!")
            nextOne = 1
        end if

        call customClocks(nextOne)%startClock(n, hours, mins, seconds, decr, maxH, maxM, maxS)        

    end subroutine

END MODULE GameMap
