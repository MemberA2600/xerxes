MODULE GameObject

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

    implicit none

    private
    public   :: objManagerWindow, objectWindowThings, initSpriteNameListPointers, &
                loadObjFile, initObjList, dropObjList, getGameObjByName, ObjectData, &
                getEditorSprite, getSprite, getUnitNames, getDirFromName, getGameObjNamesByType, &
                disableSolidity, isTypSuitableForObj       

    logical, parameter    :: printRoutineNames = .FALSE.                                                  
    logical               :: canKill, bullshit
    integer(1)            :: changedPage = 0

    integer(2), parameter :: typeNum = 10, flyTypeNum = 3

    character(NAME_MAX_LEN), dimension(typeNum ), parameter :: typeNames =  &
                           (/ "floor", "playerMap", "tree", "weather", "floorDecoration", "playerSpawner", &
                              "followerMap", "area", "npc1", "npc2" /)

    character(NAME_MAX_LEN), dimension(flyTypeNum), parameter :: flyTypeNames =  &
                           (/ "ground", "hovering", "flying" /)

    character(NAME_MAX_LEN), dimension(:), allocatable :: spriteNames 
    integer(2)                                         :: lastSelectedType, maxPages, currPage     

    type spriteNameListPointer
        character(NAME_MAX_LEN), dimension(:), pointer :: spriteNameList 
    end type

    type(spriteNameListPointer), dimension(typeNum) :: spriteNameListPointers

    type objectData
         character(4)                            :: header
         integer(1)                              :: nameLen
         character(NAME_MAX_LEN)                 :: name 
         integer(1)                              :: objType, numOfSprites, flyType
         logical                                 :: solid, unique, triggerable

         character(NAME_MAX_LEN), dimension(:), allocatable :: spriteList

         contains
         procedure :: getEditorSprite => getEditorSprite
         procedure :: getSprite       => getSprite

    end type

    type(objectData), dimension(:), allocatable, target :: gameObjectList
    type(objectData)                                    :: testData

    contains
!
!   Obj Stuff
!
    subroutine disableSolidity(n)
        character(*)                   :: n
        integer(8)                     :: num

        do num = 1, size(gameObjectList), 1
           if (gameObjectList(num)%name == n) then
               gameObjectList(num)%solid = .FALSE. 
               return 
           end if 
        end do

    end subroutine

    function getEditorSprite(this, init, current) result(r)
        class(objectData)              :: this
        logical                        :: init 
        character(NAME_MAX_LEN)        :: r
        character(*)                   :: current
        integer(1)                     :: num
        character(7)                   :: temp, dir 
        if (printRoutineNames) call writeOutDebug("getEditorSprite")

        select case(this%name)
        case default
            select case(this%objType)
            case(TYPE_AREA)
                if (current == "" .OR. current == FIX_SPRITE) then
                    r = this%getSprite(sixColors(1))
                else
                    r = this%getSprite(current)
                end if
            case(TYPE_PLAYER_MAP, TYPE_FOLLOWER_MAP, TYPE_NPC_1)
                if (init .EQV. .TRUE.) then
                    if (current == FIX_SPRITE) then
                        r = this%getSprite("standS")
                    else
                        r = this%getSprite("stand" // directions(randint(1, 8)))
                    end if
                else
                    dir = getDirFromName(current)

                    do num = 1, size(directions), 1
                       if (dir == directions(num)) exit
                    end do

                    num = num + randint(0, 2) - 1
                    if (num < 1) num = 8
                    if (num > 8) num = 1
    
                    r = this%getSprite("stand"  // directions(num))                   
                end if
            case default
                r = this%getSprite("default")
            end select
        end select

    end function    

    function getDirFromName(n) result(r)
        integer(1)              :: num, l
        character(2)            :: r
        character(*)            :: n
        if (printRoutineNames) call writeOutDebug("getDirFromName")

        r = ""

        do l = 2, 1, -1
            do num = 1, size(directions), 1
               if (len_trim(directions(num)) /= l)          cycle 
               if (len_trim(directions(num)) > len_trim(n)) cycle 
    
               if (n(len_trim(n) + 1 - len_trim(directions(num)): len_trim(n)) == directions(num)) then
                   r = directions(num) 
                   return 
               end if 
            end do
        end do

    end function

    function getSprite(this, w) result(r)
        class(objectData)              :: this
        character(*)                   :: w
        character(NAME_MAX_LEN)        :: r
        integer(1)                     :: ind
        if (printRoutineNames) call writeOutDebug("getSprite")

        r = ""

        do ind = 1, size(spriteNameListPointers(this%objType)%spriteNameList), 1
           if (w == spriteNameListPointers(this%objType)%spriteNameList(ind)) then
              r = this%spriteList(ind)
              return  
           end if 
        end do

        call displayDebug("Did not find " // trim(w) // " sprite for " // trim(this%name) // "!")

    end function    
!
!   All Stuff
!
    subroutine getGameObjByName(p, name)
         character(*)              :: name
         integer(4)                :: num

         type(objectData), pointer :: p
         if (printRoutineNames) call writeOutDebug("getGameObjByName")

         do num = 1, size(gameObjectList), 1
            if (gameObjectList(num)%name == name) then    
                p => gameObjectList(num)    
                return
            end if
         end do

         call displayDebug("No Game Object for " // trim(name) // "!")

    end subroutine

    function isTypSuitableForObj(obj, typ) result(r)
        type(objectData) :: obj
        integer(1)       :: typ
        logical          :: r

        select case(typ)
        case (TYPE_TRIGGERABLE)
             r = obj%triggerable
        case (TYPE_LOOKER)
             r = (obj%objType == TYPE_PLAYER_MAP   .OR. &
                  obj%objType == TYPE_FOLLOWER_MAP .OR. &
                  obj%objType == TYPE_NPC_1)
        case default
             r = (obj%objType == typ)
        end select

    end function

    subroutine getGameObjNamesByType(list, typ)
         integer(1)                                         :: typ, rc
         integer(4)                                         :: num, counter
         character(NAME_MAX_LEN), dimension(:), allocatable :: list
         if (printRoutineNames) call writeOutDebug("getGameObjNamesByType")

         if (allocated(list)) then
           deallocate(list, stat = rc)   
             if (rc /= 0) call displayDebug("Failed to deallocate list of collected names!")
         end if 

         counter = 0

         do num = 1, size(gameObjectList), 1
            if (isTypSuitableForObj(gameObjectList(num), typ)) then    
                counter = counter + 1
            end if
         end do

         allocate(list(counter), stat = rc)   
         if (rc /= 0) call displayDebug("Failed to allocate list of collected names!")
   
         counter = 0

         do num = 1, size(gameObjectList), 1
            if (isTypSuitableForObj(gameObjectList(num), typ)) then    
                counter       = counter + 1
                list(counter) = gameObjectList(num)%name
            end if
         end do

    end subroutine

    subroutine initObjList(N)
        integer(1)          :: rc
        integer             :: N
        if (printRoutineNames) call writeOutDebug("initObjList")

        if (allocated(gameObjectList)) call dropObjList()

        allocate(gameObjectList(N), stat = rc)
        if (rc /= 0) call displayDebug("Failed to allocate gameObjectList!")

    end subroutine

    subroutine dropObjList()
        integer     :: num
        integer(1)  :: rc    
        if (printRoutineNames) call writeOutDebug("dropObjList")

        do num = 1, size(gameObjectList), 1
           if (allocated(gameObjectList(num)%spriteList)) then
               deallocate(gameObjectList(num)%spriteList, stat = rc)
               if (rc /= 0) call displayDebug("Failed to deallocate gameObjectList's Sprite List!")
           end if 
        end do

        deallocate(gameObjectList, stat = rc)
        if (rc /= 0) call displayDebug("Failed to deallocate gameObjectList!")
        
    end subroutine

    subroutine initSpriteNameListPointers()
        integer(1)              :: num
        if (printRoutineNames) call writeOutDebug("initSpriteNameListPointers")

        do num = 1, typeNum, 1
           select case(num) 
           case(TYPE_PLAYER_MAP) 
                spriteNameListPointers(num)%spriteNameList => mapCharacterSpriteList 
           case(TYPE_FOLLOWER_MAP) 
                spriteNameListPointers(num)%spriteNameList => mapCharacterSpriteList   
           case(TYPE_AREA) 
                spriteNameListPointers(num)%spriteNameList => sixColors
           case(TYPE_NPC_1) 
                spriteNameListPointers(num)%spriteNameList => mapNPCSpriteList
           case default             
                spriteNameListPointers(num)%spriteNameList => singleSpriteList 

           end select 
        end do    

    end subroutine

    subroutine objManagerWindow()
       INTEGER                                         :: ITYPE, rc
       Integer(1)                                      :: num
       TYPE(WIN_MESSAGE)                               :: MESSAGE
       character(NAME_MAX_LEN), dimension(typeNum )    :: typeNamesTrans 
       character(NAME_MAX_LEN), dimension(flytypeNum ) :: flytypeNamesTrans 
       if (printRoutineNames) call writeOutDebug("objManagerWindow")

       do num = 1, typeNum, 1
          typeNamesTrans(num) = getWordInCurrentLang(typeNames(num))  
       end do 

       do num = 1, flytypeNum, 1
          flytypeNamesTrans(num) = getWordInCurrentLang(flytypeNames(num))  
       end do 

       !character(10)                  :: msgString
       bullshit  = .FALSE.  
       canKill   = .FALSE.   

       do
         if (WInfoDialog(CurrentDialog) == 0) exit
         call sleep(1)
       end do 

       CALL WDialogLoad(IDD_ObjectWindow)

       if (allocated(spriteNames)) then
           deallocate(spriteNames, stat = rc) 
           if (rc /= 0) call displayDebug("Failed to deallocate Sprite Name List!")
       end if 

       call getImageList(spriteNames)

       CALL WDialogPutString(ID_ObjName, OBJ_DEFAULT)  
       CALL WDialogTitle(getWordInCurrentLang("objManager")) 
       CALL WDialogPutString(ID_ObjLoad , getWordInCurrentLang("load")) 
       CALL WDialogPutString(ID_ObjSave , getWordInCurrentLang("save")) 
       CALL WDialogPutString(ID_ObjErase, getWordInCurrentLang("erase")) 

       CALL WDialogPutString(IDF_ObjTypeLabel, getWordInCurrentLang("objectType")) 
       CALL WDialogPutString(IDF_SolidBox    , getWordInCurrentLang("solid")) 
       CALL WDialogPutString(IDF_UniqueBox   , getWordInCurrentLang("unique")) 
       CALL WDialogPutString(IDF_TriggerBox  , getWordInCurrentLang("triggerable")) 

       CALL WDialogPutString(IDF_SpriteIndexLabel, getWordInCurrentLang("index")) 
       CALL WDialogPutString(IDF_SpriteNameLabel , getWordInCurrentLang("name")) 
       CALL WDialogPutString(IDF_AssignedLabel   , getWordInCurrentLang("assignedSprite")) 

       call wDialogPutMenu(IDF_ObjectTypeMenu , typeNamesTrans, size(typeNames)  , 0)  
       call wDialogPutMenu(IDF_FlyTypeMenu , flytypeNamesTrans, size(flytypeNames) , 0)  

       call wDialogPutMenu(IDF_AssignedSprite1, spriteNames, size(spriteNames), 0)  
       call wDialogPutMenu(IDF_AssignedSprite2, spriteNames, size(spriteNames), 0)  
       call wDialogPutMenu(IDF_AssignedSprite3, spriteNames, size(spriteNames), 0)  
       call wDialogPutMenu(IDF_AssignedSprite4, spriteNames, size(spriteNames), 0)  
       call wDialogPutMenu(IDF_AssignedSprite5, spriteNames, size(spriteNames), 0)  
       call wDialogPutMenu(IDF_AssignedSprite6, spriteNames, size(spriteNames), 0)  
       call wDialogPutMenu(IDF_AssignedSprite7, spriteNames, size(spriteNames), 0)  
       call wDialogPutMenu(IDF_AssignedSprite8, spriteNames, size(spriteNames), 0)  

       call setDefaults() 
       changedPage = 0

       do
          CALL WDialogSelect(IDD_ObjectWindow)
          bullshit = .TRUE.  
          CALL WDialogShow(ITYPE=Modal)     
          bullshit = .FALSE.  

          if (WinfoDialog(CurrentDialog) == IDD_ObjectWindow) then 
              SELECT CASE (WinfoDialog(ExitButton))  
                  CASE(ExitField) 
                     EXIT
                  CASE(ID_ObjLoad)
                       call loadObj()
                  CASE(ID_ObjSave)
                       call saveToList()
                       call saveObj() 
                  CASE(ID_ObjErase)
                       call setDefaults() 
                  CASE(IDF_DecrIndex)  
                       call saveToList()
                       changedPage = -1               
                  CASE(IDF_IncrIndex)  
                       call saveToList()
                       changedPage = 1              

                  END SELECT
              end if
       end do 

       canKill = .TRUE. 

    END SUBROUTINE

    subroutine loadObj()
        character(MAX_PATH_LEN)                :: fname
       if (printRoutineNames) call writeOutDebug("loadObj")

        fname = FileDialog("obj\", .FALSE., "xxo ")    
        if (fname /= "") call loadObjFile(0, fname, .FALSE.)

    end subroutine

    subroutine loadObjFile(N, fname, addCwd)
        character(*)                           :: fname
        integer(2)                             :: N
        integer(2), dimension(:), allocatable  :: d
        integer(8)                             :: siz, offset
        integer(2)                             :: stat
        logical                                :: addCwd
        character(4)                           :: headerTyp
        integer(2)                             :: nameLen, numOfSprites              
        character(NAME_MAX_LEN)                :: name
        integer(4)                             :: solidBoxVal, typeVal, flyVal, triggerVal, uniqueVal  
        if (printRoutineNames) call writeOutDebug("loadObjFile")

        if (addCwd) then
            call loadBinary(trim(CWD()) // "\obj\" // fname, d, siz, .FALSE.)
        else
            call loadBinary(fname, d, siz, .FALSE.)
        end if
        
        offset = 1
        call read4CharFromBin(d, siz, offset, headerTyp)  

        if (headerTyp /= OBJ_FILE_TYPE) then
            call displayDebug("This is not a valid Xerxes Object file!")
            return
        end if    

        call getName(d, offset, nameLen, name)
        if (name == OBJ_DEFAULT) call displayDebug(trim(fname) // " has the default OBJ name!")
 
        typeVal      = d(offset    )
        flyVal       = d(offset + 1)

        if (btest(d(offset + 2), 0)) then
            solidBoxVal  = 1
        else    
            solidBoxVal  = 0
        end if    

        if (btest(d(offset + 2), 1)) then
            uniqueVal  = 1
        else    
            uniqueVal  = 0
        end if   

        if (btest(d(offset + 2), 2)) then
            triggerVal  = 1
        else    
            triggerVal  = 0
        end if   

        numOfSprites = d(offset + 3)   

        offset = offset + 4          

        if (N == 0) then
            call setDefaults()
            lastSelectedType = -1

            call wDialogPutString(ID_ObjName, name)
            call WDialogPutOption(IDF_ObjectTypeMenu, typeVal)   
            call WDialogPutCheckBox(IDF_SolidBox    , solidBoxVal )
            call WDialogPutCheckBox(IDF_UniqueBox   , uniqueVal   )
            call WDialogPutCheckBox(IDF_TriggerBox  , triggerVal )

            call WDialogPutOption(IDF_FlyTypeMenu, flyVal)   

            call createSpriteList(d, numOfSprites, testData%spriteList, offset, siz)

        else 
            gameObjectList(N)%header       = headerTyp
            gameObjectList(N)%name         = name
            gameObjectList(N)%nameLen      = nameLen
            gameObjectList(N)%objType      = typeVal
            gameObjectList(N)%solid        = solidBoxVal
            gameObjectList(N)%unique       = uniqueVal   
            gameObjectList(N)%triggerable  = triggerVal 
            gameObjectList(N)%numOfSprites = numOfSprites 
            gameObjectList(N)%flyType      = flyVal

            call createSpriteList(d, numOfSprites, gameObjectList(N)%spriteList, offset, siz)
        end if

        deallocate(d, stat = stat)
        if (stat /= 0) call displayDebug("Failed to deallocate the loaded Object data!")

    end subroutine

    subroutine createSpriteList(d, numOfSprites, spriteList, offset, siz)
        integer(2), dimension(:), allocatable  :: d
        integer(1)                             :: numOfSprites
        integer(1)                             :: num
        integer(8)                             :: siz
        integer(8), intent(inout)              :: offset
        integer(2)                             :: stat
        character(NAME_MAX_LEN), dimension(:), allocatable, intent(inout) :: spriteList
        integer(1)                             :: counter, ind
        integer(2)                             :: L
        if (printRoutineNames) call writeOutDebug("createSpriteList")

        if (allocated(spriteList)) then
            deallocate(spriteList, stat = stat)
            if (stat /= 0) call displayDebug("Failed to deallocate Sprite List on load!")    
        end if

        allocate(spriteList(numOfSprites), stat = stat)
        if (stat /= 0) call displayDebug("Failed to allocate Sprite List on load!")  

        num = 0
        do 
            num = num + 1
            call getName(d, offset, L, spriteList(num))
            if (num == numOfSprites) exit
        end do

    end subroutine

    subroutine saveObj()
        integer(2)                            :: stat, num
        character(NAME_MAX_LEN)               :: name
        character(MAX_PATH_LEN)               :: fname
        integer(2), dimension(:), allocatable :: fullD
        integer(8)                            :: siz, ind                                   
        integer(4)                            :: solidBoxVal, typeVal, flyVal, triggerVal, uniqueVal
        if (printRoutineNames) call writeOutDebug("saveObj")

        fname = FileDialog("obj\", .TRUE., "xxo ")  

        call WDialogGetString(ID_ObjName,  name)
        if (fname == "") return

        ! File Type ('OBJ ')     : 4 bytes
        ! Name Length (Max: 25)  : 1 byte
        ! Actual Name               
        ! Type                   : 1 byte
        ! FlyType                : 1 byte
        ! Solid, Unique, Trigger : 1 byte    
        ! Number of Sprites      : 1 bytes    
        ! Name Len + Sprite Name : 1 byte + many    

        siz = 4 + 1 + len_trim(name) + 4

        do num = 1, size(testData%spriteList), 1
           siz = siz + 1 + len_trim(testData%spriteList(num))
        end do

        allocate(fullD(siz), stat = stat)
        if (stat /= 0) call displayDebug("Failed to allocate output bytes for saving XXA!")

        fullD = 0
        call writeChars2Bin(fullD, OBJ_FILE_TYPE, 1, 4)

        ind = 5
        call putName(fullD, ind, trim(name))

        call WDialogGetCheckBox(IDF_SolidBox  , solidBoxVal)
        call WDialogGetCheckBox(IDF_UniqueBox , uniqueVal)
        call WDialogGetCheckBox(IDF_TriggerBox, triggerVal)

        call WDialogGetMenu(IDF_ObjectTypeMenu, typeVal) 
        call WDialogGetMenu(IDF_FlyTypeMenu, flyVal) 

        fullD(ind) = typeVal
        ind = ind + 1

        fullD(ind) = flyVal
        ind = ind + 1

        fullD(ind) = solidBoxVal + (uniqueVal * 2) + (triggerVal * 4) 
       
        ind = ind + 1

        fullD(ind) = size(testData%spriteList)
        ind = ind + 1

        do num = 1, size(testData%spriteList), 1
           call putName(fullD, ind, trim(testData%spriteList(num)))
        end do

        call writeBin2File(fname, fullD, .TRUE., .FALSE.)

    end subroutine

    subroutine setDefaults()
        if (printRoutineNames) call writeOutDebug("setDefaults")

        call wDialogPutString(ID_ObjName, obj_default)
        call WDialogPutOption(IDF_ObjectTypeMenu, 1)   
        call WDialogPutOption(IDF_FlyTypeMenu   , 1)   
        call WDialogPutOption(IDF_AssignedSprite1, 0)   
        call WDialogPutOption(IDF_AssignedSprite2, 0)   
        call WDialogPutOption(IDF_AssignedSprite3, 0)   
        call WDialogPutOption(IDF_AssignedSprite4, 0)   
        call WDialogPutOption(IDF_AssignedSprite5, 0)   
        call WDialogPutOption(IDF_AssignedSprite6, 0)   
        call WDialogPutOption(IDF_AssignedSprite7, 0)   
        call WDialogPutOption(IDF_AssignedSprite8, 0)     
        call WDialogPutOption(IDF_AssignedSprite8, 0)     
        call WDialogPutCheckBox(IDF_SolidBox  , 0)
        call WDialogPutCheckBox(IDF_UniqueBox , 0)
        call WDialogPutCheckBox(IDF_TriggerBox, 0)

        lastSelectedType = 0
        currPage         = 0   
        maxPages         = 0

    end subroutine

    subroutine fillListNames()
        integer(2)          :: num, num2
        character(2)        :: charNum
        if (printRoutineNames) call writeOutDebug("fillListNames")

        num2 = 0 

        do num  = (currPage * 8) + 1, (currPage + 1)  * 8, 1
           num2 = num2 + 1 
 
           if (num > size(spriteNameListPointers(lastSelectedType)%spriteNameList)) then
               call WDialogPutString(IDF_SpriteName1 + (num2 - 1), "")           
               CALL WDialogFieldState(IDF_AssignedSprite1 + (num2 - 1), DISABLED) 
               call WDialogPutOption(IDF_AssignedSprite1 + (num2 - 1), 0)   
           else  
               call WDialogPutString(IDF_SpriteName1 + (num2 - 1), &
                    spriteNameListPointers(lastSelectedType)%spriteNameList(num)) 
               CALL WDialogFieldState(IDF_AssignedSprite1 + (num2 - 1), ENABLED) 

           end if 
           write(charNum, "(I2.2)") num 
           call WDialogPutString(IDF_SpriteIndexNum1 + (num2 - 1), charNum)
 
        end do

    end subroutine

    subroutine loadFromList()
        integer(2)                  :: num2
        integer(4)                  :: num3, num
        if (printRoutineNames) call writeOutDebug("loadFromList")

        num2 = 0
        do num  = (currPage * 8) + 1, (currPage + 1)  * 8, 1
           num2 = num2 + 1 

           if (num <= size(spriteNameListPointers(lastSelectedType)%spriteNameList)) then
               do num3 = 1, size(spriteNames), 1  
                  if (spriteNames(num3) == testData%spriteList(num)) then
                      call WDialogPutOption(IDF_AssignedSprite1 + (num2 - 1), num3)  
                      exit  
                  end if 
               end do 
           else
               exit  
           end if 

        end do 

    end subroutine 

    subroutine saveToList()
        integer(2)                  :: rc, num, num2
        integer                     :: currSelectedSprite
        if (printRoutineNames) call writeOutDebug("saveToList")

        do num = 1, 8, 1
           num2 = num + (currPage * 8)  
               if (num2 > size(testData%spriteList)) exit                  
               call WDialogGetMenu(IDF_AssignedSprite1 + num - 1, currSelectedSprite) 
               testData%spriteList(num2) = spriteNames(currSelectedSprite)
        end do 

    end subroutine

    subroutine objectWindowThings()
        integer(2)                  :: rc
        integer                     :: currSelectedType
        logical                     :: hackMe
        if (printRoutineNames) call writeOutDebug("objectWindowThings")

        if (WinfoDialog(CurrentDialog) == IDD_ObjectWindow) then 
           if (bullshit .EQV. .TRUE.) then 

               call WDialogGetMenu(IDF_ObjectTypeMenu, currSelectedType)    
    
               if (lastSelectedType /= currSelectedType) then
                   hackMe            = (lastSelectedType == -1) 

                   lastSelectedType  = currSelectedType
                   currPage          = 0   
                   maxPages          = ((size(spriteNameListPointers(lastSelectedType)%spriteNameList) - 1) / 8)  
                    
                   if (hackMe .EQV. .FALSE.) then
                       if (allocated(testData%spriteList)) then
                           deallocate(testData%spriteList, stat = rc) 
            
                           if (rc /= 0) call displayDebug("Failed to deallocate testData's Sprite List!")
                       end if  
        
                       allocate(testData%spriteList( & 
                            size(spriteNameListPointers(lastSelectedType)%spriteNameList)), stat = RC) 
        
                       if (rc /= 0) call displayDebug("Failed to allocate testData's Sprite List!")

                       testData%spriteList = spriteNames(1)
                   end if

                   call fillListNames() 
                   call loadFromList() 

               end if 

               if (changedPage /=0) then
                   currPage = currPage + changedPage 

                   call fillListNames()  
                   call loadFromList() 
    
                   changedPage = 0
               end if  

               if (maxPages == 0) then 
                   CALL WDialogFieldState(IDF_DecrIndex, DISABLED) 
                   CALL WDialogFieldState(IDF_IncrIndex, DISABLED) 
               else 
                   if (currPage == 0) then
                       CALL WDialogFieldState(IDF_DecrIndex, DISABLED) 
                   else 
                       CALL WDialogFieldState(IDF_DecrIndex, ENABLED) 
                   end if 
    
                   if (currPage == maxPages ) then
                       CALL WDialogFieldState(IDF_IncrIndex, DISABLED) 
                   else 
                       CALL WDialogFieldState(IDF_IncrIndex, ENABLED) 
                   end if 
    
               end if 
    
            end if
        end if

        if (canKill .EQV. .TRUE.) then 
            CALL WDialogUnLoad()

            if (allocated(spriteNames)) then
                deallocate(spriteNames, stat = rc) 
                if (rc /= 0) call displayDebug("Failed to deallocate Sprite Name List!")
            end if 

            canKill = .FALSE.
        end if

    end subroutine

    subroutine getUnitNames(listOfUnitNames, typ, flag)
        character(NAME_MAX_LEN), dimension(:), allocatable, intent(inout) :: listOfUnitNames
        integer(1)                                                        :: typ, flag

        logical                                                           :: bool, add

        integer(1)                                                        :: rc
        integer(8)                                                        :: num, num2
        character(NAME_MAX_LEN), dimension(:), allocatable                :: tempList
        if (printRoutineNames) call writeOutDebug("getUnitNames")

        if (allocated(listOfUnitNames)) then
            deallocate(listOfUnitNames, stat = rc)
            if (rc /= 0) call displayDebug("Failed the deallocate List of Unit Names!")
        end if

        allocate(tempList(size(gameObjectList)), stat = rc)
        
        if (rc /= 0) call displayDebug("Failed the allocate Temp List of Unit Names!")

        num2 = 0

        do num = 1, size(gameObjectList), 1
           add = .FALSE. 

           if (typ == gameObjectList(num)%objtype ) then 
               select case(gameObjectList(num)%objtype) 
               case(TYPE_FLOOR) 

                  bool = isNum(gameObjectList(num)%name(&
                         len_trim(gameObjectList(num)%name):len_trim(gameObjectList(num)%name)), .FALSE.) 

                  If (((bool .EQV. .FALSE.) .AND. flag == COLLECT_BASEFLOOR)   .OR. &
                      ( flag == COLLECT_NORMAL))  add = .TRUE.

               case default
                    if (flag == COLLECT_NORMAL) add = .TRUE. 
               end select
           end if 

           if (typ == TYPE_EMPTY) then 
               select case(flag)
               case(COLLECT_LEFTOVERS)
                    if (gameObjectList(num)%objtype == TYPE_TREE           .OR. &
                        gameObjectList(num)%objtype == TYPE_PLAYER_SPAWNER .OR. &
                        gameObjectList(num)%objtype == TYPE_AREA           .OR. &
                        gameObjectList(num)%objtype == TYPE_NPC_1          .OR. &
                        gameObjectList(num)%objtype == TYPE_NPC_2               &
                        ) add = .TRUE.
               end select
           end if 

           if (add) then
               num2 = num2 + 1 
               tempList(num2) = gameObjectList(num)%name 
           end if  

        end do

        allocate(listOfUnitNames(num2), stat = rc)
        if (rc /= 0) call displayDebug("Failed the allocate List of Unit Names!")
       
        listOfUnitNames = tempList(1:num2)

        deallocate(tempList, stat = rc)
        if (rc /= 0) call displayDebug("Failed the deallocate Temp List of Unit Names!")
  
    end subroutine

END MODULE GameObject
