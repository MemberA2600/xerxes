MODULE TriggerAction

    USE, INTRINSIC :: ISO_C_BINDING
    USE debugWindow
    USE dataLoader
    USE WINTERACTER
    USE RESID
    USE subs
    USE engineConstants
    USE inpout
    USE dict
    USE gameobject
    USE sprite7up
    USE areas
    USE adlib
    USE tia

    implicit none
    
    private
    public                          :: triggerGroup, actionGroup, trigger, action, &
                                       removeTriggersAndActions, triggers, actions, &
                                       triggerActionWindow, triggerActionLoop, var, loadSyntax, &
                                       actionText, triggerText, strToNum, compile, &
                                       initMapVars, deleteMapVar, setMapVarAsInt, setMapVarAsChar, &
                                       getMapVarAsInt, getMapVarAsChar, getAllVariableNames, setMapVarAsBool, &
                                       getMapVarAsBool, getTyps, boolToIntStr, getOneMapOnlySettings, typText, &
                                       getAllActionNames 
  
    logical, parameter                                       :: printRoutineNames = .FALSE.                                                  
    character(:), allocatable, target                        :: actionText, triggerText

    integer(1), parameter                                    :: GROUP_DIRS = 1, GROUP_COLORS = 2, GROUP_TEXTSPEED = 3, &
                                                                GROUP_BUTTONS = 4 

    type keyValue
        character(:), allocatable :: key
        character(:), allocatable :: val
    end type
    
    type keyValueGroup
        character(:), allocatable                 :: name
        type(keyValue), dimension(:), allocatable :: keyValues
    end type
    
    type(keyValueGroup), dimension(NUMBER_OF_CONSTANTGROUPS), target :: bindings

    type stStruct
        character(:)  , allocatable                          :: command
        type(allocStr), dimension(NUMBER_OF_STATEMENTPARAMS) :: params
    end type

    type command
         character(NAME_MAX_LEN)               :: name
         integer(1)                            :: allowedMode 
         logical, dimension(3)                 :: allowedMapType  
         integer(1), dimension(:), allocatable :: paramTypes, paramDetails, constantBindings   
    end type

    type(command), dimension(:), allocatable   :: commandList

    type var
         integer(1)                            :: typ
         logical                               :: bool   
         integer(2), dimension(:), allocatable :: bytes

         contains

         procedure :: erase                    => erase
         procedure :: setAsChar                => setAsChar
         procedure :: setAsInt                 => setAsInt
         procedure :: getAsChar                => getAsChar
         procedure :: getAsInt                 => getAsInt

    end type

    type mapVar
         character(NAME_MAX_LEN)                  :: name
         logical                                  :: oneMapOnly = .TRUE.    
         type(var)                                :: var   
    end  type

    type(mapVar), dimension(:), allocatable, target :: mapVars

    type trigger
         integer(kind=1)                      :: typ
         logical                              :: or = .FALSE.
         type(var), dimension(:), allocatable :: paramList   

    end type

    type triggerGroup
        character(NAME_MAX_LEN), dimension(:), allocatable :: actions 
        logical                                            :: deactiv = .FALSE., oneTime = .FALSE.
        type(trigger), dimension(:), allocatable           :: triggerList
        contains
        
        procedure :: dropTriggerList             => dropTriggerList
        procedure :: addNewTrigger               => addNewTrigger  
       
    end type

    integer(1)                      :: actionOrTrigger = TRIGGER_MODE
    logical                         :: canKill    

    type action
         integer(kind=1)                      :: typ
         type(var), dimension(:), allocatable :: paramList   
    end type

    type actionGroup
        character(NAME_MAX_LEN)                 :: name
        type(action), dimension(:), allocatable :: actionList

        contains
        
        procedure :: dropACtionList              => dropActionList 
        procedure :: addNewAction                => addNewAction  

    end type

    type(triggerGroup), dimension(:), allocatable :: triggers
    type( actionGroup), dimension(:), allocatable :: actions    

    contains

    subroutine setMapVarAsInt(n, v, o)
        character(*)                         :: n
        type(MapVar), pointer                :: p     
        logical                              :: o
        integer(2)                           :: v
        if (printRoutineNames) call writeOutDebug("setMapVarAsInt")

        !call displayDebugNumTxt(n, v)

        call addOrSelectVar(n, p)
        p%oneMapOnly = o
        call p%var%setAsInt(v)
        p%var%bool = .FALSE.
        !call displayDebug(mapvars(1)%name)

    end subroutine 

    subroutine setMapVarAsChar(n, v, o)
        character(*)                         :: n, v
        type(MapVar), pointer                :: p     
        logical                              :: o
        if (printRoutineNames) call writeOutDebug("setMapVarAsChar")

        call addOrSelectVar(n, p)
        p%oneMapOnly = o
        call p%var%setAsChar(v)

    end subroutine 

    subroutine setMapVarAsBool(n, v, o)
        character(*)                         :: n, v
        character(:), allocatable            :: v2
        type(MapVar), pointer                :: p     
        logical                              :: o
        integer(2)                           :: rc
        if (printRoutineNames) call writeOutDebug("setMapVarAsBool")

        call addOrSelectVar(n, p)

        v2 = boolToIntStr(removeEscapes(v)) 
        if (v2 == "T" .OR. v2 == "F") then
            if (v2 == "T") then
                call p%var%setAsInt(1)
            else
                call p%var%setAsInt(0)
            end if

            p%oneMapOnly = o
            p%var%bool = .TRUE.
        else
            call displayDebug(v // " cannot be parsed to bool!")
        end if

        if (allocated(v2)) then
            deallocate(v2, stat = rc)
            if (rc /= 0) call displayDebug("Failed to deallocate v2 for MarVar Bool set!")
        end if
    end subroutine 

    function getMapVarAsInt(n) result(r)
        character(*)                         :: n
        type(MapVar), pointer                :: p     
        integer(2)                           :: r
        if (printRoutineNames) call writeOutDebug("getMapVarAsInt")

        call addOrSelectVar(n, p)
        if ((associated(p) .EQV. .FALSE.) .OR. p%var%typ /= VAR_INT) then
             r = 0
        else
             r = p%var%getAsInt()
        end if
          
    end function

    function getOneMapOnlySettings(n) result(r)
        character(*)                         :: n
        type(MapVar), pointer                :: p     
        logical                              :: r
        if (printRoutineNames) call writeOutDebug("getOneMapOnlySettings")

        call addOrSelectVar(n, p)
        if ((associated(p) .EQV. .FALSE.) .OR. p%var%typ /= VAR_INT) then
             r = .FALSE.
        else
             r = p%OneMapOnly
        end if
          
    end function

    function getMapVarAsBool(n) result(r2)
        character(*)                         :: n
        type(MapVar), pointer                :: p     
        integer(2)                           :: r
        character(:), allocatable            :: r2
        if (printRoutineNames) call writeOutDebug("getMapVarAsBool")

        call addOrSelectVar(n, p)
        if ((associated(p) .EQV. .FALSE.) .OR. p%var%typ /= VAR_INT) then
             r2 = ""
        else
             r = p%var%getAsInt()

             select case(r)
             case(0)
                r2 = "F"
             case(1)
                r2 = "T"
             case default   
                r2 = ""
             end select

        end if
          
    end function

    function getMapVarAsChar(n) result(r)
        character(*)                         :: n
        type(MapVar), pointer                :: p     
        character(:), allocatable            :: r
        if (printRoutineNames) call writeOutDebug("getMapVarAsChar")

        call addOrSelectVar(n, p)
        if ((associated(p) .EQV. .FALSE.)) then
             r = ""
        else
             r = p%var%getAsChar()
        end if
          
    end function

    subroutine searchMapVar(n, p) 
        character(*)                         :: n
        type(MapVar), pointer, intent(inout) :: p
        integer(8)                           :: ind
        if (printRoutineNames) call writeOutDebug("searchMapVar")

        nullify(p)

        do ind = 1, size(mapVars), 1
           if (mapVars(ind)%name == n) then
               p => mapVars(ind)  
               return
           end if  
        end do                

    end subroutine


    subroutine addOrSelectVar(n, p)
        character(*)                         :: n
        type(MapVar), pointer, intent(inout) :: p
        integer(8)                           :: ind
        if (printRoutineNames) call writeOutDebug("addOrSelectVar")

        nullify(p)

        call searchMapVar(n, p)

        if (associated(p)) return

        do ind = 1, size(mapVars), 1
           if (mapVars(ind)%name == "") then
               p => mapVars(ind)
               mapVars(ind)%name = n
               return   
           end if  
        end do

        ind = size(mapVars) + 1
        call expandMapVars()
        
        p => mapVars(ind)
        mapVars(ind)%name = n 

    end subroutine

    subroutine deleteMapVar(n)
        character(*)                         :: n
        integer(8)                           :: ind
        if (printRoutineNames) call writeOutDebug("deleteMapVar")

        do ind = 1, size(mapVars), 1
           if (mapVars(ind)%name == n) then
               mapVars(ind)%name = ""
               mapVars(ind)%oneMapOnly = .TRUE.
               call mapVars(ind)%var%erase()  
               return
           end if  
        end do  
    end subroutine 

    subroutine initMapVars()
        integer(1)          :: rc
        if (printRoutineNames) call writeOutDebug("initMapVars")

        if (allocated(mapVars)) return

        allocate(mapVars(SIZE_INIT), stat = rc)

        if (rc /= 0) call displayDebug("Failed to allocate init MapVars!")

        call defaultMapVars(1, SIZE_INIT)
    end subroutine

    subroutine defaultMapVars(from, to)
        integer(8)              :: from, to, ind
        if (printRoutineNames) call writeOutDebug("defaultMapVars")

        if (allocated(mapVars) .EQV. .FALSE.) return

        do ind = from, to, 1
           if (ind > size(mapVars)) exit 
           mapVars(ind)%name       = ""
           mapVars(ind)%oneMapOnly = .TRUE.
           call mapVars(ind)%var%erase()
        end do
    end subroutine

    subroutine expandMapVars()
        integer(1)                              :: rc
        type(mapVar), dimension(:), allocatable :: temp    
        if (printRoutineNames) call writeOutDebug("expandMapVars")

        if (allocated(mapVars) .EQV. .FALSE.) then
            call initMapVars()
            return
        end if

        allocate(temp(size(mapVars) + SIZE_ADD), stat = rc)     
        temp(1:size(mapVars)) = mapVars

        call move_alloc(temp, MapVars)

        call defaultMapVars(size(mapVars) - SIZE_ADD + 1, size(mapVars))

    end subroutine

    subroutine eraseOneMapOnly()
        integer(8)              :: ind
        if (printRoutineNames) call writeOutDebug("eraseOneMapOnly")

        do ind = 1, size(mapVars), 1
           if (mapVars(ind)%oneMapOnly) then
              mapVars(ind)%name       = ""
              call mapVars(ind)%var%erase() 
           end if 
        end do

    end subroutine

    subroutine erase(this)
           class(var), intent(inout) :: this
           integer(1)                :: rc 
           if (printRoutineNames) call writeOutDebug("erase")

           this%typ                  = VAR_NULL
           this%bool                 = .FALSE. 

           if (allocated(this%bytes)) then
               deallocate(this%bytes, stat = rc) 
               if (rc /= 0) call displayDebug("Failed to deallocate var!") 
           end if   
    end subroutine

    subroutine setAsChar(this, c)
        class(var), intent(inout) :: this
        character(*), intent(in)  :: c
        integer                   :: rc, n, ind, pos
        if (printRoutineNames) call writeOutDebug("setAsChar")
    
        call this%erase()
    
        n = len_trim(c)
        allocate(this%bytes((n + 1) / 2), stat=rc)
        if (rc /= 0) then
            call displayDebug("Failed to allocate var as char!")
            return
        end if
    
        this%typ = VAR_CHAR
    
        do ind = 1, size(this%bytes)
            pos = 2 * ind - 1
            this%bytes(ind) = ichar(c(pos:pos), kind=2)
    
            if (pos < n) then
                this%bytes(ind) = ior(this%bytes(ind), &
                    ishft(ichar(c(pos + 1:pos + 1), kind=2), 8))
            end if
        end do
    end subroutine

    subroutine setAsInt(this, i)
           class(var), intent(inout) :: this
           integer(1)                :: rc  
           integer(2)                :: i 
           if (printRoutineNames) call writeOutDebug("setAsInt")

           call this%erase()
           this%typ = VAR_INT
           
           allocate(this%bytes(1), stat = rc)     
           if (rc /= 0) call displayDebug("Failed to allocate var as int!") 
            
           this%bytes(1) = i

    end subroutine

    function getAsChar(this) result(r)
        class(var), intent(in)    :: this
        character(:), allocatable :: r
        integer                   :: n, ind, pos
        character(6)              :: intText
        if (printRoutineNames) call writeOutDebug("getAsChar")

        if (.not. allocated(this%bytes)) then
            r = ''
            return
        end if
    
        select case(this%typ)
        case(VAR_INT)
            if (this%bool) then
                if (this%bytes(1) == 0) then
                    r = "F"
                else
                    r = "T"
                end if
            else
                write(intText, "(I0)") this%bytes(1)
                r = trim(intText)
            end if

            return
        case(VAR_NULL)
            r = ""
            return
        end select
    
        n = 2 * size(this%bytes)
        if (n > 0) then
            if (ibits(this%bytes(size(this%bytes)), 8, 8) == 0) n = n - 1
        end if
    
        allocate(character(len=n) :: r)
    
        do ind = 1, size(this%bytes)
            pos = 2 * ind - 1
            r(pos:pos) = char(ibits(this%bytes(ind), 0, 8))
            if (pos < n) then
                r(pos+1:pos+1) = char(ibits(this%bytes(ind), 8, 8))
            end if
        end do
    end function   

    function getAsInt(this) result(r)
           class(var), intent(inout) :: this
           integer(2)                :: r 
           if (printRoutineNames) call writeOutDebug("getAsInt")

           r = this%bytes(1)
    end function

    subroutine dropTriggerList(this)    
           class(triggerGroup), intent(inout) :: this 
           integer(1)                         :: rc 
           if (printRoutineNames) call writeOutDebug("dropTriggerList")
  
           if (allocated(this%triggerList)) then
               deallocate(this%triggerList, stat=rc)
               if (rc /= 0) call displayDebug("Failed to deallocate triggerList!")
           end if

    end subroutine

    subroutine dropActionList(this)    
           class(actionGroup), intent(inout)  :: this 
           integer(1)                         :: rc 
           if (printRoutineNames) call writeOutDebug("dropActionList")
  
           if (allocated(this%actionList)) then
               deallocate(this%actionList, stat=rc)
               if (rc /= 0) call displayDebug("Failed to deallocate actionList!")
           end if

    end subroutine

    subroutine addNewTrigger(this, t)
           class(triggerGroup), intent(inout)       :: this 
           type(trigger)                            :: t 
           type(trigger), dimension(:), allocatable :: temp 
           integer(1)                               :: rc 
           if (printRoutineNames) call writeOutDebug("addNewTrigger")
           
           if (allocated(this%triggerList)) then  
               allocate(temp(size(this%triggerList) + 1), stat = rc) 
                
               if (rc /= 0) call displayDebug("Failed to allocate temp TriggerList!") 
    
               temp(1:size(this%triggerList)) = this%triggerList 
    
               call move_alloc(temp, this%triggerList)
           else
               allocate(this%triggerList(1), stat = rc) 
               if (rc /= 0) call displayDebug("Failed to allocate TriggerList!") 

           end if 
         
           this%triggerList(size(this%triggerList)) = t 

    end subroutine

    subroutine addNewAction(this, a)
           class(actionGroup), intent(inout)       :: this 
           type(action)                            :: a 
           type(action), dimension(:), allocatable :: temp 
           integer(1)                              :: rc 
           if (printRoutineNames) call writeOutDebug("addNewAction")
            
           if (allocated(this%actionList)) then  
               allocate(temp(size(this%actionList) + 1), stat = rc) 
                
               if (rc /= 0) call displayDebug("Failed to allocate temp ActionList!") 
    
               temp(1:size(this%actionList)) = this%actionList
               call move_alloc(temp, this%actionList)
           else
               allocate(this%actionList(1), stat = rc) 
               if (rc /= 0) call displayDebug("Failed to allocate ActionList!") 

           end if 
             
           this%actionList(size(this%actionList)) = a 
 
    end subroutine

    subroutine removeTriggersAndActions()
        integer(1)           :: rc
        integer              :: num
        if (printRoutineNames) call writeOutDebug("removeTriggersAndActions")

        if (allocated(triggers)) then
            do num = 1, size(triggers)
                call triggers(num)%dropTriggerList()
            end do
    
            deallocate(triggers, stat=rc)
            if (rc /= 0) call displayDebug("Failed to deallocate triggers!")
        end if
    
        if (allocated(actions)) then
            do num = 1, size(actions)
                call actions(num)%dropActionList()
            end do
    
            deallocate(actions, stat=rc)
            if (rc /= 0) call displayDebug("Failed to deallocate actions!")
        end if
       
    end subroutine

    subroutine addNewTriggerGroup(tg)
        integer(1)                                    :: rc
        type(triggerGroup)                            :: tg           
        type(triggerGroup), dimension(:), allocatable :: temp
        if (printRoutineNames) call writeOutDebug("addNewTriggerGroup")

        if (allocated(triggers)) then
           allocate(temp(size(triggers) + 1), stat = rc) 
           if (rc /= 0) call displayDebug("Failed to allocate temp triggerGroup!")
        
           temp(1:size(triggers)) = triggers(1:size(triggers)) 
           call move_alloc(temp, triggers) 
        else
           allocate(triggers(1), stat = rc)     
           if (rc /= 0) call displayDebug("Failed to allocate the triggerGroup!")
        end if

        tg%deactiv = .FALSE.
        triggers(size(triggers)) = tg 

    end subroutine 

    subroutine addNewActionGroup(ag)
        integer(1)                                    :: rc
        type(actionGroup)                             :: ag           
        type(actionGroup), dimension(:), allocatable  :: temp
        if (printRoutineNames) call writeOutDebug("addNewActionGroup")

        if (allocated(actions)) then
           allocate(temp(size(actions) + 1), stat = rc) 
           if (rc /= 0) call displayDebug("Failed to allocate temp actionGroup!")
        
           temp(1:size(actions)) = actions(1:size(actions))
           call move_alloc(temp, actions) 
        else
           allocate(actions(1), stat = rc)     
           if (rc /= 0) call displayDebug("Failed to allocate the actionGroup!")
        end if

        actions(size(actions)) = ag 

    end subroutine

    subroutine triggerActionWindow(at, mapType)
       INTEGER                                            :: ITYPE, rc
       Integer(1)                                         :: at, maptype
       TYPE(WIN_MESSAGE)                                  :: MESSAGE
       logical                                            :: change
       if (printRoutineNames) call writeOutDebug("triggerActionWindow")

       actionOrTrigger = at

       do
         if (WInfoDialog(CurrentDialog) == 0) exit
         call sleep(1)
       end do 

       canKill         = .FALSE.

       CALL WDialogLoad(IDD_Triggers) 

88996  call SetTheFieldNames() 
       call WDialogPutString(IDF_Code, "")    

       if (actionOrTrigger == TRIGGER_MODE) then  
           if (allocated(triggerText)) then     
               call WDialogPutString(IDF_Code, triggerText)    
           end if 
       else 
           if (allocated(actionText)) then 
               call WDialogPutString(IDF_Code, actionText) 
           end if 
       end if

       do
          change   = .FALSE.
          CALL WDialogSelect(IDD_Triggers)
          CALL WDialogShow(ITYPE=Modal)     

          if (WinfoDialog(CurrentDialog) == IDD_Triggers) then 
              SELECT CASE (WinfoDialog(ExitButton))  
                  CASE(ExitField) 
                     EXIT
                  CASE(ID_TriggerOK)
                     EXIT   
                  CASE(ID_TriggerChange)
                     change = .TRUE.
                     EXIT   
                  case(ID_TriggerValidate)      
                     call compile(.TRUE., mapType)   
                  CASE(ID_TriggerImport)
                     call importText()
                  CASE(ID_TriggerExport)
                     call exportText()
                  END SELECT
              end if
       end do 

       if (actionOrTrigger == TRIGGER_MODE) then  
           call WDialogGetStringA(IDF_Code, triggerText) 
       else 
           call WDialogGetStringA(IDF_Code, actionText) 
       end if

       call compile(.FALSE., mapType) 

       if (change) then 
           actionOrTrigger = 1 - actionOrTrigger 
           goto 88996
       else
           canKill = .TRUE.  
       end if   

    END SUBROUTINE

    SUBROUTINE SetTheFieldNames()
       if (printRoutineNames) call writeOutDebug("SetTheFieldNames")

       if (actionOrTrigger == TRIGGER_MODE) then
           CALL WDialogTitle(getWordInCurrentLang("manageTriggers"))
           CALL WDialogPutString(ID_TriggerChange, getWordInCurrentLang("changeToActions"))  
       else 
           CALL WDialogTitle(getWordInCurrentLang("manageActions")) 
           CALL WDialogPutString(ID_TriggerChange, getWordInCurrentLang("changeToTriggers"))  
       end if 

       CALL WDialogPutString(ID_TriggerImport, getWordInCurrentLang("import")) 
       CALL WDialogPutString(ID_TriggerExport, getWordInCurrentLang("export")) 
       CALL WDialogPutString(ID_TriggerValidate, getWordInCurrentLang("validate")) 
       CALL WDialogPutString(ID_TriggerOK, getWordInCurrentLang("close")) 

    end SUBROUTINE


    SUBROUTINE triggerActionLoop()
        if (printRoutineNames) call writeOutDebug("triggerActionLoop")

        if (WinfoDialog(CurrentDialog) == IDD_TRIGGERS) then 

        end if

        if (canKill .EQV. .TRUE.) then 
            CALL WDialogUnLoad()

            canKill = .FALSE.
        end if

    END SUBROUTINE

    subroutine importText()
        character(MAX_PATH_LEN) :: fname
        character(:), allocatable :: text
        integer :: unit, rc, closeRc, L
        if (printRoutineNames) call writeOutDebug("importText")
    
        fname = FileDialog("", .FALSE., "txt ")
        if (fname == "") return
    
        open(newunit=unit, file=fname, status='old', action='read', &
             access='stream', form='unformatted', iostat=rc)
        if (rc /= 0) then
            call displayDebug("Failed to open text file for import!")
            return
        end if
    
        inquire(unit=unit, size=L, iostat=rc)
        if (rc == 0) then
            if (L < 0) then
                rc = 1
            else
                allocate(character(len=L) :: text, stat=rc)
                if (rc == 0 .and. L > 0) read(unit, iostat=rc) text
            end if
        end if
    
        close(unit, iostat=closeRc)
        if (rc /= 0 .or. closeRc /= 0) then
            call displayDebug("Failed to import text file!")
            return
        end if
    
        if (L == 0) then
            call WDialogPutString(IDF_Code, ' ')
        else
            call WDialogPutString(IDF_Code, text)
        end if
    end subroutine
    
    subroutine exportText()
        character(MAX_PATH_LEN)   :: fname
        character(:), allocatable :: text
        integer                   :: unit, rc, closeRc, L
        if (printRoutineNames) call writeOutDebug("exportText")
    
        fname = FileDialog("", .TRUE., "txt ")
        if (fname == "") return
       
        call WDialogGetStringA(IDF_Code, text)
        L = len(text)
    
        open(newunit=unit, file=fname, status='replace', action='write', &
             access='stream', form='unformatted', iostat=rc)

        if (rc /= 0) then
            call displayDebug("Failed to open text file for export!")
            return
        end if
    
        if (L > 0) write(unit, iostat=rc) text
        close(unit, iostat=closeRc)
    
        if (rc /= 0 .or. closeRc /= 0) then
            call displayDebug("Failed to export text file!")
        end if
    end subroutine

    subroutine compile(validate, mapType)
        logical                   :: validate
        character(:), allocatable :: txtT, txtA, errorText1, errorText2, errorText
        integer(1)                :: rc, maptype
        if (printRoutineNames) call writeOutDebug("compile")

        call removeTriggersAndActions()
        errorText      = ""
        errorText1     = ""
        errorText2     = ""

        if (validate) then
            call WDialogPutString(IDF_Errors, "")

            if (actionOrTrigger == TRIGGER_MODE) then
                call WDialogGetStringA(IDF_Code, txtT)
                txtA = actionText
            else
                call WDialogGetStringA(IDF_Code, txtA)
                txtT = triggerText
            end if
        else
            txtT = triggerText
            txtA = actionText
        end if

        call compileOnePart(ACTION_MODE , txtA, errorText1, mapType)

        if (allocated(errorText1)) then
            if (len_trim(errorText1) > 0) &
            errorText = "Actions:" // achar(13) // achar(10) // "----------------" // &
                         achar(13) // achar(10)  //  trim(errorText1) 

            deallocate(errorText1, stat = rc)  
            if (rc /= 0) call displayDebug("Failed to deallocate errorText!") 
        end if

        call compileOnePart(TRIGGER_MODE, txtT, errorText2, mapType)

        if (allocated(errorText2)) then
            if (len_trim(errorText2) > 0) then
                if (allocated(errorText)) then
                    if (len_trim(errorText) > 0) errorText = trim(errorText) // achar(13) // achar(10)
                end if

                errorText = trim(errorText) // achar(13) // achar(10) // "Triggers:" &
                          // achar(13) // achar(10) // "----------------" // &
                             achar(13) // achar(10) //  trim(errorText2) 

            end if

            deallocate(errorText2, stat = rc)  
            if (rc /= 0) call displayDebug("Failed to deallocate errorText!") 
        end if


        if (allocated(errorText )) then
            if (validate) then
                call WDialogPutString(IDF_Errors, errorText)
            else
                if (errorText /= "") then
                    call displayDebug("Errors during compilation! Check log.")
                    call writeOutDebug(errorText)
                end if
            end if
        else
            if (validate) then
                call WDialogPutString(IDF_Errors, "")
            end if
        end if

        if (allocated(txtT)) then
            deallocate(txtT, stat = rc)  
            if (rc /= 0) call displayDebug("Failed to deallocate txtT!") 
        end if

        if (allocated(txtA)) then
            deallocate(txtA, stat = rc)  
            if (rc /= 0) call displayDebug("Failed to deallocate txtA!")
        end if

        if (allocated(errorText )) then
            deallocate(errorText , stat = rc)  
            if (rc /= 0) call displayDebug("Failed to deallocate errorText!") 
        end if

    end subroutine


    subroutine compileOnePart(at, txt, errorText, mapType)
        type(triggerGroup)                       :: tempTriggerGroup
        type(actionGroup)                        :: tempActionGroup
        character(*)                             :: txt
        character(:), allocatable                :: group, noComments
        character(:), allocatable, intent(inout) :: errorText

        integer(8)                :: startInd, endInd, ind
        logical                   :: insideComment
        integer(2)                :: bracketLevel, groupNum
        integer(1)                :: rc, at, maptype
        if (printRoutineNames) call writeOutDebug("compileOnePart")

        startInd       = 1
        insideComment  = .FALSE.
        bracketLevel   = 0
        noComments     = ""

        do ind = 1, len_trim(txt), 1
            if (insideComment .EQV. .FALSE.) then
               if (escaped(txt, ind, paramsOpenChar, paramsCloseChar)) cycle 
               call changeBL(txt, bracketLevel, ind) 
            end if

            if (bracketLevel == 0) then
                if (txt(ind:ind) /= commentChar) cycle
            
                if (ind > 1) then
                    if (txt(ind-1:ind-1) == escapeChar) cycle
                end if
            
                if (insideComment) then
                    startInd = ind + 1
                else
                    noComments = noComments // txt(startInd:ind-1)
                end if
            
                insideComment = .not. insideComment
            end if
        end do
        
        if (.not. insideComment) then
            noComments = noComments // txt(startInd:len_trim(txt))
        end if

        bracketLevel = 0
        startInd     = 1
        groupNum     = 0

        call removeNewlines(noComments)

        do ind = 1, len_trim(noComments), 1
 
           if (escaped(noComments, ind, paramsOpenChar, paramsCloseChar)) cycle 
           call changeBL(noComments, bracketLevel, ind) 

           if (bracketLevel /= 0) cycle
    
           if (noComments(ind:ind) == closeActionChar) then
               group    = noComments(startInd:ind)  
               groupNum = groupNum + 1         

               if (at == TRIGGER_MODE) then 
                   call processGroupT(group, errorText, groupNum, mapType) 
               else
                   call processGroupA(group, errorText, groupNum, mapType) 
               end if 
                
               deallocate(group     , stat = rc)  
               if (rc /= 0) call displayDebug("Failed to deallocate group!") 

               startInd = ind + 1 
           end if

        end do
    
        if (bracketLevel /= 0) then
            call buildError(errorText, 0, 0, 0, "parenthesesNumberError", paramsCloseChar // " " // paramsCloseChar)
        end if    

        deallocate(noComments, stat = rc)  
        if (rc /= 0) call displayDebug("Failed to deallocate noComments!") 

    end subroutine

    subroutine changeBL(txt, bl, i)
        character(*)              :: txt
        integer(8)                :: i
        integer(2), intent(inout) :: bl 
        if (printRoutineNames) call writeOutDebug("changeBL")

        if (txt(i:i) == paramsOpenChar ) bl = bl + 1 
        if (txt(i:i) == paramsCloseChar) bl = bl - 1 

    end subroutine

    function escaped(txt, i, op1, op2) result(r)
        character(*)                :: txt, op1, op2
        logical                     :: r
        integer(8)                  :: i
        if (printRoutineNames) call writeOutDebug("escaped")

        r = .FALSE.

        if (txt(i:i) == op1 .OR. txt(i:i) == op2) then 
            if (i > 1) then
                if (txt(i-1 :i-1) == escapeChar) then
                    r = .TRUE.          
                    return
                end if
            end if 
        end if 

    end function

    subroutine processGroupT(txt, errorText, groupNum, mapType)
        character(:), allocatable, intent(in)    :: txt
        character(:), allocatable, intent(inout) :: errorText
        type(triggerGroup)                       :: tempTriggerGroup
        type(actionGroup)                        :: tempActionGroup

        integer(2), intent(in)                   :: groupNum 
        integer(8)                               :: ind, startInd, closeTriggerPos, counter
        integer(2)                               :: countTriggerCloser, bracketLevel 
        character(:), allocatable                :: triggerPart, actionPart
        integer(1)                               :: rc, mapType
        if (printRoutineNames) call writeOutDebug("processGroupT")

        countTriggerCloser         = 0 
        tempActionGroup%name       = ""

        bracketLevel               = 0
        closeTriggerPos            = 0

        do ind = 1, len_trim(txt), 1
           if (txt(ind:ind) == paramsOpenChar .OR. txt(ind:ind) == paramsCloseChar) then   
               if (escaped(txt, ind, paramsOpenChar, paramsCloseChar) .EQV. .FALSE.) call changeBL(txt, bracketLevel, ind)
           end if 

           if (bracketLevel /= 0) cycle

           if (txt(ind:ind) == closeTriggerChar) then    
               if (escaped(txt, ind, closeTriggerChar, closeTriggerChar)) cycle 

               countTriggerCloser = countTriggerCloser + 1     
               if (countTriggerCloser > 1) exit     
               closeTriggerPos = ind 
           end if     
        end do     

        select case(countTriggerCloser)
        case(0)
            call buildError(errorText, groupNum, 0, 0, "noTriggerCloserFound", closeTriggerChar)
            return
        case(2)
            call buildError(errorText, groupNum, 0, 0, "tooManyTriggerClosersFound", closeTriggerChar)
            return
        end select

        if (errorText == "") then
            triggerPart = txt(1:closeTriggerPos - 1)
            actionPart  = txt(closeTriggerPos + 1:len_trim(txt) - 1)
            
            call processTriggers(triggerPart, errorText, groupNum, tempTriggerGroup, mapType)
    
            if (errorText == "") then
                if (allocated(tempTriggerGroup%triggerList) .EQV. .FALSE.) then         
                    call buildError(errorText, groupNum, 0, 0, "triggerListEmpty", "")
                else    
                    if (size(tempTriggerGroup%triggerList) == 0) then
                        call buildError(errorText, groupNum, 0, 0, "triggerListEmpty", "")
                    end if
                end if
            end if
        
            if (errorText == "") then
                call processActions( actionPart , errorText, groupNum, tempActionGroup, .TRUE., mapType)
            end if

            if (errorText == "") then
                if (allocated(tempActionGroup%actionList) .EQV. .FALSE.) then         
                    call buildError(errorText, groupNum, 0, 0, "actionListEmpty", "")
                else    
                    if (size(tempActionGroup%actionList) == 0) then
                        call buildError(errorText, groupNum, 0, 0, "actionListEmpty", "")
                    else        
                        if (allocated(tempTriggerGroup%actions)) then
                            deallocate(tempTriggerGroup%actions, stat = RC)
                            if ( rc /= 0 ) call displayDebug("Failed to deallocate tempTriggerGroup Actions!")
                        end if    

                        counter = 0
                        do ind = 1, size(tempActionGroup%actionList), 1
                           if (tempActionGroup%actionList(ind)%typ == ACTION_TYPE_CALL) counter = counter + 1 
                        end do                        

                        allocate(tempTriggerGroup%actions(counter), stat = RC)

                        if ( rc /= 0 ) call displayDebug("Failed to allocate tempTriggerGroup Actions!")
                        counter = 0

                        tempTriggerGroup%oneTime = .FALSE. 
                        tempTriggerGroup%deactiv = .FALSE. 

                        do ind = 1, size(tempActionGroup%actionList), 1
                           select case(tempActionGroup%actionList(ind)%typ)
                           case(ACTION_TYPE_CALL)
                               counter = counter + 1 
                               tempTriggerGroup%actions(counter) = tempActionGroup%actionList(ind)%paramList(1)%getAsChar() 
                           case(ACTION_TYPE_DEACTIVATE) 
                               tempTriggerGroup%oneTime = .TRUE. 
                           end select 
                        end do
                    end if
                end if
            end if

        end if

        if (errorText == "") call addNewTriggerGroup(tempTriggerGroup)

        call tempTriggerGroup%dropTriggerList()
    end subroutine

    subroutine processTriggers(txt, errorText, groupNum, tempTriggerGroup, mapType)
        character(:), allocatable, intent(in)    :: txt
        character(:), allocatable, intent(inout) :: errorText
        type(triggerGroup), intent(inout)        :: tempTriggerGroup
        type(trigger)                            :: tempTrigger
        integer(2), intent(in)                   :: groupNum 

        integer(2)                               :: actionNum, bracketLevel, countOpen, countClose  
        integer(8)                               :: ind, startInd
        integer(1)                               :: rc, ind2, mapType
        logical                                  :: OR
        character(:), allocatable                :: statementText
        type(stStruct)                           :: statementStruct
        if (printRoutineNames) call writeOutDebug("processTriggers")

        actionNum    = 0
        startInd     = 1    

        do
            if (startInd >= len_trim(txt)) exit
            countOpen     = 0
            countClose    = 0
            statementText = ""
            bracketLevel  = 0

            do ind = startInd, len_trim(txt), 1
               if (txt(ind:ind) == paramsOpenChar .OR. txt(ind:ind) == paramsCloseChar) then      
                   if (escaped(txt, ind, paramsOpenChar, paramsCloseChar) .EQV. .FALSE.) then  
                       call changeBL(txt, bracketLevel, ind) 

                       if (txt(ind:ind) == paramsOpenChar  .AND. bracketLevel == 1) countOpen  = countOpen  + 1 
                       if (txt(ind:ind) == paramsCloseChar .AND. bracketLevel  < 1) countClose = countClose + 1 
                   end if
               end if 

               OR = .FALSE. 

               if (bracketLevel /= 0) cycle

               if (ind < len_trim(txt)) then 
                   if (txt(ind:ind) /= delimiterNormChar .AND. txt(ind:ind) /= delimiterOrChar) cycle      
                   if (escaped(txt, ind, delimiterNormChar , delimiterOrChar)) cycle

                   if (txt(ind:ind) == delimiterOrChar) OR = .TRUE.
               end if 

               actionNum = actionNum + 1 

               if (countOpen == countClose .AND. countClose < 2) then 
                   if (txt(ind:ind) == delimiterNormChar .OR. txt(ind:ind) == delimiterOrChar) then
                       statementText = txt(startInd:ind - 1)
                   else 
                       statementText = txt(startInd:ind)
                   end if

                   call fetchStatement(trim(adjustl(statementText)), statementStruct, errorText, groupNum, actionNum, TRIGGER_MODE, maptype) 

                   if (errorText == "") then
                       call statement2Trigger(statementStruct, tempTrigger, OR) 
                       if (errorText == "") call tempTriggerGroup%addNewTrigger(tempTrigger)

                       if (allocated(tempTrigger%paramList)) then
                           deallocate(tempTrigger%paramList, stat = rc) 
                           if (rc /= 0) call displayDebug("Failed to deallocate tempTrigger!") 
                       end if     
                   end if  

                   deallocate(statementText, stat = rc) 
                   do ind2 = 1, NUMBER_OF_STATEMENTPARAMS, 1
                      if (allocated(statementStruct%params(ind2)%str)) then  
                          deallocate(statementStruct%params(ind2)%str, stat = rc) 
                          if (rc /= 0) call displayDebug("Failed to deallocate statementStruct's param!") 
                      end if  
                   end do  

               else 
                   call buildError(errorText, groupNum, actionNum, 0, "parenthesesNumberError", paramsCloseChar // " " // paramsCloseChar)
               end if  

               startInd = ind + 1 
               exit
            end do
        end do        

    end subroutine

    subroutine statement2Trigger(statementStruct, tempTrigger, OR)
        type(stStruct), intent(in)    :: statementStruct
        type(trigger) , intent(inout) :: tempTrigger
        logical                       :: OR
        integer(2)                    :: ind
        integer(1)                    :: ind2, rc
        integer(1), dimension(3)      :: typs
        if (printRoutineNames) call writeOutDebug("statement2Trigger")

        tempTrigger%typ     = 0
        tempTrigger%OR      = OR

        do ind = 1, size(commandList), 1
           if (commandList(ind)%name == statementStruct%command) then
               select case(statementStruct%command)
               case("startMap")
                     tempTrigger%typ = TRIGGER_TYPE_STARTMAP
               case("ifValue")
                     tempTrigger%typ = TRIGGER_TYPE_IFVALUE
               case("enter")
                     tempTrigger%typ = TRIGGER_TYPE_ENTER
               case("elapsedTime")
                     tempTrigger%typ = TRIGGER_TYPE_ELAPSEDTIME
               case("always")
                     tempTrigger%typ = TRIGGER_TYPE_ALWAYS
               case("never")
                     tempTrigger%typ = TRIGGER_TYPE_NEVER
               case("every")
                     tempTrigger%typ = TRIGGER_TYPE_EVERY
               case("distance")
                     tempTrigger%typ = TRIGGER_TYPE_DISTANCE
               case("pressed")
                     tempTrigger%typ = TRIGGER_TYPE_PRESS
               end select     

               if (allocated(commandList(ind)%paramTypes)) then
                   allocate(tempTrigger%paramList(size(commandList(ind)%paramTypes)), stat = rc) 
                   if (rc /= 0) call displayDebug("Failed to allocate tempTrigger's paramList!") 

                   do ind2 = 1, size(commandList(ind)%paramTypes), 1 

                      if (commandList(ind)%paramTypes(ind2) == VAR_NULL) then
                          typs= getTyps(statementStruct%params(ind2)%str, .FALSE.)
                          if (typs(3) == TYPE_VARIABLE) typs(1) = VAR_CHAR  
                      else
                          typs(1) = commandList(ind)%paramTypes(ind2)  
                          typs(2) = commandList(ind)%paramDetails(ind2)  
                      end if     

                      select case(typs(1))
                      case(VAR_INT) 
                           if (typs(2) == TYPE_EMPTY) then   
                               call tempTrigger%paramList(ind2)%setAsInt(strToNum(statementStruct%params(ind2)%str))
                               tempTrigger%paramList(ind2)%bool = .FALSE.      
                           else 
                               if (boolToIntStr(statementStruct%params(ind2)%str) == "T") then
                                   call tempTrigger%paramList(ind2)%setAsInt(1)
                               else 
                                   call tempTrigger%paramList(ind2)%setAsInt(0)
                               end if 
                               tempTrigger%paramList(ind2)%bool = .TRUE.      

                           end if 
                      case (VAR_CHAR)  
                           call tempTrigger%paramList(ind2)%setAsChar(statementStruct%params(ind2)%str)     

                      case (VAR_NULL)  
                           call displayDebug("Type for " // statementStruct%params(ind2)%str // " is null!") 
                      end select  
                   end do 
               end if   

               return 
           end if 
        end do

    end subroutine

    subroutine statement2Action(statementStruct, tempAction)
        type(stStruct), intent(in)    :: statementStruct
        type(action)  , intent(inout) :: tempAction
        integer(2)                    :: ind
        integer(1)                    :: ind2, rc
        integer(1), dimension(3)      :: typs
        if (printRoutineNames) call writeOutDebug("statement2Action")

        tempAction%typ = 0

        do ind = 1, size(commandList), 1
           if (commandList(ind)%name == statementStruct%command) then
               select case(statementStruct%command)
               case("call")
                     tempAction%typ = ACTION_TYPE_CALL
               case("name")
                     tempAction%typ = ACTION_TYPE_NAME
               case("spawnPlayer")
                     tempAction%typ = ACTION_TYPE_SPAWNPLAYER
               case("addFollower")
                     tempAction%typ = ACTION_TYPE_ADDFOLLOWER
               case("setValue")
                     tempAction%typ = ACTION_TYPE_SETVALUE
               case("math")
                     tempAction%typ = ACTION_TYPE_MATH
               case("displayDebug")
                     tempAction%typ = ACTION_TYPE_DEBUG
               case("disableArea")
                     tempAction%typ = ACTION_TYPE_DISABLEAREA
               case("pause")
                     tempAction%typ = ACTION_TYPE_PAUSE
               case("deactivate")
                     tempAction%typ = ACTION_TYPE_DEACTIVATE
               case("wait")
                     tempAction%typ = ACTION_TYPE_WAIT
               case("text")
                     tempAction%typ = ACTION_TYPE_TEXT
               case("ava")
                     tempAction%typ = ACTION_TYPE_AVA
               case("delAva")
                     tempAction%typ = ACTION_TYPE_DELAVA
               case("night")
                     tempAction%typ = ACTION_TYPE_NIGHT
               case("rain")
                     tempAction%typ = ACTION_TYPE_RAIN
               case("haarp")
                     tempAction%typ = ACTION_TYPE_CLEARW
               case("flash")
                     tempAction%typ = ACTION_TYPE_FLASH
               case("lookAt")
                     tempAction%typ = ACTION_TYPE_LOOKAT
               case("look")
                     tempAction%typ = ACTION_TYPE_LOOK
               end select    

               if (allocated(commandList(ind)%paramTypes)) then
                   allocate(tempAction%paramList(size(commandList(ind)%paramTypes)), stat = rc) 
                   if (rc /= 0) call displayDebug("Failed to allocate tempTrigger's paramList!") 

                   do ind2 = 1, size(commandList(ind)%paramTypes), 1 

                      if (commandList(ind)%paramTypes(ind2) == VAR_NULL) then
                          typs= getTyps(statementStruct%params(ind2)%str, .FALSE.)
                          if (typs(3) == TYPE_VARIABLE) typs(1) = VAR_CHAR  
                      else
                          typs(1) = commandList(ind)%paramTypes(ind2)  
                          typs(2) = commandList(ind)%paramDetails(ind2)  
                      end if    

                      select case(typs(1))
                      case(VAR_INT)    
                           if (typs(2) == TYPE_EMPTY) then   
                               call tempAction%paramList(ind2)%setAsInt(strToNum(statementStruct%params(ind2)%str))
                               tempAction%paramList(ind2)%bool = .FALSE.      
                           else 
                               if (boolToIntStr(statementStruct%params(ind2)%str) == "T") then
                                   call tempAction%paramList(ind2)%setAsInt(1)
                               else 
                                   call tempAction%paramList(ind2)%setAsInt(0)
                               end if 
                               tempAction%paramList(ind2)%bool = .TRUE.      

                           end if    

                      case (VAR_CHAR)
                           call tempAction%paramList(ind2)%setAsChar(statementStruct%params(ind2)%str)     
            
                      case (VAR_NULL)  
                           call displayDebug("Type for " // statementStruct%params(ind2)%str // " is null!") 
                      end select  
                   end do 
               end if   

               return 
           end if 
        end do

    end subroutine

    subroutine processActions(txt, errorText, groupNum, tempActionGroup, callOnly, mapType)
        character(*)                             :: txt
        character(:), allocatable, intent(inout) :: errorText
        type(actionGroup), intent(inout)         :: tempActionGroup
        type(action)                             :: tempAction
        integer(2), intent(in)                   :: groupNum 

        integer(2)                               :: actionNum, bracketLevel, countOpen, countClose  
        integer(8)                               :: ind, startInd
        integer(1)                               :: rc, ind2, m, mapType 
        character(:), allocatable                :: statementText
        type(stStruct)                           :: statementStruct
        logical                                  :: callOnly
        if (printRoutineNames) call writeOutDebug("processActions")

        actionNum    = 0
        startInd     = 1    

        do
            if (startInd >= len_trim(txt)) exit
            countOpen     = 0
            countClose    = 0
            statementText = ""
            bracketLevel  = 0

            do ind = startInd, len_trim(txt), 1
               if (txt(ind:ind) == paramsOpenChar .OR. txt(ind:ind) == paramsCloseChar) then      
                   if (escaped(txt, ind, paramsOpenChar, paramsCloseChar) .EQV. .FALSE.) then  
                       call changeBL(txt, bracketLevel, ind) 

                       if (txt(ind:ind) == paramsOpenChar  .AND. bracketLevel == 1) countOpen  = countOpen  + 1 
                       if (txt(ind:ind) == paramsCloseChar .AND. bracketLevel  < 1) countClose = countClose + 1 
                   end if
               end if 

               if (bracketLevel /= 0) cycle

               if (ind < len_trim(txt)) then 
                   if (txt(ind:ind) /= delimiterNormChar) cycle      
                   if (escaped(txt, ind, delimiterNormChar , delimiterNormChar)) cycle
               end if 

               actionNum = actionNum + 1 

               if (countOpen == countClose .AND. countClose < 2) then 
                   if (txt(ind:ind) == delimiterNormChar) then
                       statementText = txt(startInd:ind - 1)
                   else 
                       statementText = txt(startInd:ind)
                   end if
                     
                   call fetchStatement(trim(adjustl(statementText)), statementStruct, errorText, groupNum, actionNum, ACTION_MODE, maptype) 

                    if (errorText == "") then
                        if (actionAllowedInTrigger(statementStruct%command) .NEQV. callOnly) then
                            if (callOnly) then
                                call buildError(errorText, groupNum, actionNum, 0, &
                                    "inTriggersNotAllowed", statementStruct%command)
                            else
                                call buildError(errorText, groupNum, actionNum, 0, &
                                    "inActionsNotAllowed", statementStruct%command)
                            end if
                        end if
                    end if

                   if (errorText == "") then
                       call statement2Action(statementStruct, tempAction) 
                       if (errorText == "") call tempActionGroup%addNewAction(tempAction)

                       if (allocated(tempAction%paramList)) then
                           deallocate(tempAction%paramList, stat = rc) 
                           if (rc /= 0) call displayDebug("Failed to deallocate tempAction!") 
                       end if     

                   end if  

                   deallocate(statementText, stat = rc) 
                   do ind2 = 1, NUMBER_OF_STATEMENTPARAMS, 1
                      if (allocated(statementStruct%params(ind2)%str)) then  
                          deallocate(statementStruct%params(ind2)%str, stat = rc) 
                          if (rc /= 0) call displayDebug("Failed to deallocate statementStruct's param!") 
                      end if  
                   end do  

               else 
                   call buildError(errorText, groupNum, actionNum, 0, "parenthesesNumberError", paramsCloseChar // " " // paramsCloseChar)
               end if  

               startInd = ind + 1 
               exit 
            end do
        end do        

    end subroutine

    function actionAllowedInTrigger(c) result(r)
        character(*)                :: c
        logical                     :: r
        
        if (c == "call" .OR. c == "deactivate") then
            r = .TRUE.
        else
            r = .FALSE.
        end if

    end function

    subroutine fetchStatement(statementText, statementStruct, errorText, groupNum, actionNum, at, maptype)
        character(*)                             :: statementText
        type(stStruct), intent(out)              :: statementStruct
        integer(8)                               :: ind, openP, closeP, starting, ending
        integer(8), &
        dimension(NUMBER_OF_STATEMENTPARAMS)     :: commas
        character(:), allocatable, intent(inout) :: errorText      
        integer(1)                               :: commaNum
        integer(2)                               :: actionNum, groupNum
        integer(1)                               :: at, maptype
        if (printRoutineNames) call writeOutDebug("fetchStatement")

        statementStruct%command = ""

        do ind = 1, NUMBER_OF_STATEMENTPARAMS, 1
           statementStruct%params(ind)%str = "" 
        end do

        openP    = 0
        closeP   = 0
        commas   = 0
        commaNum = 0

        do ind = 1, len_trim(statementText), 1
           if (openP == 0 .AND. statementText(ind:ind) == paramsOpenChar) then
               if (escaped(statementText, ind, paramsOpenChar, paramsOpenChar) .EQV. .FALSE.) then  
                   openP = ind  
                   cycle
               end if
           end if
   
           if (statementText(ind:ind) == paramsCloseChar) then
               if (escaped(statementText, ind, paramsCloseChar, paramsCloseChar) .EQV. .FALSE.) then  
                   closeP = ind 
                   cycle
               end if   
           end if 
    
           if (openP > 0 .AND. statementText(ind:ind) == delimiterNormChar) then
              if (escaped(statementText, ind, delimiterNormChar, delimiterNormChar) .EQV. .FALSE.) then  
                  commaNum = commaNum + 1 
                
                  if (commaNum >= NUMBER_OF_STATEMENTPARAMS) then
                      call buildError(errorText, groupNum, actionNum, 0, "tooManyParams", delimiterNormChar)
                  else  
                      commas(commaNum) = ind     
                  end if  
              end if  
           end if  
        end do

        if (openP /= 0) then
            statementStruct%command = trim(adjustl(removeEscapes(statementText(1:openP - 1))))

            do ind = 1, NUMBER_OF_STATEMENTPARAMS, 1
               if      (ind == 1) then
                        starting = openP           + 1
                        if (commas(ind) == 0) then
                            ending = closeP        - 1       
                        else
                            ending = commas(ind)   - 1
                        end if
               else if (ind == NUMBER_OF_STATEMENTPARAMS) then
                        starting = commas(ind - 1) + 1
                        ending   = closeP          - 1

               else  
                        starting = commas(ind - 1) + 1

                        if (commas(ind) == 0) then
                            ending = closeP        - 1       
                        else
                            ending = commas(ind)   - 1
                        end if
               end if
  
               if (starting == 1) exit 

               statementStruct%params(ind)%str = &
                   trim(adjustl(removeEscapes(statementText(starting:ending))))                    
            end do

        else     
            statementStruct%command = trim(adjustl(statementText))
        end if

        call checkStatement(statementStruct, errorText, groupNum, actionNum, at, maptype)

    end subroutine

    function boolToIntStr(c) result(r)
        character(*)              :: c    
        character(:), allocatable :: r
        if (printRoutineNames) call writeOutDebug("boolToIntStr")

        r = trim(adjustl(c))

        if (r == "T" .OR. r == "True"  .OR. r == "TRUE" ) r = "T" 
        if (r == "F" .OR. r == "False" .OR. r == "FALSE") r = "F" 

    end function

    function removeEscapes(txt) result(r)
        character(*), intent(in)  :: txt
        character(:), allocatable :: r
        character(len(txt))       :: buffer
        character(*), parameter   :: escapable = commentChar // closeTriggerChar // &
            closeActionChar // delimiterNormChar // delimiterOrChar // &
            paramsOpenChar // paramsCloseChar
        integer(4)                :: ind, outPos, textLen
        if (printRoutineNames) call writeOutDebug("removeEscapes")
    
        textLen = len(txt)
        ind = 1
        outPos = 0
    
        do while (ind <= textLen)
            if (txt(ind:ind) == escapeChar .and. ind < textLen) then
                if (scan(escapable, txt(ind+1:ind+1)) /= 0) ind = ind + 1
            end if
    
            outPos = outPos + 1
            buffer(outPos:outPos) = txt(ind:ind)
            ind = ind + 1
        end do
    
        r = buffer(:outPos)
    end function

    subroutine checkStatement(statementStruct, errorText, groupNum, actionNum, at, maptype)
        type(stStruct), intent(inout)            :: statementStruct
        integer(2)                               :: ind
        character(:), allocatable, intent(inout) :: errorText      
        integer(2)                               :: actionNum, groupNum
        integer(1)                               :: at, num, c, maptype    
        if (printRoutineNames) call writeOutDebug("checkStatement")

        do ind = 1, size(commandList), 1 
           if (commandList(ind)%name == statementStruct%command) then
               if (mapType > 0) then
                   if (commandList(ind)%allowedMapType(maptype) .EQV. .FALSE.) then
                       call buildError(errorText, groupNum, actionNum, 0, "commandNotAllowedOnMapType", statementStruct%command)
                       return 
                   end if 
               end if 

               if (commandList(ind)%allowedMode /= at) then 
                   if (at == TRIGGER_MODE) then
                       call buildError(errorText, groupNum, actionNum, 0, "CommandNotAllowedForTriggers", statementStruct%command)
                   else
                       call buildError(errorText, groupNum, actionNum, 0, "CommandNotAllowedForActions", statementStruct%command)
                   end if  
               else 
                   c = 0 
                    
                   do num = 1, NUMBER_OF_STATEMENTPARAMS, 1 
                      if (statementStruct%params(num)%str /= "") c = c + 1  
                   end do 
                    
                   if (allocated(commandList(ind)%paramTypes)) then 
                       if      (size(commandList(ind)%paramTypes) > c) then
                          call buildError(errorText, groupNum, actionNum, 0, "notEnoughParams", delimiterNormChar)
                       else if (size(commandList(ind)%paramTypes) < c) then
                          call buildError(errorText, groupNum, actionNum, 0, "tooManyParams", delimiterNormChar)
                       else
                           do num = 1, c, 1 
                              call resolveConstant(statementStruct%params(num)%str, &
                                                   commandList(ind)%constantBindings(num))

                              call checkParam(statementStruct%params(num)%str,    &
                                              commandList(ind)%paramTypes(num),   &
                                              commandList(ind)%paramDetails(num), &
                                              errorText, groupNum, actionNum, num)  
                           end do 

                           if ((statementStruct%command == "math"            .OR.& 
                                statementStruct%command == "ifValue"          &
                               ) .AND. errorText == "") then
                               call extraCheck(errorText, statementStruct, actionNum, groupNum)
                           end if 
                       end if 
                   else 
                       if (c > 0) call buildError(errorText, groupNum, actionNum, 0, "tooManyParams", delimiterNormChar)
                   end if 

               end if 

               return
           end if 
        end do

        call buildError(errorText, groupNum, actionNum, 0, "commandNotFound", statementStruct%command)

    end subroutine

    subroutine resolveConstant(txt, groupInd)
        character(:), allocatable, intent(inout) :: txt
        integer(1), intent(in)                  :: groupInd
        integer(8)                              :: ind
        if (printRoutineNames) call writeOutDebug("resolveConstant")
    
        if (groupInd < 1) return
        if (groupInd > size(bindings)) return
    
        if (.not. allocated(bindings(groupInd)%keyValues)) return
    
        do ind = 1, size(bindings(groupInd)%keyValues)
    
            if (txt == bindings(groupInd)%keyValues(ind)%key) then
                txt = bindings(groupInd)%keyValues(ind)%val
                return
            end if
    
        end do
    
    end subroutine

    subroutine extraCheck(errorText, statementStruct, actionNum, groupNum)
        character(:)  , allocatable, intent(inout)         :: errorText      
        type(stStruct), intent(in)                         :: statementStruct
        logical                                            :: onlyIntAlloved
        integer(2)                                         :: actionNum, groupNum
        integer(1), dimension(:), allocatable              :: checkThese
        integer(1)                                         :: rc, num, typ, nnnum
        integer(1), dimension(3)                           :: currTyps
        if (printRoutineNames) call writeOutDebug("extraCheck")

        onlyIntAlloved = .FALSE.

        select case(statementStruct%command)
        case("ifValue")
             if (trim(adjustl(statementStruct%params(2)%str)) == largerThan      .OR. &
                 trim(adjustl(statementStruct%params(2)%str)) == largerOrEqual   .OR. &
                 trim(adjustl(statementStruct%params(2)%str)) == smallerThan     .OR. &
                 trim(adjustl(statementStruct%params(2)%str)) == smallerOrEqual) onlyIntAlloved = .TRUE.

             allocate(checkThese(2), stat = rc)
             if (rc /= 0) call displayDebug("Failed to allocate list of indexes to check!")

             checkthese = (/ 1, 3 /)
        case("math")
             onlyIntAlloved = .TRUE.
             allocate(checkThese(2), stat = rc)
             if (rc /= 0) call displayDebug("Failed to allocate list of indexes to check!")
             checkthese = (/ 1, 3 /)

        end select

        typ   = VAR_NULL
        nnnum = 0

        do num = 1, size(checkThese), 1
           currTyps = getTyps(statementStruct%params(checkThese(num))%str, .FALSE.) 

           !call displayDebug(statementStruct%params(checkThese(num))%str)
           !call displayDebugNum(currTyps(1))  
           !call displayDebugNum(currTyps(2))  
           !call displayDebugNum(currTyps(3))  

           if (currTyps(1) == VAR_NULL) cycle 

           if   (currTyps(1) /= VAR_INT .AND. (onlyIntAlloved)) then
                 call buildError(errorText, groupNum, actionNum, checkThese(num), &
                                "paramNotSuitable", statementStruct%params(checkThese(num))%str)
                 exit 
           end if   
        
           if (typ == VAR_NULL) then
               typ   = currTyps(2) 
               nnnum = num 
           else
               if (currTyps(2) /= typ) then  
                   call buildError(errorText, groupNum, actionNum, checkThese(num), &
                                  "paramsNotCompatible", statementStruct%params(checkThese(nnnum))%str  // " " // statementStruct%params(checkThese(num))%str)
                   exit 
               end if 
           end if  

        end do

        if (allocated(checkThese)) then
            deallocate(checkThese, stat = rc)
            if (rc /= 0)  call displayDebug("Failed to deallocate list of indexes to check!")
        end if        

    end subroutine
    
    function getTyps(param, ingame) result(typs)
        integer(1), dimension(3)                :: typs        
        character(*)                            :: param
        character(:), allocatable               :: temp
        type(MapVar), dimension(:), allocatable :: list
        integer(1)                              :: rc
        integer(4)                              :: num
        logical                                 :: ingame
        if (printRoutineNames) call writeOutDebug("getTyps")

        typs = VAR_NULL

        temp = boolToIntStr(param)
        if (temp == "T" .OR. temp == "F") then
            typs(1) = VAR_INT
            typs(2) = TYPE_BOOL 
            return
        end if
        
        if (isNum(param, .TRUE.)) then
            typs(1) = VAR_INT
            typs(2) = TYPE_EMPTY    
            return
        end if

        if (ingame) then
            allocate(list(size(mapVars)), stat = rc)
            if (rc /= 0) call displayDebug("Failed to allocate mapVar list copy!")

            list = mapVars
        else    
            call fetchAllSetVarsToMapVars(list)
            !call displayDebugNumTxt("Num of Variables: ", size(list))    

        end if    

        if (allocated(list)) then
            !call displayDebug("param: " // param)
            do num = 1, size(list), 1
               !call displayDebug("name: " // list(num)%name)

               if (list(num)%name == param) then 
                   typs(1) = list(num)%var%typ
                   typs(2) = TYPE_EMPTY 
    
                   if (list(num)%var%typ == VAR_INT) then
                       if (list(num)%var%bool) typs(2) = TYPE_BOOL 
                   end if      
                   
                   typs(3) = TYPE_VARIABLE  

                   !call displayDebug(list(num)%name) 
                   !call displayDebugNum(typs(1)) 
                   !call displayDebugNum(typs(2)) 
                   !call displayDebugNum(typs(3)) 

                   return 
               end if 
            end do
        end if

        typs(1) = VAR_CHAR

        if (typs(2) == TYPE_EMPTY) typs(2) = typs(1)

        if (allocated(temp)) then
            deallocate(temp, stat = rc)
            if (rc /= 0) call displayDebug("Failed to deallocate temp!")
        end if

        if (allocated(list)) then
            deallocate(list, stat = rc)
            if (rc /= 0) call displayDebug("Failed to deallocate list!")
        end if


    end function

    subroutine checkParam(paramStr, paramType, paramDetail, errorText, groupNum, actionNum, paramNum)
        character(*)                                       :: paramStr
        integer(1)                                         :: paramType, paramDetail, rc, paramNum
        character(:), allocatable, intent(inout)           :: errorText      
        integer(2)                                         :: actionNum, groupNum
        character(NAME_MAX_LEN), dimension(:), allocatable :: list, list1, list2        
        integer                                            :: ind
        logical                                            :: found, skip
        character(:), allocatable                          :: bool
        if (printRoutineNames) call writeOutDebug("checkParam")

        select case(paramType)
        case(VAR_INT)    
             bool = boolToIntStr(paramStr)  

             if ((isNum(paramStr, .TRUE.) .EQV. .FALSE.) .AND. bool /= "F" .AND. bool /= "T") then   
                 call buildError(errorText, groupNum, actionNum, paramNum, "paramNotNumeric", paramStr)
                 return
             end if   

             select case(paramDetail)   
             case(TYPE_BOOL)   
                  if (bool /= "T" .AND. bool /= "F") then  
                      call buildError(errorText, groupNum, actionNum, paramNum, "paramNotBool", paramStr)
                      return
                  end if  
             !case default           

             end select

             deallocate(bool, stat = rc)   
        case default
             skip = .FALSE.   

             select case(paramDetail) 
             case(TYPE_ACTION, TYPE_AREA, TYPE_PLAYER_SPAWNER, TYPE_TIA)
                  call collectNames(list, paramDetail, .FALSE.)
             case(TYPE_TRIGGERABLE, TYPE_LOOKER)
                  call collectNames(list1, paramDetail, .FALSE.)
                  call collectNames(list2, paramDetail, .TRUE. )

                  if (allocated(list1) .AND. allocated(list2)) then
                      allocate(list(size(list1) + size(list2)), stat = rc)
                        
                      if (rc /= 0) then
                          call displayDebug("Failed to allocate merged list!")
                          return
                      end if
                        
                      list(1:size(list1))  = list1
                      list(size(list1)+1:) = list2
                  else if (allocated(list1)) then
                      allocate(list(size(list1)), stat = rc)
                        
                      if (rc /= 0) then
                          call displayDebug("Failed to allocate list as list1!")
                          return
                      end if

                      list = list1
                  else if (allocated(list2)) then
                      allocate(list(size(list2)), stat = rc)
                        
                      if (rc /= 0) then
                          call displayDebug("Failed to allocate list as list2!")
                          return
                      end if
  
                      list = list2
                  else
                      allocate(list(0))
                  end if

                  if (allocated(list1)) then
                      deallocate(list1, stat = rc)
                      if (rc /= 0) call displayDebug("Failed to deallocate list1 of collected names!")
                  end if      

                  if (allocated(list2)) then
                      deallocate(list2, stat = rc)
                      if (rc /= 0) call displayDebug("Failed to deallocate list2 of collected names!")
                  end if      

                  !do ind = 1, size(list), 1
                  !   call writeOutDebug(list(ind)) 
                  !end do    

             case(TYPE_PLAYER_MAP, TYPE_FOLLOWER_MAP)
                  call collectNames(list, paramDetail, .TRUE. )
             case(TYPE_COMPARE)
                  if (trim(adjustl(paramStr)) == equal           .OR. &
                      trim(adjustl(paramStr)) == notEqual        .OR. &
                      trim(adjustl(paramStr)) == largerThan      .OR. &
                      trim(adjustl(paramStr)) == largerOrEqual   .OR. &
                      trim(adjustl(paramStr)) == smallerThan     .OR. &
                      trim(adjustl(paramStr)) == smallerOrEqual) return   
                  skip = .TRUE.  
                  call buildError(errorText, groupNum, actionNum, paramNum, "paramIsNotCompare", paramStr)

             case(TYPE_ARITHMETIC)   
                  if (trim(adjustl(paramStr)) == add             .OR. &
                      trim(adjustl(paramStr)) == minus           .OR. & 
                      trim(adjustl(paramStr)) == multi           .OR. & 
                      trim(adjustl(paramStr)) == divide          .OR. & 
                      trim(adjustl(paramStr)) == modul           .OR. & 
                      trim(adjustl(paramStr)) == power           .OR. & 
                      trim(adjustl(paramStr)) == root           ) return 
                  skip = .TRUE.  
                  call buildError(errorText, groupNum, actionNum, paramNum, "paramIsNotArithmetic", paramStr)

             case default
                  skip = .TRUE.  
             end select

             if (skip .EQV. .FALSE.) then
                 found = .FALSE.
    
                 if (allocated(list)) then
                     do ind = 1, size(list), 1
                        if (trim(adjustl(paramStr)) == trim(adjustl(list(ind)))) then
                            found = .TRUE.
                            exit
                        end if    
                     end do
                 end if
   
                 if (found .EQV..FALSE.) then
                     call buildError(errorText, groupNum, actionNum, paramNum, "paramNotSuitable", paramStr)
                 end if
             end if   

             if (allocated(list)) then
               deallocate(list, stat = rc)   
                 if (rc /= 0) call displayDebug("Failed to deallocate list of collected names!")
             end if

        end select

    end subroutine 

    subroutine collectNames(list, typ, new)
        integer(1)                                         :: rc, typ
        character(NAME_MAX_LEN), dimension(:), allocatable :: list
        logical                                            :: new
        if (printRoutineNames) call writeOutDebug("collectNames")
        
        if (allocated(list)) then
          deallocate(list, stat = rc)   
            if (rc /= 0) call displayDebug("Failed to deallocate list of collected names!")
        end if 

        if (new) then
            call getGameObjNamesByType(list, typ)
        else
            select case(typ)
            case(TYPE_ACTION)
                 call getAllActionNames(list) 
            case(TYPE_VARIABLE)
                 call getAllVariableNames(list, .FALSE.) 
            case(TYPE_AREA)
                 call getAreaNames(list) 
            case(TYPE_TIA)
                 call collectTiaNames(list) 
            case default
                 call getSpritePozNamesByType(list, typ)
            end select

        end if    

    end subroutine

    subroutine getAllActionNames(list)
        integer(1)                                         :: rc
        character(NAME_MAX_LEN), dimension(:), allocatable :: list
        integer(4)                                         :: num

        if (printRoutineNames) call writeOutDebug("getAllActionNames")

        if (allocated(list)) then
          deallocate(list, stat = rc)   
            if (rc /= 0) call displayDebug("Failed to deallocate list of collected names of Names!")
        end if 

        if (allocated(actions)) then
            allocate(list(size(actions)), stat = rc)   
            if (rc /= 0) call displayDebug("Failed to allocate list of collected names of Names!")  
       
            do num = 1 , size(actions), 1
               list(num) = actions(num)%name  
            end do
        end if
    end subroutine 

    subroutine fetchAllSetVarsToMapVars(list)
        type(MapVar), dimension(:), allocatable, intent(inout) :: list
        integer(4)                                             :: num, num2, c
        integer(1)                                             :: rc
        if (printRoutineNames) call writeOutDebug("fetchAllSetVarsToMapVars")
        
        c = 0   
        if (allocated(actions)) then
            do num     = 1, size(actions)                , 1
               do num2 = 1, size(actions(num)%actionList), 1 
                  if (actions(num)%actionList(num2)%typ == ACTION_TYPE_SETVALUE) c = c + 1 
               end do 
            end do 
        end if            

        if (c == 0) return

        allocate(list(c), stat = rc)   
        if (rc /= 0) call displayDebug("Failed to allocate list of collected names of Variables in code!")  

        c = 0

        do num     = 1, size(actions)                , 1
          do num2 = 1, size(actions(num)%actionList), 1 
             if (actions(num)%actionList(num2)%typ == ACTION_TYPE_SETVALUE) then
                 c = c + 1  

                 list(c)%name = actions(num)%actionList(num2)%paramList(1)%getAsChar()
                 list(c)%var  = actions(num)%actionList(num2)%paramList(2)
              end if   
           end do 
        end do 

    end subroutine

    subroutine getAllVariableNames(list, inGame)
        integer(1)                                                        :: rc
        character(NAME_MAX_LEN), dimension(:), allocatable, intent(inout) :: list
        integer(4)                                                        :: num, num2, c
        logical                                                           :: inGame
        if (printRoutineNames) call writeOutDebug("getAllVariableNames")

        if (allocated(list)) then
          deallocate(list, stat = rc)   
            if (rc /= 0) call displayDebug("Failed to deallocate list of collected names of Variables!")
        end if 

        if (inGame) then
            if (allocated(mapVars)) then
                allocate(list(size(mapVars)), stat = rc)   
                if (rc /= 0) call displayDebug("Failed to allocate list of collected names of Variables!")  
        
                do num = 1 , size(mapVars), 1
                   list(num) = mapVars(num)%name  
                end do
            end if
        else
            c = 0   

            if (allocated(actions)) then
                do num     = 1, size(actions)                , 1
                   do num2 = 1, size(actions(num)%actionList), 1 
                      if (actions(num)%actionList(num2)%typ == ACTION_TYPE_SETVALUE) c = c + 1 
                   end do 
                end do 
            end if            

            if (c == 0) return

            allocate(list(c), stat = rc)   
            if (rc /= 0) call displayDebug("Failed to allocate list of collected names of Variables in code!")  

            c = 0

            do num     = 1, size(actions)                , 1
               do num2 = 1, size(actions(num)%actionList), 1 
                  if (actions(num)%actionList(num2)%typ == ACTION_TYPE_SETVALUE) then
                      c = c + 1  
                      list(c) = actions(num)%actionList(num2)%paramList(1)%getAsChar()  
                  end if   
               end do 
            end do 

        end if 
    end subroutine 

    function strToNum(c) result(r)
        character(*)            :: c
        integer(2)              :: r
        integer(1)              :: rc
        if (printRoutineNames) call writeOutDebug("strToNum")

        read(c, *, iostat = rc) r

        if (rc /= 0) call displayDebug("Failed to convert string to 16bits number!")

    end function

    subroutine removeNewlines(txt)
        implicit none
        character(:), allocatable, intent(inout) :: txt
        integer :: i, kept
        if (printRoutineNames) call writeOutDebug("removeNewlines")

        if (.not. allocated(txt)) return
    
        kept = 0
        do i = 1, len(txt)
            select case (txt(i:i))
            case (achar(10), achar(13))
                cycle
            case (achar(9))
                txt(i:i) = " "
            end select
    
            kept = kept + 1
            txt(kept:kept) = txt(i:i)
        end do
    
        txt = txt(:kept)
    end subroutine

    subroutine processGroupA(txt, errorText, groupNum, maptype)
        character(:), allocatable, intent(in)    :: txt
        character(:), allocatable, intent(inout) :: errorText
        type(actionGroup)                        :: tempActionGroup
        integer(2), intent(in)                   :: groupNum 
        integer(8)                               :: counter, ind
        integer(1)                               :: mapType
        if (printRoutineNames) call writeOutDebug("processGroupA")

        tempActionGroup%name       = ""
      
        call processActions(txt(1:len(txt) - 1), errorText, groupNum, tempActionGroup, .FALSE., maptype)

        if (errorText == "") then
            if (allocated(tempActionGroup%actionList) .EQV. .FALSE.) then         
                call buildError(errorText, groupNum, 0, 0, "actionListEmpty", "")
            else    
                if (size(tempActionGroup%actionList) == 0) then
                    call buildError(errorText, groupNum, 0, 0, "actionListEmpty", "")
                end if
            end if
        end if

        counter = 0
        if (errorText == "") then
            do ind = 1, size(tempActionGroup%actionList), 1
               if (tempActionGroup%actionList(ind)%typ == ACTION_TYPE_NAME) then
                   counter = counter + 1 
                   if (counter > 1) exit
                   tempActionGroup%name = tempActionGroup%actionList(ind)%paramlist(1)%getAsChar() 
               end if 
            end do

            select case(counter)
            case(0)
                call buildError(errorText, groupNum, 0, 0, "noNameForGroup", "")
            case(2)
                call buildError(errorText, groupNum, 0, 0, "tooManyNameForGroup", "")
            end select 

        end if

        if (errorText == "") call addNewActionGroup(tempActionGroup)

        call tempActionGroup%dropActionList()

    end subroutine

    subroutine buildError(errorText, groupNum, actionNum, paramNum, key, extra)
        character(:), allocatable, intent(inout) :: errorText
        integer(2), intent(in)                   :: groupNum, actionNum
        integer(1)                               :: paramNum
        character(:), allocatable                :: eText
        character(*)                             :: extra, key
        character(4)                             :: groupSrt, actionSrt, paramSrt
        if (printRoutineNames) call writeOutDebug("buildError")
        
        eText = trim(getWordInCurrentLang(key))

        if (groupNum > 0) then
            write(groupSrt, "(I4.4)") groupNum
            eText = trim(eText) // ": " // groupSrt 
        else
            eText = trim(eText) // ": " 
        end if

        if (actionNum > 0) then
            write(actionSrt, "(I4.4)") actionNum
            eText = trim(eText) // " | " // actionSrt
        end if

        if (paramNum > 0) then
            write(paramSrt, "(I4.4)") paramNum
            eText = trim(eText) // " | " // paramSrt
        end if

        if (extra /= "") eText = trim(eText) // " | " // extra

        if (errorText == "") then
            errorText = trim(eText)
        else
            errorText = trim(errorText) // achar(13) // achar(10) // eText
        end if

        deallocate(eText)

    end subroutine

    subroutine loadConstants()
        type(allocStr), dimension(:), allocatable :: list
        character(:), allocatable :: groupName
        integer(8) :: ind, ind2, groupInd
        integer(8) :: startInd, itemCount, p1, p2
        integer    :: rc
    
        if (printRoutineNames) call writeOutDebug("loadConstants")
    
        call getCompressedCSV("constants", .TRUE., list)
    
        if (.not. allocated(list)) return
    
        ! Clear previous bindings
    
        do ind = 1, size(bindings)
    
            if (allocated(bindings(ind)%keyValues)) then
                deallocate(bindings(ind)%keyValues, stat = rc)
                if (rc /= 0) then
                    call displayDebug("Failed to deallocate bindings!")
                    return
                end if
            end if
    
            bindings(ind)%name = ""
    
        end do
    
        groupInd = 0
        startInd = 1
    
        do while (startInd <= size(list))
    
            p1 = index(list(startInd)%str, ";")
    
            if (p1 == 0) then
                call displayDebug("Invalid constant definition!")
                return
            end if
    
            groupName = list(startInd)%str(1:p1-1)
            itemCount = 0
    
            ! Count items belonging to this group
    
            do ind = startInd, size(list)
    
                p1 = index(list(ind)%str, ";")
    
                if (p1 == 0) then
                    call displayDebug("Invalid constant definition!")
                    return
                end if
    
                if (list(ind)%str(1:p1-1) /= groupName) exit
    
                itemCount = itemCount + 1
    
            end do
    
            groupInd = groupInd + 1
    
            if (groupInd > size(bindings)) then
                call displayDebug("Too many constant groups!")
                return
            end if
    
            bindings(groupInd)%name = groupName
    
            allocate(bindings(groupInd)%keyValues(itemCount), stat = rc)
    
            if (rc /= 0) then
                call displayDebug("Failed to allocate KeyValues!")
                return
            end if
    
            ! Populate key-value pairs
    
            do ind2 = 1, itemCount
    
                ind = startInd + ind2 - 1
    
                p1 = index(list(ind)%str, ";")
                p2 = index(list(ind)%str(p1+1:), ";") + p1
    
                if (p2 == p1) then
                    call displayDebug("Invalid key-value pair!")
                    return
                end if
    
                bindings(groupInd)%keyValues(ind2)%key = &
                    list(ind)%str(p1+1:p2-1)
    
                bindings(groupInd)%keyValues(ind2)%val = &
                    list(ind)%str(p2+1:)
    
            end do
    
            startInd = startInd + itemCount
    
        end do
    
    end subroutine

    subroutine loadSyntax()
        type(allocStr), dimension(:), allocatable      :: list
        integer(8)                                     :: ind, ind2
        integer                                        :: rc
    
        character(NAME_MAX_LEN)                        :: name, bindName
        integer(1)                                     :: flags, whereToUse, iii, bindNum, p 
        character(NAME_MAX_LEN), &
                   dimension(NUMBER_OF_STATEMENTPARAMS)  :: paramStr
        character(NAME_MAX_LEN), &
                   dimension(NUMBER_OF_CONSTANTBINDINGS) :: bindingStr
    
        character(:), allocatable                      :: tempParam
    
        if (printRoutineNames) call writeOutDebug("loadSyntax")

        call loadConstants()
        call getCompressedCSV("syntax", .TRUE., list)
    
        if (.not. allocated(list)) return
    
        if (allocated(commandList)) then
            deallocate(commandList, stat = rc)
            if (rc /= 0) then
                call displayDebug("Failed to deallocate CommandList!")
                return
            end if
        end if
    
        allocate(commandList(size(list)), stat = rc)
    
        if (rc /= 0) then
            call displayDebug("Failed to allocate CommandList!")
            return
        end if
    
        do ind = 1, size(list)
    
            read(list(ind)%str, DECIMAL="COMMA", fmt=*, iostat=rc) &
                 name, flags, whereToUse, paramStr, bindingStr
    
            if (rc /= 0) then
                call displayDebug("Failed to read Syntax! " // list(ind)%str)
                deallocate(commandList)
                return
            end if
    
            commandList(ind)%name        = name
            commandList(ind)%allowedMode = whereToUse
    
            do ind2 = 1, 3
                commandList(ind)%allowedMapType(ind2) = btest(flags, ind2 - 1)
            end do
    
            iii = 0
    
            do ind2 = 1, size(paramStr)
                tempParam = paramStr(ind2)
                call removeNewlines(tempParam)
                paramStr(ind2) = trim(adjustl(tempParam))
    
                if (paramStr(ind2) == "null") exit
    
                iii = iii + 1
            end do
    
            if (iii == 0) cycle
    
            allocate(commandList(ind)%paramTypes(iii), stat=rc)
    
            if (rc /= 0) then
                call displayDebug("Failed to allocate ParamTypes!")
                deallocate(commandList)
                return
            end if
    
            allocate(commandList(ind)%paramDetails(iii), stat=rc)
    
            if (rc /= 0) then
                call displayDebug("Failed to allocate ParamDetails!")
                deallocate(commandList)
                return
            end if
    
            do ind2 = 1, iii
    
                select case(paramStr(ind2))
    
                case("int")
                    commandList(ind)%paramTypes(ind2)   = VAR_INT
                    commandList(ind)%paramDetails(ind2) = TYPE_EMPTY
    
                case("bool")
                    commandList(ind)%paramTypes(ind2)   = VAR_INT
                    commandList(ind)%paramDetails(ind2) = TYPE_BOOL
    
                case("char")
                    commandList(ind)%paramTypes(ind2)   = VAR_CHAR
                    commandList(ind)%paramDetails(ind2) = TYPE_EMPTY
    
                case("action")
                    commandList(ind)%paramTypes(ind2)   = VAR_CHAR
                    commandList(ind)%paramDetails(ind2) = TYPE_ACTION
    
                case("player")
                    commandList(ind)%paramTypes(ind2)   = VAR_CHAR
                    commandList(ind)%paramDetails(ind2) = TYPE_PLAYER_MAP
    
                case("spawner")
                    commandList(ind)%paramTypes(ind2)   = VAR_CHAR
                    commandList(ind)%paramDetails(ind2) = TYPE_PLAYER_SPAWNER
    
                case("follower")
                    commandList(ind)%paramTypes(ind2)   = VAR_CHAR
                    commandList(ind)%paramDetails(ind2) = TYPE_FOLLOWER_MAP
    
                case("value")
                    commandList(ind)%paramTypes(ind2)   = VAR_NULL
                    commandList(ind)%paramDetails(ind2) = TYPE_VALUE
    
                case("compare")
                    commandList(ind)%paramTypes(ind2)   = VAR_CHAR
                    commandList(ind)%paramDetails(ind2) = TYPE_COMPARE
    
                case("arithmetic")
                    commandList(ind)%paramTypes(ind2)   = VAR_CHAR
                    commandList(ind)%paramDetails(ind2) = TYPE_ARITHMETIC
    
                case("area")
                    commandList(ind)%paramTypes(ind2)   = VAR_CHAR
                    commandList(ind)%paramDetails(ind2) = TYPE_AREA
    
                case("tia")
                    commandList(ind)%paramTypes(ind2)   = VAR_CHAR
                    commandList(ind)%paramDetails(ind2) = TYPE_TIA
    
                case("triggerable")
                    commandList(ind)%paramTypes(ind2)   = VAR_CHAR
                    commandList(ind)%paramDetails(ind2) = TYPE_TRIGGERABLE
    
                case("looker")
                    commandList(ind)%paramTypes(ind2)   = VAR_CHAR
                    commandList(ind)%paramDetails(ind2) = TYPE_LOOKER

                case default
                    call displayDebug("Invalid paramtype " // &
                                      trim(paramStr(ind2)) // "!")
                    deallocate(commandList)
                    return
    
                end select
    
            end do
            allocate(commandList(ind)%constantBindings(iii), stat=rc)
            
            if (rc /= 0) then
                call displayDebug("Failed to allocate ConstantBindings!")
                deallocate(commandList)
                return
            end if

            commandList(ind)%constantBindings = 0

            do ind2 = 1, NUMBER_OF_CONSTANTBINDINGS, 1
               if (bindingStr(ind2) /= "null") then                                   
                    p = index(bindingStr(ind2), "|")
                    
                    if (p == 0) then
                        call displayDebug("Invalid constant binding!")
                        return
                    end if
                    
                    read(bindingStr(ind2)(1:p-1), fmt=*, iostat=rc) bindNum
                    
                    if (rc /= 0) then
                        call displayDebug("Invalid binding parameter!")
                        return
                    end if
                    
                    bindName = trim(adjustl(bindingStr(ind2)(p+1:)))      
          
                    if (rc /= 0) then
                        call displayDebug("Invalid constant binding! (" // trim(bindingStr(ind2)) // ")")
                        return
                    end if
                
                    if (bindNum < 1 .OR. &
                        bindNum > size(commandList(ind)%constantBindings)) then
                
                        call displayDebug("Invalid binding parameter index!")
                        return
                
                    end if
                
                    select case(bindName)
                
                    case("dirs")
                        commandList(ind)%constantBindings(bindNum) = GROUP_DIRS
                    case("colors")
                        commandList(ind)%constantBindings(bindNum) = GROUP_COLORS
                    case("textSpeed")
                        commandList(ind)%constantBindings(bindNum) = GROUP_TEXTSPEED  
                    case("buttons")
                        commandList(ind)%constantBindings(bindNum) = GROUP_BUTTONS                
                    case default
                        call displayDebug("Unknown constant group: " // trim(bindName))
                        return
                
                    end select
               end if 
            end do

        end do
    
    end subroutine

    function typText(c, ingame) result(r)
        character(*)              :: c   
        character(:), allocatable :: r
        integer(1), dimension(3)  :: typs  
        logical                   :: ingame
        if (printRoutineNames) call writeOutDebug("typText")

        r  = c // " ("
        typs = getTyps(c, ingame)

        select case(typs(1))
        case(VAR_NULL)
             r = r // "null)"
             return 
        case(VAR_INT)
             r = r // "int"

             if (typs(2) == TYPE_BOOL)     r = r // " bool"   
             if (typs(3) == TYPE_VARIABLE) r = r // " var"   

        case(VAR_CHAR)
             r = r // "char"

             if (typs(3) == TYPE_VARIABLE) r = r // " var"   
        case default
             r = "error)"   
             return
        end select

        r = r // ")"

    end function

END MODULE TriggerAction
