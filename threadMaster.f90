MODULE threadMaster
    use IFWIN
    use ISO_C_BINDING
    use debugWindow

    IMPLICIT NONE

    PRIVATE
    PUBLIC     :: initThreadList, addThread, killThread, isThreadRunning, closeAllThreads, &
                  isThreadPaused, getThreadCommand, pauseThread, NO_COMMAND, &
                  PAUSE_COMMAND, UNPAUSE_COMMAND, FORCE_EXIT, killThreadAllActive, &
                  getCPUInfo

    logical, parameter          :: printRoutineNames = .FALSE.                                                  

    TYPE Thread   
         character(20)          :: name
         integer(HANDLE)        :: threadHandle
         integer(DWORD)         :: threadId  
         logical                :: running, paused
         integer                :: command 

    END TYPE

    integer(1), parameter       :: NO_COMMAND      = 0, &
                                   PAUSE_COMMAND   = 1, &
                                   UNPAUSE_COMMAND = 2, &
                                   FORCE_EXIT      = 3

    TYPE(Thread), dimension(:), allocatable  :: threadList
    integer(2)                               :: listSize
    integer(2), parameter                    :: initSize = 20, &
                                                 addSize = 10
    logical                                  :: killThreadAllActive = .FALSE. 
    integer                                  :: numThreads, numOfProcs

    abstract interface
        integer(DWORD) function ThreadEntry(lpParameter)
            use IFWIN
            implicit none
    
            integer(LPVOID), value :: lpParameter
        end function ThreadEntry
    end interface

    contains
   
    subroutine getCPUInfo()       
        type(T_SYSTEM_INFO) :: sysInfo
        !character(50)       :: ttt
        integer(DWORD_PTR)  :: procMask 
        integer(1)          :: ind
        if (printRoutineNames) call writeOutDebug("getCPUInfo")

        call GetSystemInfo(sysInfo)
        
        numThreads = sysInfo%dwNumberOfProcessors
        procMask   = sysInfo%dwActiveProcessorMask

        numOfProcs = 0

        do ind = 1, 32, 1
           if (bTest(procMask, 1)) numOfProcs = numOfProcs + 1    

        end do

        !write(ttt, "(I0, ' | ', I0)") numThreads, numOfProcs 
        !call displayDebug(ttt)
        
    end subroutine
 
    subroutine closeAllThreads() 
        integer(2)          :: ind
        character(40)       :: t
        if (printRoutineNames) call writeOutDebug("closeAllThreads")

        !write(t, '("Number of Threads: ", I0)') listSize
        !call displayDebug(t)
        killThreadAllActive = .TRUE.

        do ind = 1, listSize, 1
           call killThread(threadList(ind)%name) 
        end do

    end subroutine 

    subroutine initThreadList
        integer(1)      :: rc
        if (printRoutineNames) call writeOutDebug("initThreadList")
        

        killThreadAllActive  = .FALSE.
        allocate(threadList(initSize), stat = RC)
        if (rc /= 0) call displayDebug("Failed to allocate init threadlist!")
        
        listSize = 0

    end subroutine

    subroutine addThread(name, proc)
         character(*)           :: name
         procedure(ThreadEntry) :: proc   
         integer(1)             :: rc

         integer(HANDLE) :: threadHandle
         integer(DWORD)  :: threadId
         if (printRoutineNames) call writeOutDebug("addThread")

         if (listSize == size(threadList)) call addMore()

         listSize = listSize + 1 
         threadList(listSize)%name    = name
         threadList(listSize)%running = .TRUE.          
         threadList(listSize)%paused  = .FALSE.          
         threadList(listSize)%command = 0          


         threadHandle = CreateThread( &
                        NULL,      &
                        0,         &
                        loc(proc), &
                        NULL,      &
                        0,         &
                        threadId)
    
         if (threadHandle == NULL) then
             call displayDebug("Failed to run thread!")
         end if
           
         threadList(listSize)%threadHandle = threadHandle          
         threadList(listSize)%threadId     = threadId 
         
         !call displayDebug("Added Thread: " // name // '!')

    end subroutine

    subroutine addMore()
        integer(1)                               :: rc
        TYPE(Thread), dimension(:), allocatable  :: tempList
        integer(2)                               :: ind
        if (printRoutineNames) call writeOutDebug("addMore")

        allocate(tempList(listSize + addSize), stat = RC)
        if (rc /= 0) call displayDebug("Failed to allocate temp list of threads!")

        tempList(1:listSize) = threadList(ind)

        call move_alloc(tempList, threadList)
        
    end subroutine 

    function getThreadNum(name) result(i)
         character(*)           :: name
         integer(2)             :: ind, i
        if (printRoutineNames) call writeOutDebug("getThreadNum")

         i = 0

         do ind = 1, listSize, 1
            if (name == threadList(ind)%name) then
                if (threadList(ind)%threadHandle /= NULL) i = ind
                exit
            end if
         end do

    end function

    subroutine killThread(name)
         character(*)           :: name
         integer(2)             :: ind
         integer                :: RC
         if (printRoutineNames) call writeOutDebug("killThread")

         ind = getThreadNum(name)
         !call displayDebug("Closing: " // name // "!")

         if (ind > 0) then
             threadList(ind)%running = .FALSE.
             threadList(ind)%command = FORCE_EXIT   

             RC  = WaitForSingleObject(threadList(ind)%threadHandle, INFINITE)
             RC  = CloseHandle(threadList(ind)%threadHandle)
             threadList(ind)%threadHandle = NULL
             !call displayDebug("Closed: " // name // "!")   
         else
             call displayDebug("Failed to find and close " // name // "!")

         end if

    end subroutine

    function isThreadRunning(name) result(r)
         character(*)           :: name
         logical                :: r   
         integer(2)             :: ind
         if (printRoutineNames) call writeOutDebug("isThreadRunning")

         r = .FALSE.
         ind = getThreadNum(name)
         if (ind > 0) r = threadList(ind)%running       

    end function

    function isThreadPaused(name) result(r)
         character(*)           :: name
         logical                :: r   
         integer(2)             :: ind
         if (printRoutineNames) call writeOutDebug("isThreadPaused")

         r = .FALSE.
         ind = getThreadNum(name)
         if (ind > 0) r = threadList(ind)%paused       

    end function

    function getThreadCommand(name) result(r)
         character(*)           :: name
         integer(1)             :: r   
         integer(2)             :: ind
         if (printRoutineNames) call writeOutDebug("getThreadCommand")

         r = NO_COMMAND
         ind = getThreadNum(name)
         if (ind > 0) r = threadList(ind)%command      

    end function

    subroutine setThreadCommand(name, c)
         character(*)           :: name
         integer(2)             :: ind
         integer(1)             :: c
         if (printRoutineNames) call writeOutDebug("setThreadCommand")

         ind = getThreadNum(name)
         if (ind > 0) threadList(ind)%command = c   
    end subroutine

    subroutine pauseThread(name, p)
         character(*)           :: name
         integer(2)             :: ind
         logical                :: p
         if (printRoutineNames) call writeOutDebug("pauseThread")

         ind = getThreadNum(name)
         if (ind > 0) then
             threadList(ind)%paused  = p   
             threadList(ind)%command = NO_COMMAND
         end if
    end subroutine

END MODULE threadMaster
