MODULE realClock
    USE debugWindow
    USE dataLoader
    USE WINTERACTER
    USE RESID
    USE subs
    USE engineConstants
    USE winapis

    IMPLICIT NONE

    PRIVATE
    PUBLIC                  :: Clock

    logical, parameter          :: printRoutineNames = .FALSE.

    TYPE Clock
        TYPE(CounterTimer)      :: timer
        character(NAME_MAX_LEN) :: name
        integer(8)              :: seconds = 0, maxSeconds = 0
        logical                 :: paused  = .FALSE., decrementing = .FALSE., deleted = .FALSE.

        contains
        procedure               :: setClockTime          => setClockTime          
        procedure               :: getClockTime          => getClockTime          
        procedure               :: startClock            => startClock
        procedure               :: setClockTimeAsSec     => setClockTimeAsSec          
        procedure               :: getClockTimeAsSec     => getClockTimeAsSec         
        procedure               :: runClock              => runClock
        procedure               :: pauseClock            => pauseClock 
        procedure               :: deleteClock           => deleteClock            
           
    END TYPE

    contains
    
    function getClockTimeAsSec (this) result(r)
        class(Clock), intent(inout) :: this
        integer(8)                  :: r
        if (printRoutineNames) call writeOutDebug("getClockTimeAsSec")

        r = this%seconds
    end function

    function getClockTime (this) result(r)
        class(Clock), intent(inout) :: this
        integer(2), dimension(3)    :: r
        integer(8)                  :: secs
        if (printRoutineNames) call writeOutDebug("getClockTime")

        secs = this%seconds    
        
        r(1) = secs / 3600
        secs = secs - (r(1) * 3600)
        
        r(2) = secs / 60
        r(3) = secs - (r(2) * 60)        

    end function

    subroutine setClockTimeAsSec (this, seconds)
        class(Clock), intent(inout) :: this
        integer(8)                  :: seconds
        if (printRoutineNames) call writeOutDebug("setClockTimeAsSec")

        this%seconds = seconds

    end subroutine          

    subroutine setClockTime (this, hours, mins, seconds)
        class(Clock), intent(inout) :: this
        integer(2)                  :: hours, mins, seconds
        if (printRoutineNames) call writeOutDebug("setClockTime")

        this%seconds = hours * 3600 + mins * 60 + seconds        

    end subroutine          

    subroutine startClock(this, n, hours, mins, seconds, decr, maxH, maxM, maxS)
        class(Clock), intent(inout) :: this    
        character(*)                :: n
        integer(2)                  :: hours, mins, seconds, maxH, maxM, maxS
        logical                     :: decr

        this%name = n

        if (printRoutineNames) call writeOutDebug("startClock")

        call this%setClockTime(hours, mins, seconds)

        this%decrementing = decr
        call this%timer%timerStart(ONE_SECOND)
        this%paused       = .FALSE.
        this%deleted      = .FALSE.

        if (maxH /= 0 .OR. maxM /= 0 .OR. maxS /= 0) then
            this%maxSeconds = maxH * 3600 + maxM * 60 + maxS   
        else
            this%maxSeconds = 0
        end if

    end subroutine

    subroutine pauseClock(this, p)
        class(Clock), intent(inout) :: this
        logical :: p
    
        if (this%paused .AND. .NOT. p) then
            call this%timer%timerRestart()
        end if
    
        this%paused = p
    
    end subroutine

    subroutine runClock(this)
        class(Clock), intent(inout) :: this
    
        if (printRoutineNames) call writeOutDebug("runClock")
    
        if ((this%paused) .OR. (this%deleted)) return
        if (this%timer%diffCheck <= 0) return
    
        do while (this%timer%timerEnded())
    
            this%timer%started = this%timer%started + &
                                 this%timer%diffCheck
    
            if (this%decrementing) then
                this%seconds = max(0_8, this%seconds - 1)
            else
                this%seconds = this%seconds + 1
    
                if (this%maxSeconds > 0) then
                    if (this%seconds >= this%maxSeconds) &
                        this%seconds = 0
                end if
            end if
    
        end do
    
    end subroutine

    subroutine deleteClock(this)
        class(Clock), intent(inout) :: this

        this%deleted = .TRUE.
    end subroutine

END MODULE realClock
