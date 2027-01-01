module fortgfx_gpu_async
    !! An owned window-device initialization request. Finish before using the device.
    use iso_c_binding
    use fortgfx_gpu, only: gfx_gpu_t, gpu_open_window, gpu_open_metal
    implicit none
    private
    public :: gpu_start_window, gpu_start_ready, gpu_start_finish
    type, bind(C) :: request_t
        type(c_ptr) :: device, connection
        integer(c_int32_t) :: window, width, height
    end type
#ifndef FORTGFX_FORTOS
    interface
        type(c_ptr) function start(work, data, wake) bind(C, name="fortgfx_start")
            import c_ptr, c_funptr
            type(c_funptr), value :: work, wake
            type(c_ptr), value :: data
        end function
        integer(c_int) function gpu_start_ready(job) bind(C, name="fortgfx_ready")
            import c_ptr, c_int
            type(c_ptr), value :: job
        end function
        integer(c_int) function finish(job, data) bind(C, name="fortgfx_finish")
            import c_ptr, c_int
            type(c_ptr), value :: job
            type(c_ptr), intent(out) :: data
        end function
    end interface
#endif
contains
#ifdef FORTGFX_FORTOS
    type(c_ptr) function start(work, data, wake)
        !! There is no thread, so nothing starts.
        type(c_funptr), value :: work, wake
        type(c_ptr), value :: data
        start = c_null_ptr
    end function
    integer(c_int) function gpu_start_ready(job)
        type(c_ptr), value :: job
        gpu_start_ready = 1
    end function
    integer(c_int) function finish(job, data)
        type(c_ptr), value :: job
        type(c_ptr), intent(out) :: data
        data = c_null_ptr
        finish = -1
    end function
#endif
    function gpu_start_window(device, connection, window, width, height, wake) result(job)
        !! `wake`, a C procedure without arguments, is called from the thread once
        !! the request is ready. `connection` is that of xcb, and on macOS the
        !! CAMetalLayer, which has no `window`.
        type(gfx_gpu_t), intent(inout), target :: device
        type(c_ptr), intent(in) :: connection
        integer(c_int32_t), intent(in) :: window
        integer, intent(in) :: width, height
        type(c_funptr), intent(in) :: wake
        type(c_ptr) :: job
        type(request_t), pointer :: request
        allocate(request)
        request%device = c_loc(device)
        request%connection = connection
        request%window = window
        request%width = width
        request%height = height
        job = start(c_funloc(initialize), c_loc(request), wake)
        if (.not. c_associated(job)) deallocate(request)
    end function
    integer(c_int) function initialize(data) bind(C) result(status)
        type(c_ptr), value :: data
        type(request_t), pointer :: request
        type(gfx_gpu_t), pointer :: device
        logical :: ok
        call c_f_pointer(data, request)
        call c_f_pointer(request%device, device)
#ifdef __APPLE__
        ok = gpu_open_metal(device, request%connection, int(request%width), int(request%height))
#else
        ok = gpu_open_window(device, request%connection, request%window, int(request%width), int(request%height))
#endif
        status = merge(1_c_int, -1_c_int, ok)
    end function
    logical function gpu_start_finish(job) result(ok)
        type(c_ptr), intent(inout) :: job
        type(c_ptr) :: data
        type(request_t), pointer :: request
        integer(c_int) :: status
        ok = .false.
        if (.not. c_associated(job)) return
        status = finish(job, data)
        if (c_associated(data)) then
            call c_f_pointer(data, request)
            deallocate(request)
        end if
        job = c_null_ptr
        ok = status == 1
    end function
end module
