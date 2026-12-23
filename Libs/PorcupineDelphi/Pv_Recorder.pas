{
    Copyright 2021-2022 Picovoice Inc.

    You may not use this file except in compliance with the license. A copy of the license is located in the "LICENSE"
    file accompanying this source.

    Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on
    an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the License for the
    specific language governing permissions and limitations under the License.
}

unit pv_recorder;

interface

{$WARN SYMBOL_PLATFORM OFF} // delayed: a program can start without the library
{$MINENUMSIZE 4} // as in C

const
  PV_RECORDER_DEFAULT_DEVICE_INDEX = -1; // Default device index

type
  PInt16 = ^Int16;
  // Forward declaration of PV_Recorder object. It contains everything related to recording
  // audio, and audio frame information.
  pv_recorder_t = record
  end;
  Ppv_recorder_t = ^pv_recorder_t;

  // Status codes.
  pv_recorder_status_t = (
    PV_RECORDER_STATUS_SUCCESS = 0,
    PV_RECORDER_STATUS_OUT_OF_MEMORY,
    PV_RECORDER_STATUS_INVALID_ARGUMENT,
    PV_RECORDER_STATUS_INVALID_STATE,
    PV_RECORDER_STATUS_BACKEND_ERROR,
    PV_RECORDER_STATUS_DEVICE_ALREADY_INITIALIZED,
    PV_RECORDER_STATUS_DEVICE_NOT_INITIALIZED,
    PV_RECORDER_STATUS_IO_ERROR,
    PV_RECORDER_STATUS_RUNTIME_ERROR
  );

// Constructor. The object is allocated by the library.
function pv_recorder_init(
        frame_length: Int32; // Samples to return from each read call.
        device_index: Int32; // The audio device. PV_RECORDER_DEFAULT_DEVICE_INDEX is the default device.
        buffered_frames_count: Int32; // Frames to buffer internally, so that none are lost between reads.
        out obj: Ppv_recorder_t
      ): pv_recorder_status_t; cdecl; external 'libpv_recorder.dll' delayed;

// Destructor.
procedure pv_recorder_delete(obj: Ppv_recorder_t); cdecl; external 'libpv_recorder.dll' delayed;

// Starts recording audio.
function pv_recorder_start(obj: Ppv_recorder_t): pv_recorder_status_t; cdecl; external 'libpv_recorder.dll' delayed;

// Stops recording audio.
function pv_recorder_stop(obj: Ppv_recorder_t): pv_recorder_status_t; cdecl; external 'libpv_recorder.dll' delayed;

// Waits for a frame and copies it to frame, which must hold frame_length samples.
function pv_recorder_read(obj: Ppv_recorder_t; frame: PInt16): pv_recorder_status_t; cdecl; external 'libpv_recorder.dll' delayed;

// Turns warnings about overflow and silence on or off.
procedure pv_recorder_set_debug_logging(obj: Ppv_recorder_t; is_debug_logging_enabled: Boolean); cdecl; external 'libpv_recorder.dll' delayed;

// Whether it is recording.
function pv_recorder_get_is_recording(obj: Ppv_recorder_t): Boolean; cdecl; external 'libpv_recorder.dll' delayed;

// The name of the audio device in use.
function pv_recorder_get_selected_device(obj: Ppv_recorder_t): PAnsiChar; cdecl; external 'libpv_recorder.dll' delayed;

// Gets the names of the input devices. Free them with pv_recorder_free_available_devices.
function pv_recorder_get_available_devices(out device_list_length: Int32; out device_list: PPAnsiChar): pv_recorder_status_t; cdecl; external 'libpv_recorder.dll' delayed;

// Frees the list from pv_recorder_get_available_devices.
procedure pv_recorder_free_available_devices(device_list_length: Int32; device_list: PPAnsiChar); cdecl; external 'libpv_recorder.dll' delayed;

// Provides string representations of status codes.
function pv_recorder_status_to_string(status: pv_recorder_status_t): PAnsiChar; cdecl; external 'libpv_recorder.dll' delayed;

// The sample rate of the recorded audio.
function pv_recorder_sample_rate: Int32; cdecl; external 'libpv_recorder.dll' delayed;

// Getter for version.
function pv_recorder_version: PAnsiChar; cdecl; external 'libpv_recorder.dll' delayed;

implementation

end.

