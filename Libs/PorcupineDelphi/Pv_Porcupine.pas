(*
    Copyright 2018-2023 Picovoice Inc.

    You may not use this file except in compliance with the license. A copy of
    the license is located in the "LICENSE" file accompanying this source.

    Unless required by applicable law or agreed to in writing, software
    distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
    WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
    License for the specific language governing permissions and limitations under
    the License.
*)

unit Pv_Porcupine;

interface

{$WARN SYMBOL_PLATFORM OFF} // delayed: a program can start without the library

uses
  System.SysUtils, picovoice;

type
  // Forward declaration for Porcupine wake word engine. It detects utterances of
  // given keywords within an incoming stream of audio in real-time. It processes
  // incoming audio in consecutive frames and for each frame emits the detection
  // result. The number of samples per frame can be attained by calling
  // 'pv_porcupine_frame_length()'. The incoming audio needs to have a sample rate
  // equal to 'pv_sample_rate()' and be 16-bit linearly-encoded. Porcupine
  // operates on single-channel audio.
  pv_porcupine_object = record
  end;
  // The library allocates the object and hands out a pointer to it
  pv_porcupine_t = ^pv_porcupine_object;

  PInt16 = ^Int16;

//  pv_status_t = (PV_STATUS_INVALID_ARGUMENT, PV_STATUS_IO_ERROR, PV_STATUS_OUT_OF_MEMORY);

function pv_porcupine_init(
        access_key: PAnsiChar;
        model_path: PAnsiChar;
        device: PAnsiChar; // 'best', 'gpu', 'gpu:0', 'cpu' or 'cpu:4'
        num_keywords: Int32;
        keyword_paths: PPAnsiChar;
        sensitivities: PSingle;
        out obj: pv_porcupine_t): pv_status_t; cdecl; external 'libpv_porcupine.dll' delayed;

// Destructor.
procedure pv_porcupine_delete(obj: pv_porcupine_t); cdecl; external 'libpv_porcupine.dll' delayed;

// Processes a frame of the incoming audio stream and emits the detection
// result.
function pv_porcupine_process(
        obj: pv_porcupine_t;
        pcm: PInt16;
        out keyword_index: Int32): pv_status_t; cdecl; external 'libpv_porcupine.dll' delayed;

// Getter for version.
function pv_porcupine_version: PAnsiChar; cdecl; external 'libpv_porcupine.dll' delayed;

// Getter for number of audio samples per frame.
function pv_porcupine_frame_length: Int32; cdecl; external 'libpv_porcupine.dll' delayed;

implementation

end.
