--  devices-usb-hid.ads: USB keyboards and pointing devices.
--  Copyright (C) 2026 streaksu
--
--  This program is free software: you can redistribute it and/or modify
--  it under the terms of the GNU General Public License as published by
--  the Free Software Foundation, either version 3 of the License, or
--  (at your option) any later version.
--
--  This program is distributed in the hope that it will be useful,
--  but WITHOUT ANY WARRANTY; without even the implied warranty of
--  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
--  GNU General Public License for more details.
--
--  You should have received a copy of the GNU General Public License
--  along with this program.  If not, see <http://www.gnu.org/licenses/>.

with Time;

package Devices.USB.HID with SPARK_Mode => Off is
   --  Register the class driver, before any controller is added.
   procedure Register_Driver;

   --  Register the keyboard and mouse devices of the USB devices found while
   --  booting, in the order of where they are plugged. All of them, and
   --  those plugged in later, feed the keyboard and mouse devices as well.
   procedure Init (Success : out Boolean);

   --  Repeat the keys held, as nothing does but the host.
   procedure Put_Repeats;

private

   --  Keyboards give the scancodes of set 1, as PS/2 keyboards do through
   --  the translation of their controller, a sequence of them for each key
   --  going down or up.
   --
   --  Mice give packets that start with the members of those of the PS/2
   --  mouse device, which is all that a read with no room for the rest
   --  returns. Absolute positions go from 0 to Max_Position across the
   --  surface of the device, left to right and top to bottom.
   Max_Position : constant := 65535;

   type Mouse_Data is record
      X_Variation     : Integer;
      Y_Variation     : Integer;
      Z_Variation     : Integer;
      Is_Left_Click   : Boolean;
      Is_Right_Click  : Boolean;
      Is_Middle_Click : Boolean;
      Is_4th_Button   : Boolean;
      Is_5th_Button   : Boolean;
      Is_Absolute     : Boolean;
      X_Position      : Integer;
      Y_Position      : Integer;
   end record with Size => 28 * 8;
   for Mouse_Data use record
      X_Variation     at  0 range 0 .. 31;
      Y_Variation     at  4 range 0 .. 31;
      Z_Variation     at  8 range 0 .. 31;
      Is_Left_Click   at 12 range 0 ..  7;
      Is_Right_Click  at 13 range 0 ..  7;
      Is_Middle_Click at 14 range 0 ..  7;
      Is_4th_Button   at 15 range 0 ..  7;
      Is_5th_Button   at 16 range 0 ..  7;
      Is_Absolute     at 17 range 0 ..  7;
      X_Position      at 20 range 0 .. 31;
      Y_Position      at 24 range 0 .. 31;
   end record;

   Keyboard_Length : constant := 256;
   type Keyboard_Queue is limited record
      Mutex : aliased Synchronization.Binary_Semaphore :=
         Synchronization.Unlocked_Semaphore;
      Data  : Operation_Data (1 .. Keyboard_Length) := [others => 0];
      First : Positive range 1 .. Keyboard_Length  := 1;
      Count : Natural  range 0 .. Keyboard_Length  := 0;
   end record;

   Mouse_Length : constant := 64;
   type Mouse_Arr is array (1 .. Mouse_Length) of Mouse_Data;
   type Mouse_Queue is limited record
      Mutex : aliased Synchronization.Binary_Semaphore :=
         Synchronization.Unlocked_Semaphore;
      Data  : Mouse_Arr := [others => (X_Variation => 0,
                                      Y_Variation => 0,
                                      Z_Variation => 0,
                                      X_Position  => 0,
                                      Y_Position  => 0,
                                      others      => False)];
      First : Positive range 1 .. Mouse_Length := 1;
      Count : Natural  range 0 .. Mouse_Length := 0;
   end record;

   procedure Put
      (Queue    : aliased in out Keyboard_Queue;
       Sequence : Operation_Data);
   procedure Put (Queue : aliased in out Mouse_Queue; Packet : Mouse_Data);

   --  Scancodes, with E0_Prefix for those that are prefixed. Codes with
   --  their highest bit set are only sent when pressed.
   E0_Prefix : constant := 16#100#;
   subtype Scancode is Unsigned_16;

   --  The interfaces of a USB device that are keyboards and pointing
   --  devices, which share a device for each. A device that comes back where
   --  one was is taken as it, and one plugged in later takes the place of
   --  one that is gone and has no devices.
   type HID_Group is limited record
      Location      : Unsigned_64;
      Device        : System.Address;
      Interfaces    : Natural;
      Has_Keyboard  : Boolean;
      Has_Mouse     : Boolean;
      Is_Registered : Boolean;
      Keyboard      : aliased Keyboard_Queue;
      Mouse         : aliased Mouse_Queue;
      Repeat_Usage  : Unsigned_32;
      Repeat_Code   : Scancode;
      Repeat_Next   : Time.Timestamp;
      Buttons       : Unsigned_32;
      X_Position    : Integer;
      Y_Position    : Integer;
   end record;
   type HID_Group_Acc is access all HID_Group;

   Max_Groups : constant := 32;
   Groups : array (1 .. Max_Groups) of HID_Group_Acc := [others => null];

   --  The procedures below are called with Groups_Mutex held, which guards
   --  the groups, and Group is null for interfaces left without one.
   Groups_Mutex : aliased Synchronization.Binary_Semaphore :=
      Synchronization.Unlocked_Semaphore;

   procedure Put_Bytes (Group : HID_Group_Acc; Bytes : Operation_Data);
   procedure Put_Make (Group : HID_Group_Acc; Code : Scancode);
   procedure Put_Break (Group : HID_Group_Acc; Code : Scancode);
   procedure Press
      (Group      : HID_Group_Acc;
       Usage      : Unsigned_32;
       Code       : Scancode;
       Is_Pressed : Boolean);
   function Get_Group (Location : Unsigned_64) return HID_Group_Acc;
   function Scale (Value, Min, Max : Integer_32) return Integer;
   ----------------------------------------------------------------------------
   --  Library interface, see tendril/hid.h.
   TENDRIL_HID_KEYBOARD  : constant := 16#01#;
   TENDRIL_HID_MOUSE     : constant := 16#02#;
   TENDRIL_HID_ABSOLUTE  : constant := 16#04#;
   TENDRIL_HID_CONSUMER  : constant := 16#10#;
   TENDRIL_HID_SYSTEM    : constant := 16#20#;
   TENDRIL_HID_DIGITISER : constant := 16#40#;

   type HID_Callbacks is record
      Attach    : System.Address;
      Detach    : System.Address;
      Report    : System.Address;
      Key       : System.Address;
      Pointer   : System.Address;
      Control   : System.Address;
      Digitiser : System.Address;
   end record with Convention => C;

   type Pointer_Event is record
      DX          : Integer_32;
      DY          : Integer_32;
      Wheel       : Integer_32;
      Pan         : Integer_32;
      Buttons     : Unsigned_32;
      Is_Absolute : Boolean;
      X           : Integer_32;
      Y           : Integer_32;
      X_Min       : Integer_32;
      X_Max       : Integer_32;
      Y_Min       : Integer_32;
      Y_Max       : Integer_32;
   end record with Convention => C;

   procedure HID_Register (Callbacks : HID_Callbacks; Flags : Unsigned_32)
      with Import, Convention => C, External_Name => "tendril_hid_register";

   function HID_Interface (HID : System.Address) return System.Address
      with Import, Convention => C, External_Name => "tendril_hid_interface";

   function HID_Kinds (HID : System.Address) return Unsigned_32
      with Import, Convention => C, External_Name => "tendril_hid_kinds";

   procedure HID_Set_User (HID : System.Address; User : System.Address)
      with Import, Convention => C, External_Name => "tendril_hid_set_user";

   function HID_User (HID : System.Address) return System.Address
      with Import, Convention => C, External_Name => "tendril_hid_user";

   function Interface_Device (Intf : System.Address) return System.Address
      with Import, Convention => C,
           External_Name => "tendril_interface_device";

   function Device_Product (Dev : System.Address) return System.Address
      with Import, Convention => C, External_Name => "tendril_device_product";

   procedure Attach (HID : System.Address) with Convention => C;
   procedure Detach (HID : System.Address) with Convention => C;

   procedure Key
      (HID        : System.Address;
       Usage      : Unsigned_16;
       Is_Pressed : C_bool;
       Modifiers  : Unsigned_8)
      with Convention => C;

   procedure Pointer (HID : System.Address; Event : Pointer_Event)
      with Convention => C;

   procedure Control
      (HID        : System.Address;
       Usage      : Unsigned_32;
       Is_Pressed : C_bool)
      with Convention => C;
   ----------------------------------------------------------------------------
   procedure Read_Keyboard
      (Key         : System.Address;
       Offset      : Unsigned_64;
       Data        : out Operation_Data;
       Ret_Count   : out Natural;
       Success     : out Dev_Status;
       Is_Blocking : Boolean);

   procedure Poll_Keyboard
      (Data      : System.Address;
       Can_Read  : out Boolean;
       Can_Write : out Boolean;
       Is_Error  : out Boolean);

   procedure Read_Mouse
      (Key         : System.Address;
       Offset      : Unsigned_64;
       Data        : out Operation_Data;
       Ret_Count   : out Natural;
       Success     : out Dev_Status;
       Is_Blocking : Boolean);

   procedure Poll_Mouse
      (Data      : System.Address;
       Can_Read  : out Boolean;
       Can_Write : out Boolean;
       Is_Error  : out Boolean);
end Devices.USB.HID;
