--  devices-usb.ads: USB host controllers, driven by the Tendril library.
--  Copyright (C) 2026 Mintsuki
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

with Interfaces.C; use Interfaces.C;
with Synchronization;
with Devices.PCI;

package Devices.USB with SPARK_Mode => Off is
   --  Take the PCI USB host controllers over, wait for the devices plugged in
   --  to be set up, and register them.
   procedure Init (Success : out Boolean);

   --  Poll the controllers for the input of keyboards and mice, which
   --  nothing else polls them for.
   procedure Poll_Input;

private

   type Controller is record
      HC      : System.Address;
      PCI_Dev : Devices.PCI.PCI_Device;
      Is_PIO  : Boolean;
      Base    : Unsigned_64;
      Mutex   : aliased Synchronization.Mutex;
   end record with Convention => C;
   type Controller_Acc is access Controller;

   Max_Controllers : constant := 16;
   type Controller_Arr is array (1 .. Max_Controllers) of Controller_Acc;
   Controllers : Controller_Arr := [others => null];

   --  Whether Init is still waiting for the devices plugged in at boot.
   --  Devices that come later are not registered, but one that comes back
   --  where a registered one was is taken as it, see Get_Location.
   Is_Booting : Boolean := True with Volatile;

   --  Poll every controller, or one, taking their mutexes.
   procedure Poll_All;
   procedure Poll (Ctrl : Controller_Acc);

   --  Find the controller of a struct tendril_device.
   function Get_Controller (Dev : System.Address) return Controller_Acc;

   --  A key for where a struct tendril_device is plugged: its controller in
   --  the highest byte, then the ports leading to it from the root, one in
   --  each byte, so that keys order devices by where they are.
   function Get_Location (Dev : System.Address) return Unsigned_64;

   --  Completion of an asynchronous operation of the library, which takes
   --  Complete as its done function and the completion as its context.
   type Completion is record
      Is_Done : Boolean;
      Status  : int;
   end record with Convention => C, Volatile;

   procedure Complete (Ctx : System.Address; Status : int)
      with Convention => C;

   --  Poll a controller until a completion is done, letting others take the
   --  controller in between.
   procedure Wait (Ctrl : Controller_Acc; Done : Completion);

   procedure Add_Controller (Dev : Devices.PCI.PCI_Device; HC_Type : int);
   procedure Wait_For_Boot_Devices;

   procedure Put_Line
      (Message  : String;
       C_String : System.Address;
       Suffix   : String := "");
   ----------------------------------------------------------------------------
   --  Library interface, see tendril/tendril.h.
   TENDRIL_OK              : constant := 0;
   TENDRIL_ERR_NO_DEVICE   : constant := 7;
   TENDRIL_ERR_UNSUPPORTED : constant := 3;

   TENDRIL_HC_UHCI : constant := 0;
   TENDRIL_HC_OHCI : constant := 1;
   TENDRIL_HC_EHCI : constant := 2;
   TENDRIL_HC_XHCI : constant := 3;

   type HC_Config is record
      HC_Type   : int;
      Ctx       : System.Address;
      Is_PCI    : Boolean;
      Has_IRQ   : Boolean;
      Quirks    : Unsigned_32;
      Regs_Size : size_t;
   end record with Convention => C;

   function HC_Add (Config : HC_Config; HC : out System.Address) return int
      with Import, Convention => C, External_Name => "tendril_hc_add";

   function HC_Poll (HC : System.Address) return Unsigned_64
      with Import, Convention => C, External_Name => "tendril_hc_poll";

   function HC_Ready (HC : System.Address) return C_bool
      with Import, Convention => C, External_Name => "tendril_hc_ready";

   function HC_Type_Str (HC_Type : int) return System.Address
      with Import, Convention => C, External_Name => "tendril_hc_type_str";

   function Status_Str (Status : int) return System.Address
      with Import, Convention => C, External_Name => "tendril_status_str";

   function Device_HC (Dev : System.Address) return System.Address
      with Import, Convention => C, External_Name => "tendril_device_hc";

   function Device_Parent (Dev : System.Address) return System.Address
      with Import, Convention => C, External_Name => "tendril_device_parent";

   function Device_Port (Dev : System.Address) return Unsigned_8
      with Import, Convention => C, External_Name => "tendril_device_port";
   ----------------------------------------------------------------------------
   --  Glue the library asks for, see tendril/glue.h.
   function Glue_Alloc (Size : size_t) return System.Address
      with Export, Convention => C, External_Name => "tendril_glue_alloc";

   procedure Glue_Free (Ptr : System.Address; Size : size_t)
      with Export, Convention => C, External_Name => "tendril_glue_free";

   function Glue_DMA_Alloc
      (Ctx   : System.Address;
       Size  : size_t;
       Align : size_t;
       DMA32 : C_bool;
       DMA   : out Unsigned_64) return System.Address
      with Export, Convention => C, External_Name => "tendril_glue_dma_alloc";

   procedure Glue_DMA_Free
      (Ctx  : System.Address;
       Ptr  : System.Address;
       Size : size_t)
      with Export, Convention => C, External_Name => "tendril_glue_dma_free";

   function Glue_DMA_Map
      (Ctx  : System.Address;
       Ptr  : System.Address;
       Size : size_t;
       Dir  : int;
       DMA  : out Unsigned_64) return size_t
      with Export, Convention => C, External_Name => "tendril_glue_dma_map";

   procedure Glue_DMA_Unmap
      (Ctx  : System.Address;
       Ptr  : System.Address;
       Size : size_t;
       Dir  : int;
       DMA  : Unsigned_64)
      with Export, Convention => C,
           External_Name => "tendril_glue_dma_unmap";

   procedure Glue_DMA_Barrier
      with Export, Convention => C,
           External_Name => "tendril_glue_dma_barrier";

   function Glue_Read8 (Ctx : System.Address; Offset : Unsigned_32)
      return Unsigned_8
      with Export, Convention => C, External_Name => "tendril_glue_read8";

   function Glue_Read16 (Ctx : System.Address; Offset : Unsigned_32)
      return Unsigned_16
      with Export, Convention => C, External_Name => "tendril_glue_read16";

   function Glue_Read32 (Ctx : System.Address; Offset : Unsigned_32)
      return Unsigned_32
      with Export, Convention => C, External_Name => "tendril_glue_read32";

   procedure Glue_Write8
      (Ctx    : System.Address;
       Offset : Unsigned_32;
       Value  : Unsigned_8)
      with Export, Convention => C, External_Name => "tendril_glue_write8";

   procedure Glue_Write16
      (Ctx    : System.Address;
       Offset : Unsigned_32;
       Value  : Unsigned_16)
      with Export, Convention => C, External_Name => "tendril_glue_write16";

   procedure Glue_Write32
      (Ctx    : System.Address;
       Offset : Unsigned_32;
       Value  : Unsigned_32)
      with Export, Convention => C, External_Name => "tendril_glue_write32";

   function Glue_PCI_Read8 (Ctx : System.Address; Offset : Unsigned_16)
      return Unsigned_8
      with Export, Convention => C, External_Name => "tendril_glue_pci_read8";

   function Glue_PCI_Read16 (Ctx : System.Address; Offset : Unsigned_16)
      return Unsigned_16
      with Export, Convention => C,
           External_Name => "tendril_glue_pci_read16";

   function Glue_PCI_Read32 (Ctx : System.Address; Offset : Unsigned_16)
      return Unsigned_32
      with Export, Convention => C,
           External_Name => "tendril_glue_pci_read32";

   procedure Glue_PCI_Write8
      (Ctx    : System.Address;
       Offset : Unsigned_16;
       Value  : Unsigned_8)
      with Export, Convention => C,
           External_Name => "tendril_glue_pci_write8";

   procedure Glue_PCI_Write16
      (Ctx    : System.Address;
       Offset : Unsigned_16;
       Value  : Unsigned_16)
      with Export, Convention => C,
           External_Name => "tendril_glue_pci_write16";

   procedure Glue_PCI_Write32
      (Ctx    : System.Address;
       Offset : Unsigned_16;
       Value  : Unsigned_32)
      with Export, Convention => C,
           External_Name => "tendril_glue_pci_write32";

   function Glue_PCI_Find_Read8
      (Ctx    : System.Address;
       Vendor : Unsigned_16;
       Device : Unsigned_16;
       Offset : Unsigned_16;
       Value  : out Unsigned_8) return C_bool
      with Export, Convention => C,
           External_Name => "tendril_glue_pci_find_read8";

   function Glue_Time_NS return Unsigned_64
      with Export, Convention => C, External_Name => "tendril_glue_time_ns";

   procedure Glue_Lock (Ctx : System.Address)
      with Export, Convention => C, External_Name => "tendril_glue_lock";

   procedure Glue_Unlock (Ctx : System.Address)
      with Export, Convention => C, External_Name => "tendril_glue_unlock";

   procedure Glue_Log (Level : int; Message : System.Address)
      with Export, Convention => C, External_Name => "tendril_glue_log";
end Devices.USB;
