--  ipc-socket.adb: Socket creation and management.
--  Copyright (C) 2025 streaksu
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

with Ada.Unchecked_Conversion;
with Ada.Unchecked_Deallocation;
with Scheduler;
with Networking.IPv4;
with Networking.Interfaces;
with Networking.TCP;

package body IPC.Socket is
   pragma Suppress (All_Checks); --  Unit passes AoRTE checks.

   use type Networking.IPv4_Address;
   use type Networking.TCP.TCP_State;

   procedure Free is new Ada.Unchecked_Deallocation (Socket, Socket_Acc);
   procedure Free is new Ada.Unchecked_Deallocation
      (Operation_Data, Operation_Data_Acc);

   function Failed_Read
      (Handle : Networking.Stack.TCP_Conn_Handle;
       Cut    : Boolean) return Socket_Status
   is (if Cut then Is_Interrupted
       elsif Networking.Stack.TCP_Get_State (Handle) =
         Networking.TCP.State_Closed
       then Is_Reset
       else Would_Block);

   function Create (Dom : Domain; Kind : DataType) return Socket_Acc is
   begin
      case Dom is
         when IPv4 =>
            case Kind is
               when Stream =>
                  return new Socket'
                   (Mutex            => Synchronization.Unlocked_Mutex,
                    Dom              => IPv4,
                    Kind             => Stream,
                    IPv4_Local_Addr  => [others => 0],
                    IPv4_Local_Port  => 0,
                    IPv4_Remote_Addr => [others => 0],
                    IPv4_Remote_Port => 0,
                    IPv4_TCP_Handle  => Networking.Stack.Invalid_TCP_Handle,
                    IPv4_Is_Listener => False);
               when Datagram =>
                  return new Socket'
                   (Mutex            => Synchronization.Unlocked_Mutex,
                    Dom              => IPv4,
                    Kind             => Datagram,
                    IPv4_Local_Addr  => [others => 0],
                    IPv4_Local_Port  => 0,
                    IPv4_Remote_Addr => [others => 0],
                    IPv4_Remote_Port => 0,
                    IPv4_Is_Bound    => False,
                    IPv4_UDP_Handle  => Networking.Stack.Invalid_UDP_Handle);
               when Raw =>
                  return new Socket'
                   (Mutex            => Synchronization.Unlocked_Mutex,
                    Dom              => IPv4,
                    Kind             => Raw,
                    IPv4_Local_Addr  => [others => 0],
                    IPv4_Local_Port  => 0,
                    IPv4_Remote_Addr => [others => 0],
                    IPv4_Remote_Port => 0);
            end case;
         when UNIX =>
            case Kind is
               when Stream =>
                  return new Socket'
                   (Mutex          => Synchronization.Unlocked_Mutex,
                    Dom            => UNIX,
                    Kind            => Stream,
                    Has_Credentials => False,
                    Cred_PID => 0,
                    Cred_UID => 0,
                    Cred_GID => 0,
                    Do_Credential_Reporting => False,
                    Is_Listener    => False,
                    Connected      => null,
                    Pending_Accept => null,
                    Established    => null,
                    Peer_Closed    => False,
                    Data           => [others => 0],
                    Data_Length    => 0);
               when Datagram =>
                  return new Socket'
                   (Mutex            => Synchronization.Unlocked_Mutex,
                    Dom              => UNIX,
                    Kind              => Datagram,
                    Has_Credentials => False,
                    Cred_PID => 0,
                    Cred_UID => 0,
                    Cred_GID => 0,
                    Do_Credential_Reporting => False,
                    Simple_Connected => null,
                    Connected_Path   => [others => ' '],
                    Connected_Len    => 0,
                    Data             => [others => 0],
                    Data_Length      => 0);
               when Raw =>
                  return null;
            end case;
      end case;
   end Create;

   function Get_Domain (Sock : Socket_Acc) return Domain is
   begin
      return Sock.Dom;
   end Get_Domain;

   function Get_Type (Sock : Socket_Acc) return DataType is
   begin
      return Sock.Kind;
   end Get_Type;

   procedure Close (To_Close : in out Socket_Acc) is
      TCP_Handle : Networking.Stack.TCP_Conn_Handle;
      UDP_Handle : Networking.Stack.UDP_Socket_Handle;
   begin
      Synchronization.Seize (To_Close.Mutex);
      case To_Close.Dom is
         when IPv4 =>
            case To_Close.Kind is
               when Stream =>
                  if To_Close.IPv4_TCP_Handle /=
                     Networking.Stack.Invalid_TCP_Handle
                  then
                     TCP_Handle := To_Close.IPv4_TCP_Handle;
                     Networking.Stack.TCP_Close (TCP_Handle);
                  end if;
               when Datagram =>
                  if To_Close.IPv4_UDP_Handle /=
                     Networking.Stack.Invalid_UDP_Handle
                  then
                     UDP_Handle := To_Close.IPv4_UDP_Handle;
                     Networking.Stack.UDP_Close (UDP_Handle);
                  end if;
               when Raw =>
                  null;
            end case;
         when UNIX =>
            Inner_UNIX_Close (To_Close);
      end case;
      Free (To_Close);
   end Close;

   procedure Poll
      (Sock      : Socket_Acc;
       Can_Read  : out Boolean;
       Can_Write : out Boolean;
       Is_Broken : out Boolean;
       Is_Error  : out Boolean)
   is
      State : Networking.TCP.TCP_State;
   begin
      Synchronization.Seize (Sock.Mutex);
      case Sock.Dom is
         when IPv4 =>
            --  For TCP stream sockets, check connection state.
            if Sock.Kind = Stream then
               if Sock.IPv4_TCP_Handle /= Networking.Stack.Invalid_TCP_Handle
               then
                  Networking.Stack.TCP_Take_Frames (Sock.IPv4_TCP_Handle);
                  --  Connected TCP socket can write.
                  Can_Write := True;
                  --  Check if there's data to read in recv buffer.
                  Can_Read := Networking.Stack.TCP_Has_Data
                     (Sock.IPv4_TCP_Handle);
                  --  Check if connection is closed/closing.
                  State := Networking.Stack.TCP_Get_State
                     (Sock.IPv4_TCP_Handle);
                  if State = Networking.TCP.State_Close_Wait or else
                     State = Networking.TCP.State_Closed
                  then
                     --  Peer closed, report as readable (will return EOF).
                     Can_Read := True;
                     Is_Broken := True;
                  else
                     Is_Broken := False;
                  end if;
               else
                  Can_Read  := False;
                  Can_Write := False;
                  Is_Broken := False;
               end if;
            elsif Sock.Kind = Datagram then
               --  UDP sockets can always write.
               Can_Write := True;
               --  Check if there's data to read.
               if Sock.IPv4_Is_Bound and then
                  Sock.IPv4_UDP_Handle /= Networking.Stack.Invalid_UDP_Handle
               then
                  Networking.Stack.UDP_Take_Frames (Sock.IPv4_UDP_Handle);
                  Can_Read :=
                     Networking.Stack.UDP_Has_Data (Sock.IPv4_UDP_Handle);
               else
                  Can_Read := False;
               end if;
               Is_Broken := False;
            else
               --  Raw sockets.
               Can_Read  := False;
               Can_Write := True;
               Is_Broken := False;
            end if;
            Is_Error  := False;
         when UNIX =>
            Inner_UNIX_Poll (Sock, Can_Read, Can_Write, Is_Broken, Is_Error);
      end case;
      Synchronization.Release (Sock.Mutex);
   end Poll;

   function Wait_Key (Sock : Socket_Acc) return System.Address is
      pragma SPARK_Mode (Off);
      function To_Key is new Ada.Unchecked_Conversion
         (Socket_Acc, System.Address);
   begin
      if Sock.Dom = UNIX then
         return To_Key (Sock);
      else
         return System.Null_Address;
      end if;
   end Wait_Key;

   procedure Read
      (Sock        : Socket_Acc;
       Data        : out Devices.Operation_Data;
       Is_Blocking : Boolean;
       Ret_Count   : out Natural;
       Success     : out Socket_Status)
   is
   begin
      case Sock.Dom is
         when IPv4 =>
            Inner_IPv4_Read (Sock, Data, Is_Blocking, Ret_Count, Success);
         when UNIX =>
            Inner_UNIX_Read (Sock, Data, Is_Blocking, Ret_Count, Success);
      end case;
   end Read;

   procedure Write
      (Sock        : Socket_Acc;
       Data        : Devices.Operation_Data;
       Is_Blocking : Boolean;
       Ret_Count   : out Natural;
       Success     : out Socket_Status)
   is
   begin
      case Sock.Dom is
         when IPv4 =>
            Inner_IPv4_Write (Sock, Data, Is_Blocking, Ret_Count, Success);
         when UNIX =>
            Inner_UNIX_Write (Sock, Data, Is_Blocking, Ret_Count, Success);
      end case;
   end Write;

   procedure Shutdown
      (Sock             : Socket_Acc;
       Do_Receptions    : Boolean;
       Do_Transmissions : Boolean;
       Success          : out Boolean)
   is
   begin
      Synchronization.Seize (Sock.Mutex);
      case Sock.Dom is
         when IPv4 =>
            Success := False;
         when UNIX =>
            Inner_UNIX_Shutdown
               (Sock, Do_Receptions, Do_Transmissions, Success);
      end case;
      Synchronization.Release (Sock.Mutex);
   end Shutdown;

   procedure Is_Listening (Sock : Socket_Acc; Is_Listening : out Boolean) is
   begin
      Synchronization.Seize (Sock.Mutex);
      Is_Listening := Sock.Is_Listener;
      Synchronization.Release (Sock.Mutex);
   end Is_Listening;

   procedure Listen
      (Sock    : Socket_Acc;
       Backlog : Natural;
       Success : out Boolean)
   is
      pragma Unreferenced (Backlog);
   begin
      Synchronization.Seize (Sock.Mutex);
      Sock.Is_Listener := True;
      Synchronization.Release (Sock.Mutex);
      Success := True;
   end Listen;

   procedure Accept_Connection
      (Sock          : Socket_Acc;
       Is_Blocking   : Boolean := True;
       PID, UID, GID : Unsigned_32;
       Result        : out Socket_Acc)
   is
      Path : String (1 .. 0);
      Len  : Natural;
   begin
      --  The UNIX overload locks the socket itself.
      case Sock.Dom is
         when IPv4 =>
            Result := null;
         when UNIX =>
            Accept_Connection
               (Sock, Is_Blocking, Path, Len, PID, UID, GID, Result);
      end case;
   end Accept_Connection;

   procedure Pipe_Socket (Sock : Socket_Acc; Result : out Socket_Acc) is
   begin
      Synchronization.Seize (Sock.Mutex);
      case Sock.Dom is
         when IPv4 =>
            Result := null;
         when UNIX =>
            Direct_Connection (Sock, Result);
      end case;
      Synchronization.Release (Sock.Mutex);
   end Pipe_Socket;
   ----------------------------------------------------------------------------
   procedure Get_Bound
      (Sock    : Socket_Acc;
       Addr    : out Networking.IPv4_Address;
       Port    : out Networking.IPv4_Port;
       Success : out Boolean)
   is
      pragma Unreferenced (Sock);
   begin
      Addr := [others => 0];
      Port := 0;
      Success := False;
   end Get_Bound;

   procedure Get_Peer
      (Sock    : Socket_Acc;
       Addr    : out Networking.IPv4_Address;
       Port    : out Networking.IPv4_Port;
       Success : out Boolean)
   is
      pragma Unreferenced (Sock);
   begin
      Addr := [others => 0];
      Port := 0;
      Success := False;
   end Get_Peer;

   procedure Bind
      (Sock    : Socket_Acc;
       Addr    : Networking.IPv4_Address;
       Port    : Networking.IPv4_Port;
       Success : out Boolean)
   is
      Handle : Networking.Stack.UDP_Socket_Handle;
   begin
      case Sock.Kind is
         when Datagram =>
            Networking.Stack.UDP_Bind
               (Local_IP   => Addr,
                Local_Port => Unsigned_16 (Port),
                Handle     => Handle,
                Success    => Success);
            if Success then
               Sock.IPv4_Local_Addr := Addr;
               Sock.IPv4_Local_Port := Port;
               Sock.IPv4_Is_Bound := True;
               Sock.IPv4_UDP_Handle := Handle;
            end if;
         when others =>
            Success := False;
      end case;
   end Bind;

   procedure Connect
      (Sock    : Socket_Acc;
       Addr    : Networking.IPv4_Address;
       Port    : Networking.IPv4_Port;
       Success : out Boolean)
   is
      Local_IP : Networking.IPv4_Address;
      Handle   : Networking.Stack.TCP_Conn_Handle;
      Dev      : Devices.Device_Handle;
   begin
      case Sock.Kind is
         when Stream =>
            --  Get our local IP from a suitable interface.
            Networking.Interfaces.Get_Suitable_Interface
               (IP         => Addr,
                Interfaced => Dev);

            if Dev /= Devices.Error_Handle then
               Networking.Interfaces.Get_Interface_Address (Dev, Local_IP);
            else
               --  No suitable interface found, fail.
               Local_IP := [0, 0, 0, 0];
            end if;

            --  Check if we have a valid local IP.
            if Local_IP = Networking.IPv4_Address'(0, 0, 0, 0) then
               Success := False;
               return;
            end if;

            Sock.IPv4_Local_Addr := Local_IP;
            Sock.IPv4_Remote_Addr := Addr;
            Sock.IPv4_Remote_Port := Port;

            --  Establish TCP connection.
            Networking.Stack.TCP_Connect
               (Local_IP    => Local_IP,
                Local_Port  => Unsigned_16 (Sock.IPv4_Local_Port),
                Remote_IP   => Addr,
                Remote_Port => Unsigned_16 (Port),
                Handle      => Handle,
                Success     => Success);

            if Success then
               Sock.IPv4_TCP_Handle := Handle;
            end if;
         when Datagram =>
            --  For UDP, just cache the address for sendto default.
            Sock.IPv4_Remote_Addr := Addr;
            Sock.IPv4_Remote_Port := Port;
            Success := True;
         when Raw =>
            Sock.IPv4_Remote_Addr := Addr;
            Sock.IPv4_Remote_Port := Port;
            Success := True;
      end case;
   end Connect;

   procedure Accept_Connection
      (Sock         : Socket_Acc;
       Is_Blocking  : Boolean := True;
       Peer_Address : out Networking.IPv4_Address;
       Peer_Port    : out Networking.IPv4_Port;
       Result       : out Socket_Acc)
   is
      pragma Unreferenced (Sock);
      pragma Unreferenced (Is_Blocking);
   begin
      Peer_Address := [others => 0];
      Peer_Port := 0;
      Result := null;
   end Accept_Connection;

   procedure Read
      (Sock        : Socket_Acc;
       Data        : out Devices.Operation_Data;
       Is_Blocking : Boolean;
       Ret_Count   : out Natural;
       Addr        : out Networking.IPv4_Address;
       Port        : out Networking.IPv4_Port;
       Success     : out Socket_Status)
   is
      Succ : Devices.Dev_Status;
      Dev  : Devices.Device_Handle;
      Src  : Networking.IPv4_Address;
      Hdr_Size : constant Natural := Networking.IPv4.IPv4_Packet_Header'Size;
      Recv_Src_IP   : Networking.IPv4_Address;
      Recv_Src_Port : Unsigned_16;
      UDP_Success   : Boolean;
      UDP_Cut       : Boolean;
   begin
      --  Initialize output parameters.
      Addr := [others => 0];
      Port := 0;
      case Sock.Kind is
         when Raw =>
            --  Use the socket's local address to find interface.
            Networking.Interfaces.Get_Suitable_Interface
               (Sock.IPv4_Local_Addr, Dev);
            if Dev = Devices.Error_Handle then
               Data      := [others => 0];
               Ret_Count := 0;
               Success   := Would_Block;
               return;
            end if;
            Networking.Interfaces.Get_Interface_Address (Dev, Src);

            --  A read that failed or holds less than a header gives nothing.
            Devices.Read (Dev, 0, Data, Ret_Count, Succ);
            if Succ /= Devices.Dev_Success or Ret_Count < Hdr_Size / 8 then
               Ret_Count := 0;
               Success   :=
                  (if Succ = Devices.Dev_Interrupted then Is_Interrupted
                   else Would_Block);
               return;
            end if;
            Data (Data'First .. Data'Last - (Hdr_Size / 8)) :=
               Data (Data'First + (Hdr_Size / 8) .. Data'Last);
            Ret_Count := Ret_Count - (Hdr_Size / 8);
            Success := Plain_Success;
         when Stream =>
            --  TCP socket read.
            declare
               TCP_Success, Cut : Boolean;
            begin
               Networking.Stack.TCP_Recv
                  (Handle      => Sock.IPv4_TCP_Handle,
                   Data        => Data,
                   Received    => Ret_Count,
                   Is_Blocking => Is_Blocking,
                   Success     => TCP_Success,
                   Interrupted => Cut);
               if TCP_Success then
                  --  TCP doesn't return source address per-read.
                  Addr := Sock.IPv4_Remote_Addr;
                  Port := Sock.IPv4_Remote_Port;
                  Success := Plain_Success;
               else
                  Data := [others => 0];
                  Ret_Count := 0;
                  Success := Failed_Read (Sock.IPv4_TCP_Handle, Cut);
               end if;
            end;
         when Datagram =>
            --  Auto-bind to ephemeral port if not already bound.
            if not Sock.IPv4_Is_Bound or else
               Sock.IPv4_UDP_Handle = Networking.Stack.Invalid_UDP_Handle
            then
               declare
                  Bind_Handle  : Networking.Stack.UDP_Socket_Handle;
                  Bind_Success : Boolean;
               begin
                  Networking.Stack.UDP_Bind
                     (Local_IP   => [0, 0, 0, 0],
                      Local_Port => 0,  --  Will assign ephemeral.
                      Handle     => Bind_Handle,
                      Success    => Bind_Success);
                  if not Bind_Success then
                     Data := [others => 0];
                     Ret_Count := 0;
                     Success := Would_Block;
                     return;
                  end if;
                  Sock.IPv4_Is_Bound := True;
                  Sock.IPv4_UDP_Handle := Bind_Handle;
               end;
            end if;
            Networking.Stack.UDP_Recvfrom
               (Handle      => Sock.IPv4_UDP_Handle,
                Data        => Data,
                Received    => Ret_Count,
                Src_IP      => Recv_Src_IP,
                Src_Port    => Recv_Src_Port,
                Is_Blocking => Is_Blocking,
                Success     => UDP_Success,
                Interrupted => UDP_Cut);
            if UDP_Success then
               --  Return the source address to userspace.
               Addr := Recv_Src_IP;
               Port := Networking.IPv4_Port (Recv_Src_Port);
               Success := Plain_Success;
            else
               Success := (if UDP_Cut then Is_Interrupted else Would_Block);
            end if;
      end case;
   end Read;

   procedure Write
      (Sock      : Socket_Acc;
       Data      : Devices.Operation_Data;
       Ret_Count : out Natural;
       Addr      : Networking.IPv4_Address;
       Port      : Networking.IPv4_Port;
       Success   : out Socket_Status)
   is
      Succ : Devices.Dev_Status;
      Dev  : Devices.Device_Handle;
      Tmp_Data : Operation_Data_Acc;
      Src  : Networking.IPv4_Address;
      Hdr  : Networking.IPv4.IPv4_Packet_Header;
      UDP_Success : Boolean;

      pragma Warnings (Off, "storage order");
      Hdr_Data : Operation_Data (1 .. Hdr'Size / 8)
         with Import, Address => Hdr'Address;
      pragma Warnings (On, "storage order");
   begin
      case Sock.Kind is
         when Raw =>
            --  The data goes out as one packet, whose length must fit the 16
            --  bits of its header.
            if Data'Length >
               Natural (Unsigned_16'Last) - Networking.IPv4.Header_Size
            then
               Ret_Count := 0;
               Success   := Is_Too_Big;
               return;
            end if;

            Networking.Interfaces.Get_Suitable_Interface (Addr, Dev);
            if Dev = Devices.Error_Handle then
               Ret_Count := 0;
               Success   := Would_Block;
               return;
            end if;
            Networking.Interfaces.Get_Interface_Address (Dev, Src);

            Hdr := Networking.IPv4.Generate_Header (Src, Addr, Data'Length, 0);
            Tmp_Data := new Operation_Data'
               [1 .. Data'Length + (Hdr'Size / 8) => 0];
            Tmp_Data (1 .. Hdr_Data'Length) := Hdr_Data;
            Tmp_Data (Hdr_Data'Length + 1 .. Tmp_Data'Last) := Data;

            Devices.Write (Dev, 0, Tmp_Data.all, Ret_Count, Succ);
            Free (Tmp_Data);

            if Succ = Devices.Dev_Success then
               Success := Plain_Success;
            else
               Success := Would_Block;
            end if;
         when Datagram =>
            --  Auto-bind to ephemeral port if not already bound.
            if not Sock.IPv4_Is_Bound or else
               Sock.IPv4_UDP_Handle = Networking.Stack.Invalid_UDP_Handle
            then
               declare
                  Bind_Handle  : Networking.Stack.UDP_Socket_Handle;
                  Bind_Success : Boolean;
               begin
                  Networking.Stack.UDP_Bind
                     (Local_IP   => [0, 0, 0, 0],
                      Local_Port => 0,  --  Will assign ephemeral.
                      Handle     => Bind_Handle,
                      Success    => Bind_Success);
                  if not Bind_Success then
                     Ret_Count := 0;
                     Success := Would_Block;
                     return;
                  end if;
                  Sock.IPv4_Is_Bound := True;
                  Sock.IPv4_UDP_Handle := Bind_Handle;
               end;
            end if;
            Networking.Stack.UDP_Sendto
               (Handle    => Sock.IPv4_UDP_Handle,
                Dest_IP   => Addr,
                Dest_Port => Unsigned_16 (Port),
                Data      => Data,
                Sent      => Ret_Count,
                Success   => UDP_Success);
            if UDP_Success then
               Success := Plain_Success;
            else
               Success := Would_Block;
            end if;
         when others =>
            Ret_Count := 0;
            Success := Is_Bad_Type;
      end case;
   end Write;
   ----------------------------------------------------------------------------
   procedure Get_Bound
      (Sock    : Socket_Acc;
       Path    : out String;
       Length  : out Natural;
       Success : out Boolean)
   is
      pragma SPARK_Mode (Off);
   begin
      Path    := [others => ' '];
      Length  := 0;
      Success := False;

      Synchronization.Seize (UNIX_Bound_Mutex);
      for Ent of UNIX_Bound_Sockets loop
         if Ent.Sock = Sock then
            Path (Path'First .. Path'First + Ent.Path_Len - 1) :=
               Ent.Path (1 .. Ent.Path_Len);
            Length  := Ent.Path_Len;
            Success := True;
            exit;
         end if;
      end loop;
      Synchronization.Release (UNIX_Bound_Mutex);
   end Get_Bound;

   procedure Get_Peer
      (Sock    : Socket_Acc;
       Path    : out String;
       Length  : out Natural;
       Success : out Boolean)
   is
      pragma SPARK_Mode (Off);
   begin
      Path    := [others => ' '];
      Length  := 0;
      Success := False;

      Synchronization.Seize (UNIX_Bound_Mutex);
      for Ent of UNIX_Bound_Sockets loop
         if Ent.Sock = Sock.Established then
            if Path'Length >= Ent.Path_Len then
               Path (Path'First .. Path'First + Ent.Path_Len - 1) :=
                  Ent.Path (1 .. Ent.Path_Len);
            else
               Path := Ent.Path (1 .. Path'Length);
            end if;
            Length  := Ent.Path_Len;
            Success := True;
            exit;
         end if;
      end loop;
      Synchronization.Release (UNIX_Bound_Mutex);
   end Get_Peer;

   procedure Bind (Sock : Socket_Acc; Path : String; Success : out Boolean) is
      pragma SPARK_Mode (Off);
   begin
      Success := False;

      if Path'Length = 0 or Path'Length > Bind_Path_Max then
         return;
      end if;

      Synchronization.Seize (UNIX_Bound_Mutex);

      for Ent of UNIX_Bound_Sockets loop
         if Ent.Sock = Sock then
            goto Cleanup;
         end if;
      end loop;
      for Ent of UNIX_Bound_Sockets loop
         if Ent.Sock = null then
            Ent.Sock := Sock;
            Ent.Path (1 .. Path'Length) := Path;
            Ent.Path_Len := Path'Length;
            Success := True;
            goto Cleanup;
         end if;
      end loop;

   <<Cleanup>>
      Synchronization.Release (UNIX_Bound_Mutex);
   end Bind;

   procedure Connect
      (Sock    : Socket_Acc;
       Path    : String;
       PID     : Unsigned_32;
       UID     : Unsigned_32;
       GID     : Unsigned_32;
       Success : out Boolean)
   is
      pragma SPARK_Mode (Off);
      To_Connect   : Socket_Acc;
      Listener_Key : System.Address := System.Null_Address;
      Registered, Registered_2 : Boolean;
   begin
      --  The key of the listener is taken while the lock keeps it bound, as
      --  it may be freed once it is not.
      Synchronization.Seize (UNIX_Bound_Mutex);
      To_Connect := Get_Bound (Path);
      if To_Connect /= null then
         Listener_Key := Wait_Key (To_Connect);
      end if;
      Synchronization.Release (UNIX_Bound_Mutex);

      if To_Connect = null then
         Success := False;
         return;
      end if;

      case Sock.Kind is
         when Stream =>
            Sock.Connected := To_Connect;

            --  Offer to the listener and then wait for it to take us.
            Scheduler.Begin_Wait;
            Scheduler.Add_Wait_Key (Listener_Key, Registered);
            Scheduler.Add_Wait_Key (Wait_Key (Sock), Registered_2);
            Registered := Registered and Registered_2;
            loop
               Scheduler.Clear_Wake;
               Synchronization.Seize (UNIX_Bound_Mutex);
               if Get_Bound (Path) /= To_Connect or Scheduler.Is_Doomed then
                  Synchronization.Release (UNIX_Bound_Mutex);
                  Scheduler.End_Wait;
                  Sock.Connected := null;
                  Success        := False;
                  return;
               elsif To_Connect.Pending_Accept = null then
                  To_Connect.Pending_Accept := Sock;
                  Synchronization.Release (UNIX_Bound_Mutex);
                  exit;
               end if;
               Synchronization.Release (UNIX_Bound_Mutex);
               Scheduler.Wait_Event
                  (Scheduler.No_Deadline,
                   (if Registered then Scheduler.Woken_Sleep_Micros
                    else Scheduler.Polled_Sleep_Micros));
            end loop;
            Scheduler.Wake_Event (Listener_Key);

            --  Queued, and now waiting to be taken.
            loop
               Scheduler.Clear_Wake;
               exit when Sock.Pending_Accept /= null or Scheduler.Is_Doomed;
               if Sock.Peer_Closed then
                  --  Only a listener that went while we sat in its queue is a
                  --  refusal, otherwise its EOF.
                  if Sock.Connected = null then
                     Scheduler.End_Wait;
                     Sock.Peer_Closed := False;
                     Success          := False;
                     return;
                  end if;
                  exit;
               end if;
               Scheduler.Wait_Event
                  (Scheduler.No_Deadline,
                   (if Registered then Scheduler.Woken_Sleep_Micros
                    else Scheduler.Polled_Sleep_Micros));
            end loop;
            Scheduler.End_Wait;
         when others =>
            Sock.Connected_Path (1 .. Path'Length) := Path;
            Sock.Connected_Len := Path'Length;
      end case;

      Sock.Has_Credentials := True;
      Sock.Cred_GID := GID;
      Sock.Cred_UID := UID;
      Sock.Cred_PID := PID;
      Success := True;
   end Connect;

   procedure Accept_Connection
      (Sock                : Socket_Acc;
       Is_Blocking         : Boolean := True;
       Peer_Address        : out String;
       Peer_Address_Length : out Natural;
       PID, UID, GID       : Unsigned_32;
       Result              : out Socket_Acc)
   is
      pragma SPARK_Mode (Off);
      Tmp        : Socket_Acc;
      Peer_Key   : System.Address;
      Registered : Boolean;
   begin
      Peer_Address        := [others => ' '];
      Peer_Address_Length := 0;
      Result              := null;

      Synchronization.Seize (Sock.Mutex);

      if Sock.Is_Listener then
         Scheduler.Begin_Wait;
         Scheduler.Add_Wait_Key (Wait_Key (Sock), Registered);
         loop
            Scheduler.Clear_Wake;
            Synchronization.Seize (UNIX_Bound_Mutex);
            if Sock.Pending_Accept /= null then
               Result := Create
                  (Sock.Pending_Accept.Dom,
                   Sock.Pending_Accept.Kind);

               Tmp := Sock.Pending_Accept;
               Result.Established := Sock;
               Tmp.Pending_Accept := Result;
               Result.Pending_Accept := Tmp;
               Sock.Pending_Accept := null;

               Result.Has_Credentials := True;
               Result.Cred_GID := GID;
               Result.Cred_UID := UID;
               Result.Cred_PID := PID;

               Peer_Key := Wait_Key (Tmp);
               Synchronization.Release (UNIX_Bound_Mutex);

               --  Wake the peer, and those waiting for room in the queue.
               Scheduler.Wake_Event (Peer_Key);
               Scheduler.Wake_Event (Wait_Key (Sock));
               exit;
            end if;
            Synchronization.Release (UNIX_Bound_Mutex);
            exit when not Is_Blocking or Scheduler.Is_Doomed;
            Scheduler.Wait_Event
               (Scheduler.No_Deadline,
                (if Registered then Scheduler.Woken_Sleep_Micros
                 else Scheduler.Polled_Sleep_Micros));
         end loop;
         Scheduler.End_Wait;
      end if;

      Synchronization.Release (Sock.Mutex);
   end Accept_Connection;

   procedure Direct_Connection (Sock : Socket_Acc; Result : out Socket_Acc) is
      pragma SPARK_Mode (Off);
   begin
      Result := Create (Sock.Dom, Sock.Kind);
      if Result = null then
         return;
      elsif Sock.Kind = Stream then
         Result.Pending_Accept := Sock;
         Sock.Pending_Accept   := Result;
      else
         Result.Simple_Connected := Sock;
         Sock.Simple_Connected   := Result;
      end if;
   end Direct_Connection;

   procedure Read
      (Sock          : Socket_Acc;
       Data          : out Devices.Operation_Data;
       Is_Blocking   : Boolean;
       Ret_Count     : out Natural;
       Path          : String;
       PID, UID, GID : Unsigned_32;
       Success       : out Socket_Status)
   is
      pragma SPARK_Mode (Off);
      pragma Unreferenced (Path, PID, UID, GID);
   begin
      --  What is read comes from the socket's own buffer, whoever sent it.
      Inner_UNIX_Read (Sock, Data, Is_Blocking, Ret_Count, Success);
   end Read;

   procedure Write
      (Sock          : Socket_Acc;
       Data          : Devices.Operation_Data;
       Is_Blocking   : Boolean;
       Ret_Count     : out Natural;
       Path          : String;
       PID, UID, GID : Unsigned_32;
       Success       : out Socket_Status)
   is
      pragma SPARK_Mode (Off);
      pragma Unreferenced (PID, UID, GID);
      Target : Socket_Acc;
   begin
      --  A connected stream ignores the address, and a datagram goes to the
      --  socket bound at it alone.
      if Sock.Kind = Stream then
         Inner_UNIX_Write (Sock, Data, Is_Blocking, Ret_Count, Success);
      else
         Synchronization.Seize (UNIX_Bound_Mutex);
         Target := Get_Bound (Path);
         Deliver_Datagram (Target, Data, Ret_Count, Success);
         Synchronization.Release (UNIX_Bound_Mutex);
      end if;
   end Write;

   procedure Get_Peer_Credentials
      (Sock    : Socket_Acc;
       PID     : out Unsigned_32;
       UID     : out Unsigned_32;
       GID     : out Unsigned_32;
       Success : out Socket_Status)
   is
   begin
      PID := 0;
      GID := 0;
      UID := 0;
      Success := Is_Bad_Type;

      --  Only a stream socket has a peer whose credentials it keeps.
      if Sock.Dom /= UNIX or else Sock.Kind /= Stream then
         return;
      end if;

      Synchronization.Seize (Sock.Mutex);
      Synchronization.Seize (UNIX_Bound_Mutex);
      if Sock.Pending_Accept /= null and then
         Sock.Pending_Accept.Has_Credentials
      then
         PID := Sock.Pending_Accept.Cred_PID;
         UID := Sock.Pending_Accept.Cred_UID;
         GID := Sock.Pending_Accept.Cred_GID;
         Success := Plain_Success;
      end if;
      Synchronization.Release (UNIX_Bound_Mutex);
      Synchronization.Release (Sock.Mutex);
   end Get_Peer_Credentials;

   procedure Get_Credential_Reporting (Sock : Socket_Acc; Enable : out Boolean)
   is
   begin
      if Sock.Dom = UNIX then
         Synchronization.Seize (Sock.Mutex);
         Enable := Sock.Do_Credential_Reporting;
         Synchronization.Release (Sock.Mutex);
      else
         Enable := False;
      end if;
   end Get_Credential_Reporting;

   procedure Set_Credential_Reporting (Sock : Socket_Acc; Enable : Boolean) is
   begin
      if Sock.Dom = UNIX then
         Synchronization.Seize (Sock.Mutex);
         Sock.Do_Credential_Reporting := Enable;
         Synchronization.Release (Sock.Mutex);
      end if;
   end Set_Credential_Reporting;

   procedure Set_Recv_Timeout
      (Sock : Socket_Acc;
       Timeout : Time.Timestamp;
       Success : out Boolean)
   is
   begin
      Success := Sock /= null;
      if not Success then
         return;
      end if;

      --  UDP or UNIX don't support timeout yet, silently accept.
      case Sock.Dom is
         when IPv4 =>
            if Sock.Kind = Stream then
               --  Set timeout on TCP connection.
               Networking.Stack.TCP_Set_Recv_Timeout
                  (Sock.IPv4_TCP_Handle, Timeout, Success);
            end if;
         when UNIX =>
            null;
      end case;
   end Set_Recv_Timeout;
   ----------------------------------------------------------------------------
   procedure Inner_IPv4_Read
      (Sock        : Socket_Acc;
       Data        : out Devices.Operation_Data;
       Is_Blocking : Boolean;
       Ret_Count   : out Natural;
       Success     : out Socket_Status)
   is
      TCP_Success, Cut : Boolean;
   begin
      case Sock.Kind is
         when Stream =>
            if Sock.IPv4_TCP_Handle = Networking.Stack.Invalid_TCP_Handle then
               Data := [others => 0];
               Ret_Count := 0;
               Success := Is_Bad_Type;
               return;
            end if;
            Networking.Stack.TCP_Recv
               (Handle      => Sock.IPv4_TCP_Handle,
                Data        => Data,
                Received    => Ret_Count,
                Is_Blocking => Is_Blocking,
                Success     => TCP_Success,
                Interrupted => Cut);
            if TCP_Success then
               Success := Plain_Success;
            else
               Success := Failed_Read (Sock.IPv4_TCP_Handle, Cut);
            end if;
         when others =>
            Read
               (Sock        => Sock,
                Data        => Data,
                Is_Blocking => Is_Blocking,
                Ret_Count   => Ret_Count,
                Addr        => Sock.IPv4_Remote_Addr,
                Port        => Sock.IPv4_Remote_Port,
                Success     => Success);
      end case;
   end Inner_IPv4_Read;

   procedure Inner_IPv4_Write
      (Sock        : Socket_Acc;
       Data        : Devices.Operation_Data;
       Is_Blocking : Boolean;
       Ret_Count   : out Natural;
       Success     : out Socket_Status)
   is
      TCP_Success : Boolean;
   begin
      case Sock.Kind is
         when Stream =>
            if Sock.IPv4_TCP_Handle = Networking.Stack.Invalid_TCP_Handle then
               Ret_Count := 0;
               Success := Is_Bad_Type;
               return;
            end if;
            Networking.Stack.TCP_Send
               (Handle      => Sock.IPv4_TCP_Handle,
                Data        => Data,
                Is_Blocking => Is_Blocking,
                Sent        => Ret_Count,
                Success     => TCP_Success);
            if TCP_Success then
               Success := Plain_Success;
            else
               Success := Would_Block;
            end if;
         when others =>
            Write
               (Sock      => Sock,
                Data      => Data,
                Ret_Count => Ret_Count,
                Addr      => Sock.IPv4_Remote_Addr,
                Port      => Sock.IPv4_Remote_Port,
                Success   => Success);
      end case;
   end Inner_IPv4_Write;
   ----------------------------------------------------------------------------
   function Get_Bound (Path : String) return Socket_Acc is
      pragma SPARK_Mode (Off);
   begin
      for Ent of UNIX_Bound_Sockets loop
         if Ent.Sock /= null and then Ent.Path (1 .. Ent.Path_Len) = Path then
            return Ent.Sock;
         end if;
      end loop;
      return null;
   end Get_Bound;

   procedure Inner_UNIX_Close (To_Close : Socket_Acc) is
      pragma SPARK_Mode (Off);
   begin
      Synchronization.Seize (UNIX_Bound_Mutex);
      for Ent of UNIX_Bound_Sockets loop
         if Ent.Sock = To_Close then
            Ent.Sock := null;
            exit;
         end if;
      end loop;

      --  Tell whoever is on the other end that we are gone.
      if To_Close.Kind = Stream and then To_Close.Pending_Accept /= null then
         To_Close.Pending_Accept.Peer_Closed := True;
         if To_Close.Is_Listener then
            To_Close.Pending_Accept.Connected := null;
         else
            To_Close.Pending_Accept.Pending_Accept := null;
         end if;
         Scheduler.Wake_Event (Wait_Key (To_Close.Pending_Accept));
         To_Close.Pending_Accept := null;
      elsif To_Close.Kind /= Stream and then To_Close.Simple_Connected /= null
      then
         To_Close.Simple_Connected.Simple_Connected := null;
         Scheduler.Wake_Event (Wait_Key (To_Close.Simple_Connected));
         To_Close.Simple_Connected := null;
      end if;

      --  Wake those waiting to connect to it.
      Scheduler.Wake_Event (Wait_Key (To_Close));

      Synchronization.Release (UNIX_Bound_Mutex);
   end Inner_UNIX_Close;

   procedure Inner_UNIX_Read
      (Sock        : Socket_Acc;
       Data        : out Devices.Operation_Data;
       Is_Blocking : Boolean;
       Ret_Count   : out Natural;
       Success     : out Socket_Status)
   is
      Len        : Natural := Data'Length;
      Registered : Boolean;
      Writer_Key : System.Address := System.Null_Address;
   begin
      if Is_Blocking then
         Scheduler.Begin_Wait;
         Scheduler.Add_Wait_Key (Wait_Key (Sock), Registered);
         loop
            Scheduler.Clear_Wake;
            Synchronization.Seize (UNIX_Bound_Mutex);
            exit when Sock.Data_Length /= 0 or else
               (Sock.Kind = Stream and then Sock.Peer_Closed) or else
               Scheduler.Is_Doomed;
            Synchronization.Release (UNIX_Bound_Mutex);
            Scheduler.Wait_Event
               (Scheduler.No_Deadline,
                (if Registered then Scheduler.Woken_Sleep_Micros
                 else Scheduler.Polled_Sleep_Micros));
         end loop;
         Scheduler.End_Wait;
      else
         Synchronization.Seize (UNIX_Bound_Mutex);
      end if;

      case Sock.Kind is
         when Stream =>
            if Sock.Is_Listener then
               Data      := [others => 0];
               Ret_Count := 0;
               Success   := Is_Bad_Type;
               goto Cleanup;
            elsif Sock.Data_Length = 0 then
               Data      := [others => 0];
               Ret_Count := 0;
               if Sock.Peer_Closed then
                  Success := Plain_Success;
               elsif Sock.Pending_Accept = null then
                  Success := Is_Bad_Type;
               else
                  Success := Would_Block;
               end if;
               goto Cleanup;
            end if;

            if Len > Sock.Data_Length then
               Len := Sock.Data_Length;
            end if;
            if Data'First > Natural'Last - Len then
               Len := Natural'Last - Data'First;
            end if;

            Data (Data'First .. Data'First + Len - 1) := Sock.Data (1 .. Len);
            Sock.Data (1 .. Sock.Data_Length - Len) :=
               Sock.Data (Len + 1 .. Sock.Data_Length);
            Sock.Data_Length := Sock.Data_Length - Len;
            Ret_Count := Len;
            Success := Plain_Success;
            if Sock.Pending_Accept /= null then
               Writer_Key := Wait_Key (Sock.Pending_Accept);
            end if;
         when others =>
            if Sock.Data_Length <= Data'Length then
               Data (1 .. Sock.Data_Length) :=
                  Sock.Data (1 .. Sock.Data_Length);
               Ret_Count := Sock.Data_Length;
               Sock.Data_Length := 0;
               Success   := Plain_Success;
            else
               Ret_Count := 0;
               Success   := Would_Block;
            end if;
      end case;

   <<Cleanup>>
      Synchronization.Release (UNIX_Bound_Mutex);

      --  Wake the writer, as there is room now.
      Scheduler.Wake_Event (Writer_Key);
   end Inner_UNIX_Read;

   procedure Inner_UNIX_Write
      (Sock        : Socket_Acc;
       Data        : Devices.Operation_Data;
       Is_Blocking : Boolean;
       Ret_Count   : out Natural;
       Success     : out Socket_Status)
   is
      Len        : Natural := Data'Length;
      Final      : Natural;
      Target     : Socket_Acc;
      Registered : Boolean;
      Reader_Key : System.Address;
   begin
      case Sock.Kind is
         when Stream =>
            if Sock.Peer_Closed then
               Ret_Count := 0;
               Success   := Is_Broken;
               return;
            elsif Sock.Is_Listener or Sock.Pending_Accept = null then
               Ret_Count := 0;
               Success   := Is_Bad_Type;
               return;
            end if;

            if Is_Blocking then
               Scheduler.Begin_Wait;
               Scheduler.Add_Wait_Key (Wait_Key (Sock), Registered);
               loop
                  Scheduler.Clear_Wake;
                  Synchronization.Seize (UNIX_Bound_Mutex);
                  if Sock.Peer_Closed or else Sock.Pending_Accept = null then
                     Synchronization.Release (UNIX_Bound_Mutex);
                     Scheduler.End_Wait;
                     Ret_Count := 0;
                     Success   := Is_Broken;
                     return;
                  end if;
                  exit when Sock.Pending_Accept.Data_Length /=
                     Default_Socket_Size or Scheduler.Is_Doomed;
                  Synchronization.Release (UNIX_Bound_Mutex);
                  Scheduler.Wait_Event
                     (Scheduler.No_Deadline,
                      (if Registered then Scheduler.Woken_Sleep_Micros
                       else Scheduler.Polled_Sleep_Micros));
               end loop;
               Scheduler.End_Wait;
            else
               Synchronization.Seize (UNIX_Bound_Mutex);
               if Sock.Peer_Closed or else Sock.Pending_Accept = null then
                  Synchronization.Release (UNIX_Bound_Mutex);
                  Ret_Count := 0;
                  Success   := Is_Broken;
                  return;
               end if;
            end if;

            if not Is_Blocking and
               Sock.Pending_Accept.Data_Length = Default_Socket_Size
            then
               Ret_Count := 0;
               Success   := Would_Block;
               goto Cleanup;
            end if;

            if Len > Default_Socket_Size or else
               Len > Default_Socket_Size - Sock.Pending_Accept.Data_Length
            then
               Final := Default_Socket_Size;
               Len   := Default_Socket_Size - Sock.Pending_Accept.Data_Length;
            else
               Final := Sock.Pending_Accept.Data_Length + Len;
            end if;

            Sock.Pending_Accept.Data
               (Sock.Pending_Accept.Data_Length + 1 .. Final) :=
               Data (Data'First .. Data'First + Len - 1);
            Sock.Pending_Accept.Data_Length := Final;

            Ret_Count := Len;
            Success   := Plain_Success;
         <<Cleanup>>
            Reader_Key := Wait_Key (Sock.Pending_Accept);
            Synchronization.Release (UNIX_Bound_Mutex);
            if Ret_Count /= 0 then
               Scheduler.Wake_Event (Reader_Key);
            end if;
         when others =>
            Synchronization.Seize (UNIX_Bound_Mutex);
            if Sock.Connected_Len /= 0 then
               Target := Get_Bound
                  (Sock.Connected_Path (1 .. Sock.Connected_Len));
               Deliver_Datagram (Target, Data, Ret_Count, Success);
            else
               Deliver_Datagram
                  (Sock.Simple_Connected, Data, Ret_Count, Success);
            end if;
            Synchronization.Release (UNIX_Bound_Mutex);
      end case;
   end Inner_UNIX_Write;

   procedure Deliver_Datagram
      (Target    : Socket_Acc;
       Data      : Devices.Operation_Data;
       Ret_Count : out Natural;
       Success   : out Socket_Status)
   is
   begin
      if Target = null or else Target.Dom /= UNIX or else
         Target.Kind = Stream or else Data'Length > Default_Socket_Size
      then
         Ret_Count := 0;
         Success   := Would_Block;
         return;
      end if;

      if Target.Data_Length = 0 then
         Target.Data (1 .. Data'Length) := Data;
         Target.Data_Length := Data'Length;
         Ret_Count := Data'Length;
         Success   := Plain_Success;
      else
         Ret_Count := 0;
         Success   := Would_Block;
      end if;
      if Ret_Count /= 0 then
         Scheduler.Wake_Event (Wait_Key (Target));
      end if;
   end Deliver_Datagram;

   procedure Inner_UNIX_Poll
      (Sock      : Socket_Acc;
       Can_Read  : out Boolean;
       Can_Write : out Boolean;
       Is_Broken : out Boolean;
       Is_Error  : out Boolean)
   is
   begin
      Synchronization.Seize (UNIX_Bound_Mutex);
      case Sock.Kind is
         when Stream =>
            if Sock.Is_Listener then
               Can_Read  := Sock.Pending_Accept /= null;
               Can_Write := Can_Read;
               Is_Broken := False;
               Is_Error  := False;
            else
               Can_Read  := Sock.Data_Length /= 0 or Sock.Peer_Closed;
               Can_Write := not Sock.Peer_Closed          and then
                  Sock.Pending_Accept /= null             and then
                  Sock.Pending_Accept.Data_Length /= Default_Socket_Size;
               Is_Broken := Sock.Peer_Closed;
               Is_Error  := False;
            end if;
         when others =>
            Can_Read  := Sock.Data_Length      /= 0;
            Can_Write := Sock.Simple_Connected /= null or
                         Sock.Connected_Len /= 0;
            Is_Broken := False;
            Is_Error  := False;
      end case;
      Synchronization.Release (UNIX_Bound_Mutex);
   end Inner_UNIX_Poll;

   procedure Inner_UNIX_Shutdown
      (Sock             : Socket_Acc;
       Do_Receptions    : Boolean;
       Do_Transmissions : Boolean;
       Success          : out Boolean)
   is
      pragma Unreferenced (Do_Receptions);
      pragma Unreferenced (Do_Transmissions);
   begin
      if Sock.Established /= null then
         Sock.Established.Established := null;
         Sock.Established             := null;
      end if;
      Success := True;
   end Inner_UNIX_Shutdown;
end IPC.Socket;
