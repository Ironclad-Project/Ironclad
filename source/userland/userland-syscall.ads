--  userland-syscall.ads: Syscall implementation.
--  Copyright (C) 2024 streaksu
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

with Interfaces; use Interfaces;
with System.Storage_Elements; use System.Storage_Elements;
with Arch.Context;
with Memory.MMU;
with Arch.MMU;
with IPC.PTY;
with System;
with Scheduler; use Scheduler;
with Memory;
with Networking;
with Userland.Process; use Userland.Process;
with VFS;              use VFS;
with IPC.Socket;       use IPC.Socket;
with IPC.FIFO;         use IPC.FIFO;
use IPC.PTY;
with Time;
with Devices;

package Userland.Syscall is
   --  Error conditions for syscalls.
   --  The representation values are arbitrary.
   type Errno_Value is
      (Error_No_Error,        --  No error
       Error_Not_Big_Enough,  --  ERANGE
       Error_Arg_List_Too_Big, --  E2BIG
       Error_Bad_Access,      --  EACCES
       Error_AF_Unsupported,  --  EAFNOSUPPORT
       Error_Would_Block,     --  EAGAIN
       Error_Bad_File,        --  EBADF
       Error_Busy,            --  EBUSY
       Error_Child,           --  ECHILD
       Error_Connection_Reset, --  ECONNRESET
       Error_Exists,          --  EEXIST
       Error_Would_Fault,     --  EFAULT
       Error_File_Too_Big,    --  EFBIG
       Error_Invalid_ID,      --  EIDRM
       Error_Interrupted,     --  EINTR
       Error_Invalid_Value,   --  EINVAL
       Error_IO,              --  EIO
       Error_Is_Directory,    --  EISDIR
       Error_File_Loop,       --  ELOOP
       Error_Too_Many_Files,  --  EMFILE
       Error_Too_Many_Links,  --  EMLINK
       Error_Message_Too_Long, --  EMSGSIZE
       Error_String_Too_Long, --  ENAMETOOLONG
       Error_Network_Down,    --  ENETDOWN
       Error_No_Entity,       --  ENOENT
       Error_No_Memory,       --  ENOMEM
       Error_No_Space,        --  ENOSPC
       Error_Not_Implemented, --  ENOSYS
       Error_Not_Connected,   --  ENOTCONN
       Error_Not_Directory,   --  ENOTDIR
       Error_Not_Empty,       --  ENOTEMPTY
       Error_Not_Supported,   --  ENOTSUP
       Error_Not_A_TTY,       --  ENOTTY
       Error_No_Device_Address, --  ENXIO
       Error_Op_Not_Supported, --  EOPNOTSUPP
       Error_Bad_Permissions, --  EPERM
       Error_Broken_Pipe,     --  EPIPE
       Error_Proto_Not_Supported, --  EPROTONOSUPPORT
       Error_Prototype, --  EPROTOTYPE
       Error_Read_Only_FS,    --  EROFS
       Error_Invalid_Seek,    --  ESPIPE
       Error_Bad_Search);     --  ESRCH
   for Errno_Value use
      (Error_No_Error        => 0,
       Error_Not_Big_Enough  => 3,
       Error_Arg_List_Too_Big => 1001,
       Error_Bad_Access      => 1002,
       Error_AF_Unsupported  => 1005,
       Error_Would_Block     => 1006,
       Error_Bad_File        => 1008,
       Error_Busy            => 1010,
       Error_Child           => 1012,
       Error_Connection_Reset => 1015,
       Error_Exists          => 1019,
       Error_Would_Fault     => 1020,
       Error_File_Too_Big    => 1021,
       Error_Invalid_ID      => 1023,
       Error_Interrupted     => 1025,
       Error_Invalid_Value   => 1026,
       Error_IO              => 1027,
       Error_Is_Directory    => 1029,
       Error_File_Loop       => 1030,
       Error_Too_Many_Files  => 1031,
       Error_Too_Many_Links  => 1032,
       Error_Message_Too_Long => 1034,
       Error_String_Too_Long => 1036,
       Error_Network_Down    => 1037,
       Error_No_Entity       => 1043,
       Error_No_Memory       => 1047,
       Error_No_Space        => 1050,
       Error_Not_Implemented => 1051,
       Error_Not_Connected   => 1052,
       Error_Not_Directory   => 1053,
       Error_Not_Empty       => 1054,
       Error_Not_Supported   => 1057,
       Error_Not_A_TTY       => 1058,
       Error_No_Device_Address => 1059,
       Error_Op_Not_Supported => 1060,
       Error_Bad_Permissions => 1063,
       Error_Broken_Pipe     => 1064,
       Error_Proto_Not_Supported => 1066,
       Error_Prototype => 1067,
       Error_Read_Only_FS    => 1068,
       Error_Invalid_Seek    => 1069,
       Error_Bad_Search      => 1070);

   --  Syscall limits.
   Path_Max_Len    : constant := 1024;
   Arg_Max_Len     : constant := 131072;
   Groups_Max_Len  : constant := 30;
   Entropy_Max_Len : constant := 256;

   --  AT_ directives for path-relative syscalls and common flags.
   AT_FDCWD            : constant := -100;
   AT_EMPTY_PATH       : constant := 2#01#;
   AT_SYMLINK_NOFOLLOW : constant := 2#10#;
   AT_REMOVEDIR        : constant := 500;
   AT_EACCESS          : constant := 512;

   --  Exit the callee thread, flushing open files.
   procedure Sys_Exit
      (Code     : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Set arch-specific thread state.
   procedure Arch_PRCtl
      (Code     : Unsigned_64;
       Argument : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Open a file.
   O_RDONLY   : constant := 2#0000001#;
   O_WRONLY   : constant := 2#0000010#;
   O_APPEND   : constant := 2#0000100#;
   O_CLOEXEC  : constant := 2#0001000#;
   O_NOFOLLOW : constant := 2#0010000#;
   O_NONBLOCK : constant := 2#0100000#;
   O_CLOFORK  : constant := 2#1000000#;
   procedure Open
      (Dir_FD    : Unsigned_64;
       Path_Addr : Unsigned_64;
       Path_Len  : Unsigned_64;
       Flags     : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   --  Close a file.
   procedure Close
      (File_D   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Read from a file.
   procedure Read
      (File_D   : Unsigned_64;
       Buffer   : Unsigned_64;
       Count    : Unsigned_64;
       Offset   : Unsigned_64;
       Flags    : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Write to a file.
   procedure Write
      (File_D   : Unsigned_64;
       Buffer   : Unsigned_64;
       Count    : Unsigned_64;
       Offset   : Unsigned_64;
       Flags    : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Operate with the file offset.
   SEEK_SET     : constant := 1;
   SEEK_CURRENT : constant := 2;
   SEEK_END     : constant := 4;

   --  A file offset is signed, so one with this bit set is negative, and
   --  the largest one that fits is the rest.
   Offset_Sign : constant := 16#8000_0000_0000_0000#;
   Max_Offset  : constant := 16#7FFF_FFFF_FFFF_FFFF#;
   procedure Seek
      (File_D   : Unsigned_64;
       Offset   : Unsigned_64;
       Whence   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Mmap, the one and only.
   PROT_NONE   : constant := 2#000#;
   PROT_READ   : constant := 2#001#;
   PROT_WRITE  : constant := 2#010#;
   PROT_EXEC   : constant := 2#100#;
   MAP_PRIVATE   : constant := 2#00001#;
   MAP_SHARED    : constant := 2#00010#;
   MAP_FIXED     : constant := 2#00100#;
   MAP_ANON      : constant := 2#01000#;
   MAP_NORESERVE : constant := 2#10000#;
   procedure Mmap
      (Hint2      : Unsigned_64;
       Length2    : Unsigned_64;
       Protection : Unsigned_64;
       Flags      : Unsigned_64;
       File_D     : Unsigned_64;
       Offset     : Unsigned_64;
       Returned   : out Unsigned_64;
       Errno      : out Errno_Value);

   --  Mmap^-1
   procedure Munmap
      (Address  : Unsigned_64;
       Length   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Get the callee PID.
   procedure Get_PID (Returned : out Unsigned_64; Errno : out Errno_Value);

   --  Get the PID of the parent of the callee.
   procedure Get_PPID (Returned : out Unsigned_64; Errno : out Errno_Value);

   --  Execute.
   procedure Exec
      (Path_Addr : Unsigned_64;
       Path_Len  : Unsigned_64;
       Argv_Addr : Unsigned_64;
       Argv_Len  : Unsigned_64;
       Envp_Addr : Unsigned_64;
       Envp_Len  : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   --  Create processes and threads with different flavours.
   FORK_VFORK : constant := 2#1#;
   procedure Fork
      (GP_State : Arch.Context.GP_Context;
       FP_State : Arch.Context.FP_Context;
       Flags    : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Wait.
   WNOHANG     : constant := 2#0000000010#;
   WIFEXITED   : constant := 2#1000000000#;
   WIFSIGNALED : constant := 16#400#;
   procedure Wait
      (Waited_PID : Unsigned_64;
       Exit_Addr  : Unsigned_64;
       Options    : Unsigned_64;
       Returned   : out Unsigned_64;
       Errno      : out Errno_Value);

   --  Create a socket.
   AF_INET        : constant := 1;
   AF_INET6       : constant := 2;
   AF_UNIX        : constant := 3;
   SOCK_DGRAM     : constant := 2#000000000000000001#;
   SOCK_RAW       : constant := 2#000000000000000010#;
   SOCK_STREAM    : constant := 2#000000000000000100#;
   SOCK_SEQPACKET : constant := 2#000000000000001000#;
   SOCK_NONBLOCK  : constant := 2#001000000000000000#;
   SOCK_CLOEXEC   : constant := 2#010000000000000000#;
   SOCK_CLOFORK   : constant := 2#100000000000000000#;
   IPPROTO_TCP    : constant := 6;
   IPPROTO_UDP    : constant := 17;
   procedure Socket
      (Domain   : Unsigned_64;
       DataType : Unsigned_64;
       Protocol : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Set hostname.
   procedure Set_Hostname
      (Address  : Unsigned_64;
       Length   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Stat.
   type Time_Spec is record
      Seconds     : Unsigned_64;
      Nanoseconds : Unsigned_64;
   end record with Pack, Size => 128;
   Stat_IFMT  : constant := 16#F000#;
   Stat_IFIFO : constant := 16#1000#;
   Stat_IFCHR : constant := 16#2000#;
   Stat_IFDIR : constant := 16#4000#;
   Stat_IFBLK : constant := 16#6000#;
   Stat_IFREG : constant := 16#8000#;
   Stat_IFLNK : constant := 16#A000#;
   Stat_ISOCK : constant := 16#C000#;
   type Stat is record
      Device_Number : Unsigned_64;
      Inode_Number  : Unsigned_64;
      Mode          : Unsigned_32;
      Number_Links  : Unsigned_32;
      UID           : Unsigned_32;
      GID           : Unsigned_32;
      Inner_Device  : Unsigned_64;
      File_Size     : Unsigned_64;
      Access_Time   : Time_Spec;
      Modify_Time   : Time_Spec;
      Change_Time   : Time_Spec;
      Birth_Time    : Time_Spec;
      Block_Size    : Unsigned_64;
      Block_Count   : Unsigned_64;
   end record;
   for Stat use record
      Device_Number at 0 range   0 ..   63;
      Inode_Number  at 0 range  64 ..  127;
      Mode          at 0 range 128 ..  159;
      Number_Links  at 0 range 160 ..  191;
      UID           at 0 range 192 ..  223;
      GID           at 0 range 224 ..  255;
      Inner_Device  at 0 range 256 ..  319;
      File_Size     at 0 range 320 ..  383;
      Access_Time   at 0 range 384 ..  511;
      Modify_Time   at 0 range 512 ..  639;
      Change_Time   at 0 range 640 ..  767;
      Birth_Time    at 0 range 768 ..  895;
      Block_Size    at 0 range 896 ..  959;
      Block_Count   at 0 range 960 .. 1023;
   end record;
   for Stat'Size use 1024;
   procedure FStat
      (Dir_FD    : Unsigned_64;
       Path_Addr : Unsigned_64;
       Path_Len  : Unsigned_64;
       Stat_Addr : Unsigned_64;
       Flags     : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   --  Change root.
   procedure Chroot
      (Path_Addr : Unsigned_64;
       Path_Len  : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   --  Set current working directory.
   procedure Chdir
      (FD       : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Device driver specific control.
   procedure DevCtl
      (FD            : Unsigned_64;
       Request       : Unsigned_64;
       Argument_Addr : Unsigned_64;
       Argument_Len  : Unsigned_64;
       Info_Addr     : Unsigned_64;
       Returned      : out Unsigned_64;
       Errno         : out Errno_Value);

   --  Yield.
   procedure Sched_Yield (Returned : out Unsigned_64; Errno : out Errno_Value);

   --  Get limits on scheduler priority.
   procedure Get_Priority_Limits
      (Which      : Unsigned_64;
       Min_Or_Max : Unsigned_64;
       Returned   : out Unsigned_64;
       Errno      : out Errno_Value);

   --  Create a pair of pipes.
   procedure Pipe
      (Result_Addr : Unsigned_64;
       Flags       : Unsigned_64;
       Returned    : out Unsigned_64;
       Errno       : out Errno_Value);

   --  Get the current UID.
   procedure Get_UID (Returned : out Unsigned_64; Errno : out Errno_Value);

   --  Rename files.
   RENAME_NOREPLACE : constant := 2#1#;
   procedure Rename
      (Source_FD   : Unsigned_64;
       Source_Addr : Unsigned_64;
       Source_Len  : Unsigned_64;
       Target_FD   : Unsigned_64;
       Target_Addr : Unsigned_64;
       Target_Len  : Unsigned_64;
       Flags       : Unsigned_64;
       Returned    : out Unsigned_64;
       Errno       : out Errno_Value);

   PROC_IS_TRACED : constant := 2#01#;
   PROC_EXITED    : constant := 2#10#;
   type Proc_Info is record
      Identifier   : String (1 .. 20);
      Id_Len       : Unsigned_16;
      Parent_PID   : Unsigned_16;
      Process_PID  : Unsigned_16;
      UID          : Unsigned_32;
      Flags        : Unsigned_32;
      Elapsed_Time : Time_Spec;
   end record with Pack;
   type Proc_Info_Arr is array (Natural range <>) of Proc_Info;

   procedure List_Procs
      (Addr     : Unsigned_64;
       Length   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure Get_SID
      (ID       : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   type Mount_Info is record
      FS_Type       : Unsigned_32;
      Flags         : Unsigned_32;
      Source        : String (1 .. 20);
      Source_Len    : Unsigned_32;
      Location      : String (1 .. 20);
      Location_Len  : Unsigned_32;
      Block_Size    : Unsigned_64;
      Fragment_Size : Unsigned_64;
      Size_In_Frags : Unsigned_64;
      Free_Blocks   : Unsigned_64;
      Free_BlocksU  : Unsigned_64;
      Inode_Count   : Unsigned_64;
      Free_Inodes   : Unsigned_64;
      Free_InodesU  : Unsigned_64;
      Max_File_Name : Unsigned_64;
   end record;
   type Mount_Info_Arr is array (Natural range <>) of Mount_Info;

   procedure List_Mounts
      (Addr     : Unsigned_64;
       Length   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Describe the mount holding a file as listmounts describes each: the
   --  file named by the path relative to Dir_FD, symbolic links followed,
   --  or with AT_EMPTY_PATH the file Dir_FD refers to. A pipe or a socket
   --  is on no mount, and is described with a block size and nothing more.
   procedure Stat_VFS
      (Dir_FD    : Unsigned_64;
       Path_Addr : Unsigned_64;
       Path_Len  : Unsigned_64;
       Info_Addr : Unsigned_64;
       Flags     : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);
   type UTS_Name is record
      System_Name : String (1 .. 64);
      Node_Name   : String (1 .. 256);
      Release     : String (1 .. 64);
      Version     : String (1 .. 64);
      Machine     : String (1 .. 64);
      Domain      : String (1 .. 64);
   end record;

   procedure Uname
      (Addr     : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   Thread_Suspended : constant := 1;
   type Thread_Info is record
      Thread_Id   : Unsigned_16;
      Niceness    : Unsigned_16;
      Priority    : Unsigned_16;
      Process_PID : Unsigned_16;
      Flags       : Unsigned_32;
   end record with Pack;
   type Thread_Info_Arr is array (Natural range <>) of Thread_Info;

   procedure List_Threads
      (Addr     : Unsigned_64;
       Length   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   NETINTR_BLOCKED : constant := 1;

   type Interface_Info is record
      Name        : String (1 .. 65);
      Flags       : Unsigned_64;
      MAC         : Networking.MAC_Address;
      IPv4        : Networking.IPv4_Address;
      IPv4_Subnet : Networking.IPv4_Address;
      IPv6        : Networking.IPv6_Address;
      IPv6_Subnet : Networking.IPv6_Address;
   end record with Pack;
   type Interface_Arr is array (Natural range <>) of Interface_Info;

   procedure List_NetInter
      (Addr     : Unsigned_64;
       Length   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure Dump_Logs
      (Addr     : Unsigned_64;
       Length   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   type Flock_Info is record
      PID    : Unsigned_32;
      Mode   : Unsigned_32;
      Start  : Unsigned_64;
      Length : Unsigned_64;
      FS     : Unsigned_64;
      Ino    : Unsigned_64;
   end record;
   type Flock_Info_Arr is array (Natural range <>) of Flock_Info;

   procedure List_Filelocks
      (Addr     : Unsigned_64;
       Length   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   type Load_Arr is array (1 .. 3) of Unsigned_32;

   procedure Loadavg
      (Addr     : Unsigned_64;
       Length   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   type Mem_Info is record
      Phys_Total     : Unsigned_64;
      Phys_Available : Unsigned_64;
      Phys_Free      : Unsigned_64;
      Shared_Usage   : Unsigned_64;
      Kernel_Usage   : Unsigned_64;
      Table_Usage    : Unsigned_64;
      Poison_Usage   : Unsigned_64;
   end record;

   procedure Meminfo
      (Addr     : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure List_PCI
      (Addr     : Unsigned_64;
       Length   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Get the current thread id.
   procedure Get_TID (Returned : out Unsigned_64; Errno : out Errno_Value);

   --  Set domain name.
   procedure Set_Domain_Name
      (Address  : Unsigned_64;
       Length   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Multiplexed operation for files.
   F_DUPFD         : constant := 1;
   F_DUPFD_CLOEXEC : constant := 2;
   F_GETFD         : constant := 3;
   F_SETFD         : constant := 4;
   F_GETFL         : constant := 5;
   F_SETFL         : constant := 6;
   F_GETPIPE_SZ    : constant := 7;
   F_SETPIPE_SZ    : constant := 8;
   F_GETLK         : constant := 9;
   F_SETLK         : constant := 10;
   F_SETLKW        : constant := 11;
   F_DUPFD_CLOFORK : constant := 12;

   FD_CLOEXEC : constant := 2#01#;
   FD_CLOFORK : constant := 2#10#;

   F_RDLCK : constant := 1;
   F_UNLCK : constant := 2;
   F_WRLCK : constant := 3;

   type Flock_Data is record
      Lock_Type : Unsigned_16;
      Whence    : Unsigned_16;
      Start     : Unsigned_64;
      Length    : Unsigned_64;
      PID       : Unsigned_32;
   end record;

   procedure Fcntl
      (FD       : Unsigned_64;
       Command  : Unsigned_64;
       Argument : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Exit the callee thread, zeroing and waking the 32-bit word at
   --  Clear_Address first unless it is 0.
   procedure Exit_Thread
      (Clear_Address : Unsigned_64;
       Returned      : out Unsigned_64;
       Errno         : out Errno_Value);

   --  Bypassing /dev/(u)random for getting random data.
   procedure Get_Entropy
     (Address  : Unsigned_64;
      Length   : Unsigned_64;
      Returned : out Unsigned_64;
      Errno    : out Errno_Value);

   --  Change protection from memory regions.
   procedure MProtect
     (Address    : Unsigned_64;
      Length     : Unsigned_64;
      Protection : Unsigned_64;
      Returned   : out Unsigned_64;
      Errno      : out Errno_Value);

   --  Set MAC capabilities of the caller process.
   MAC_CAP_SCHED     : constant := 2#0000000000000000001#;
   MAC_CAP_SPAWN     : constant := 2#0000000000000000010#;
   MAC_CAP_ENTROPY   : constant := 2#0000000000000000100#;
   MAC_CAP_SYS_MEM   : constant := 2#0000000000000001000#;
   MAC_CAP_USE_NET   : constant := 2#0000000000000010000#;
   MAC_CAP_SYS_NET   : constant := 2#0000000000000100000#;
   MAC_CAP_SYS_MNT   : constant := 2#0000000000001000000#;
   MAC_CAP_SYS_PWR   : constant := 2#0000000000010000000#;
   MAC_CAP_PTRACE    : constant := 2#0000000000100000000#;
   MAC_CAP_SETUID    : constant := 2#0000000001000000000#;
   MAC_CAP_SYS_MAC   : constant := 2#0000000010000000000#;
   MAC_CAP_CLOCK     : constant := 2#0000000100000000000#;
   MAC_CAP_SIGNALALL : constant := 2#0000001000000000000#;
   MAC_CAP_SETGID    : constant := 2#0000010000000000000#;
   MAC_CAP_IPC       : constant := 2#0000100000000000000#;
   MAC_CAP_SYS_LOG   : constant := 2#0001000000000000000#;
   MAC_CAP_SYS_PCI   : constant := 2#0010000000000000000#;
   MAC_CAP_RAW_NET   : constant := 2#0100000000000000000#;
   MAC_CAP_SYS_VIRT  : constant := 2#1000000000000000000#;
   procedure Set_MAC_Capabilities
      (Bits     : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Get the MAC capabilities of the caller process.
   procedure Get_MAC_Capabilities
      (Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Add a file to MAC.
   MAC_PERM_CONTENTS : constant := 2#000001#;
   MAC_PERM_READ     : constant := 2#000010#;
   MAC_PERM_WRITE    : constant := 2#000100#;
   MAC_PERM_EXEC     : constant := 2#001000#;
   MAC_PERM_APPEND   : constant := 2#010000#;
   MAC_PERM_FLOCK    : constant := 2#100000#;
   procedure Add_MAC_Permissions
      (Path_Addr : Unsigned_64;
       Path_Len  : Unsigned_64;
       Flags     : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   --  Set the enforcement policy of the MAC.
   MAC_DENY            : constant := 2#001#;
   MAC_DENY_AND_SCREAM : constant := 2#010#;
   MAC_KILL            : constant := 2#100#;
   procedure Set_MAC_Enforcement
      (Action   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Mount a filesystem.
   MNT_EXT : constant := 1;
   MNT_FAT : constant := 2;
   MNT_DEV : constant := 3;
   MS_RDONLY   : constant := 2#0001#;
   MS_REMOUNT  : constant := 2#0010#;
   MS_RELATIME : constant := 2#0100#;
   MS_NOATIME  : constant := 2#1000#;
   procedure Mount
      (Source_Addr : Unsigned_64;
       Source_Len  : Unsigned_64;
       Target_Addr : Unsigned_64;
       Target_Len  : Unsigned_64;
       FSType      : Unsigned_64;
       Flags       : Unsigned_64;
       Returned    : out Unsigned_64;
       Errno       : out Errno_Value);

   --  Unmount a filesystem.
   MNT_FORCE : constant := 1;
   procedure Umount
      (Path_Addr : Unsigned_64;
       Path_Len  : Unsigned_64;
       Flags     : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   --  Read the contents of a symlink.
   procedure Readlink
      (Dir_FD      : Unsigned_64;
       Path_Addr   : Unsigned_64;
       Path_Len    : Unsigned_64;
       Buffer_Addr : Unsigned_64;
       Buffer_Len  : Unsigned_64;
       Returned    : out Unsigned_64;
       Errno       : out Errno_Value);

   --  Get directory entities.
   DT_UNKNOWN : constant := 0;
   DT_FIFO    : constant := 1;
   DT_CHR     : constant := 2;
   DT_DIR     : constant := 4;
   DT_BLK     : constant := 6;
   DT_REG     : constant := 8;
   DT_LNK     : constant := 10;
   DT_SOCK    : constant := 12;
   DT_MQ      : constant := 14;
   DT_SEM     : constant := 16;
   DT_SHM     : constant := 18;
   type Dirent is record
      D_Ino    : Unsigned_64;
      D_Off    : Unsigned_64;
      D_Reclen : Unsigned_16;
      D_Type   : Unsigned_8;
      D_Name   : String (1 .. 256);
   end record with Pack;
   type Dirents is array (Unsigned_64 range <>) of Dirent with Pack;
   procedure GetDEnts
      (FD          : Unsigned_64;
       Buffer_Addr : Unsigned_64;
       Buffer_Len  : Unsigned_64;
       Returned    : out Unsigned_64;
       Errno       : out Errno_Value);

   --  Synchronize devices and kernel caches.
   procedure Sync (Returned : out Unsigned_64; Errno : out Errno_Value);

   --  Create a node, be it a file, directory, or others (not links).
   procedure MakeNode
      (Dir_FD    : Unsigned_64;
       Path_Addr : Unsigned_64;
       Path_Len  : Unsigned_64;
       Mode      : Unsigned_64;
       Dev       : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   --  Unlinks a file.
   procedure Unlink
      (Dir_FD    : Unsigned_64;
       Path_Addr : Unsigned_64;
       Path_Len  : Unsigned_64;
       Flags     : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   --  Truncates a file to a new size.
   procedure Truncate
      (FD       : Unsigned_64;
       New_Size : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Bind a socket to an address.
   type SockAddr_In is record
      Sin_Family : Unsigned_32;
      Sin_Port   : Unsigned_16;
      Padding    : Unsigned_16;
      Sin_Addr   : Networking.IPv4_Address;
   end record with Pack;
   type SockAddr_In6 is record
      Sin6_Family   : Unsigned_32;
      Sin6_Port     : Unsigned_16;
      Padding       : Unsigned_16;
      Sin6_FlowInfo : Unsigned_32;
      Sin6_Addr     : Networking.IPv6_Address;
      Sin6_Scope_ID : Unsigned_32;
   end record with Pack;
   type SockAddr_UNIX is record
      Sun_Family : Unsigned_32;
      Sun_Path   : String (1 .. 108);
   end record with Pack;
   procedure Bind
      (Sock_FD   : Unsigned_64;
       Addr_Addr : Unsigned_64;
       Addr_Len  : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   --  Create a symbolic link.
   procedure Symlink
      (Dir_FD      : Unsigned_64;
       Path_Addr   : Unsigned_64;
       Path_Len    : Unsigned_64;
       Target_Addr : Unsigned_64;
       Target_Len  : Unsigned_64;
       Mode        : Unsigned_64;
       Returned    : out Unsigned_64;
       Errno       : out Errno_Value);

   --  Connect a socket to an address.
   procedure Connect
      (Sock_FD   : Unsigned_64;
       Addr_Addr : Unsigned_64;
       Addr_Len  : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   --  Create a pair of ptys.
   procedure Open_PTY
      (Result_Addr : Unsigned_64;
       Returned    : out Unsigned_64;
       Errno       : out Errno_Value);

   --  Synchronize the data of a file, instead of system-wide.
   procedure FSync
      (FD       : Unsigned_64;
       Flags    : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Make a hard link.
   procedure Link
      (Source_Dir  : Unsigned_64;
       Source_Addr : Unsigned_64;
       Source_Len  : Unsigned_64;
       Desto_Dir   : Unsigned_64;
       Desto_Addr  : Unsigned_64;
       Desto_Len   : Unsigned_64;
       Returned    : out Unsigned_64;
       Errno       : out Errno_Value);

   --  Trace process, with several debug utilities.
   PTRACE_SYSCALL_PIPE : constant := 1;
   procedure PTrace
      (Request     : Unsigned_64;
       Traced_PID  : Unsigned_64;
       Traced_Addr : Unsigned_64;
       Result_Addr : Unsigned_64;
       Returned    : out Unsigned_64;
       Errno       : out Errno_Value);

   --  Turn a socket into a passive listener for connections.
   procedure Listen
      (Sock_FD  : Unsigned_64;
       Backlog  : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Accept a connection.
   procedure Sys_Accept
      (Sock_FD   : Unsigned_64;
       Addr_Addr : Unsigned_64;
       Addr_Len  : Unsigned_64;
       Flags     : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   --  Get and set a resource limit.
   RLIMIT_CORE   : constant := 1;
   RLIMIT_CPU    : constant := 2;
   RLIMIT_DATA   : constant := 3;
   RLIMIT_FSIZE  : constant := 4;
   RLIMIT_NOFILE : constant := 5;
   RLIMIT_STACK  : constant := 6;
   RLIMIT_AS     : constant := 7;
   procedure RLimit
      (Limit    : Unsigned_64;
       New_Addr : Unsigned_64;
       Old_Addr : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure Sched_RR_Interval
      (ID       : Unsigned_64;
       New_Addr : Unsigned_64;
       Old_Addr : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Check access to files.
   F_OK : constant := 2#0001#;
   R_OK : constant := 2#0010#;
   W_OK : constant := 2#0100#;
   X_OK : constant := 2#1000#;
   procedure FAccess
      (Dir_FD    : Unsigned_64;
       Path_Addr : Unsigned_64;
       Path_Len  : Unsigned_64;
       Mode      : Unsigned_64;
       Flags     : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   --  Poll on a series of events.
   POLLIN   : constant := 2#00000001#;
   POLLOUT  : constant := 2#00000010#;
   POLLPRI  : constant := 2#00000100#;
   POLLHUP  : constant := 2#00001000#;
   POLLERR  : constant := 2#00010000#;
   POLLNVAL : constant := 2#01000000#;
   type Poll_FD is record
      FD         : Unsigned_32;
      Events     : Unsigned_16;
      Out_Events : Unsigned_16;
   end record with Size => 64;
   type Poll_FDs is array (Unsigned_64 range <>) of Poll_FD;
   procedure PPoll
      (FDs_Addr  : Unsigned_64;
       FDs_Count : Unsigned_64;
       Timeout   : Unsigned_64;
       Sigmask   : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   --  Get the current effective UID.
   procedure Get_EUID (Returned : out Unsigned_64; Errno : out Errno_Value);

   --  Set the global and effective UIDs.
   procedure Set_UIDs
      (UID      : Unsigned_64;
       EUID     : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Change the mode of the passed file.
   procedure Fchmod
      (Dir_FD    : Unsigned_64;
       Path_Addr : Unsigned_64;
       Path_Len  : Unsigned_64;
       Mode      : Unsigned_64;
       Flags     : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   --  Change the umask of the calling process.
   procedure Umask
      (Mode     : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   RB_HALT      : constant := 1;
   RB_POWEROFF  : constant := 2;
   RB_RESTART   : constant := 3;
   RB_ERROR_RET : constant := 2#1#;
   procedure Reboot
      (Command  : Unsigned_64;
       Flags    : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Change the mode of the passed file.
   procedure Fchown
      (Dir_FD    : Unsigned_64;
       Path_Addr : Unsigned_64;
       Path_Len  : Unsigned_64;
       User      : Unsigned_64;
       Group     : Unsigned_64;
       Flags     : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   procedure Get_PGID
      (ID       : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure Set_PGID
      (ID       : Unsigned_64;
       PGID     : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure Get_Sock_Name
      (Sock_FD   : Unsigned_64;
       Addr_Addr : Unsigned_64;
       Addr_Len  : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   procedure Get_Peer_Name
      (Sock_FD   : Unsigned_64;
       Addr_Addr : Unsigned_64;
       Addr_Len  : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   SHUT_RD   : constant := 2#01#;
   SHUT_RDWR : constant := 2#10#;
   SHUT_WR   : constant := 2#11#;
   procedure Shutdown
      (Sock_FD  : Unsigned_64;
       How      : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Fast mutexes (yes, really!).
   FUTEX_WAIT : constant := 1;
   FUTEX_WAKE : constant := 2;

   type Futex_Item is record
      Address  : Unsigned_64;
      Expected : Unsigned_32;
      Flags    : Unsigned_32;
   end record;
   type Futex_Item_Arr is array (Natural range <>) of Futex_Item;
   procedure Futex
      (Operation : Unsigned_64;
       Address   : Unsigned_64;
       Count     : Unsigned_64;
       Timeout   : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   --  Clock operations.
   CLOCK_REALTIME           : constant := 0;
   CLOCK_MONOTONIC          : constant := 1;
   CLOCK_PROCESS_CPUTIME_ID : constant := 2;
   CLOCK_THREAD_CPUTIME_ID  : constant := 3;
   CLOCK_GETRES    : constant := 0;
   CLOCK_GETTIME   : constant := 1;
   CLOCK_SETTIME   : constant := 2;
   procedure Clock
      (Operation : Unsigned_64;
       Clock_ID  : Unsigned_64;
       Address   : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   --  Sleepy sleep.
   TIMER_ABSTIME : constant := 1;
   procedure Clock_Nanosleep
      (Clock_ID     : Unsigned_64;
       Flags        : Unsigned_64;
       Request_Addr : Unsigned_64;
       Remain_Addr  : Unsigned_64;
       Returned     : out Unsigned_64;
       Errno        : out Errno_Value);

   --   Get usage statistics for the callee process.
   type RUsage is record
      User_Time   : Time_Spec;
      System_Time : Time_Spec;
   end record;

   RUSAGE_SELF     : constant := 1;
   RUSAGE_CHILDREN : constant := 2;
   procedure Get_RUsage
      (Who        : Unsigned_64;
       Usage_Addr : Unsigned_64;
       Returned   : out Unsigned_64;
       Errno      : out Errno_Value);

   MSG_DONTWAIT : constant := 16#1000#;
   procedure RecvFrom
      (Sock_FD   : Unsigned_64;
       Buffer    : Unsigned_64;
       Count     : Unsigned_64;
       Flags     : Unsigned_64;
       Addr_Addr : Unsigned_64;
       Addr_Len  : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   procedure SendTo
      (Sock_FD   : Unsigned_64;
       Buffer    : Unsigned_64;
       Count     : Unsigned_64;
       Flags     : Unsigned_64;
       Addr_Addr : Unsigned_64;
       Addr_Len  : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   NETINTER_SET_BLOCK      : constant := 1;
   NETINTER_SET_STATIC_IP4 : constant := 2;
   NETINTER_SET_STATIC_IP6 : constant := 3;
   NETINTER_SET_DHCP       : constant := 4;
   type Addr4_NetInterface is record
      IP  : Networking.IPv4_Address;
      Sub : Networking.IPv4_Address;
   end record with Pack;
   type Addr6_NetInterface is record
      IP  : Networking.IPv6_Address;
      Sub : Networking.IPv6_Address;
   end record with Pack;
   procedure Config_NetInterface
      (InterDev  : Unsigned_64;
       Operation : Unsigned_64;
       Arg_Addr  : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   procedure UTimes
      (Dir_FD    : Unsigned_64;
       Path_Addr : Unsigned_64;
       Path_Len  : Unsigned_64;
       Time_Addr : Unsigned_64;
       Flags     : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   SCHED_OTHER : constant := 0;
   SCHED_FIFO  : constant := 1;
   SCHED_RR    : constant := 2;

   procedure Sched_GetScheduler
      (PID        : Unsigned_64;
       Param_Addr : Unsigned_64;
       Returned   : out Unsigned_64;
       Errno      : out Errno_Value);

   type Sched_Param is record
      Priority : Unsigned_32;
   end record;

   procedure Sched_SetScheduler
      (PID        : Unsigned_64;
       Policy     : Unsigned_64;
       Param_Addr : Unsigned_64;
       Returned   : out Unsigned_64;
       Errno      : out Errno_Value);

   SIG_BLOCK   : constant := 1;
   SIG_UNBLOCK : constant := 2;
   SIG_SETMASK : constant := 3;
   procedure Sigprocmask
      (How      : Unsigned_64;
       Set_Addr : Unsigned_64;
       Old_Addr : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Store the signals blocked from delivery to the calling thread that
   --  are pending on it or on its process (POSIX.1-2024, sigpending). The
   --  set has the shape sigprocmask's has: bit N - 1 stands for signal N,
   --  and the C library widens it into the sigset_t a program sees.
   procedure Sig_Pending
      (Set_Addr : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Raise a signal for one thread of a process, which is what
   --  pthread_kill is built on and what the C library knows as tgkill: a
   --  signal sent this way waits for that thread alone, where one sent to
   --  the process may be taken by any thread that does not block it. The
   --  action is the process's either way. A signal of 0 asks whether the
   --  thread could be signalled without sending one. A thread number means
   --  nothing outside its own process, so Group must be the caller's.
   procedure Send_Thread_Signal
      (Group    : Unsigned_64;
       Thread   : Unsigned_64;
       Signal   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Queue a signal to a process with a value of the sender's choosing,
   --  which is what sigqueue does. Where send_signal only marks a signal
   --  pending, this keeps each occurrence and its value, so several of one
   --  signal reach the target in the order sent (POSIX.1-2024, XSH 2.4.2).
   --  A signal of 0 asks whether one could be sent without sending it. The
   --  code is the si_code the receiver is to see, and must be negative:
   --  <signal.h> reserves the positive values for signals the kernel itself
   --  generates, so a program may not pass a signal off as the kernel's.
   procedure Sig_Queue
      (Target   : Unsigned_64;
       Signal   : Unsigned_64;
       Value    : Unsigned_64;
       Code     : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Accept a pending signal instead of letting it be delivered, which is
   --  what sigwaitinfo and sigtimedwait do: no handler runs and no default
   --  action is taken, the signal is taken off the pending set and reported
   --  with its siginfo. The caller is expected to have the signals it names
   --  blocked, since otherwise they are delivered before this can see them.
   --  Set_Addr names the signals to accept, in the bitmap shape sigprocmask
   --  uses. Info_Addr takes the siginfo_t, and may be 0 for none. Time_Addr
   --  names how long to wait, and may be 0 to wait for as long as it takes,
   --  which is sigwaitinfo. The signal accepted is the return value.
   procedure Sig_Timed_Wait
      (Set_Addr  : Unsigned_64;
       Info_Addr : Unsigned_64;
       Time_Addr : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   SIG_ERR : constant := Integer_Address'Last;
   SIG_IGN : constant := Integer_Address'Last - 1;
   SIG_DFL : constant := Integer_Address'Last - 2;
   SA_ONSTACK   : constant := 2#0000010#;
   SA_RESETHAND : constant := 2#0000100#;
   SA_RESTART   : constant := 2#0001000#;
   SA_NODEFER   : constant := 2#1000000#;
   SI_KERNEL    : constant := 16#80#;
   SEGV_MAPERR  : constant := 1;
   SEGV_ACCERR  : constant := 2;
   BUS_ADRALN   : constant := 1;
   ILL_ILLOPN   : constant := 2;
   FPE_INTDIV   : constant := 1;
   TRAP_BRKPT   : constant := 1;
   TRAP_TRACE   : constant := 2;
   type Sigaction_Info is record
      Handler  : System.Address; --  void handler(int, siginfo_t *, void *);
      Restorer : System.Address; --  void restorer(void);
      Mask     : Unsigned_64;
      Flags    : Unsigned_32;
   end record;
   procedure Sigaction
      (Signal   : Unsigned_64;
       Act_Addr : Unsigned_64;
       Old_Addr : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure Send_Signal
      (Target   : Unsigned_64;
       Signal   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   PRIO_PROCESS : constant := 1;
   PRIO_PGRP    : constant := 2;
   PRIO_USER    : constant := 3;
   PRIO_THREAD  : constant := 4;
   procedure Get_Prio
      (Which    : Unsigned_64;
       Who      : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure Set_Prio
      (Which    : Unsigned_64;
       Who      : Unsigned_64;
       Nice     : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure Get_GID (Returned : out Unsigned_64; Errno : out Errno_Value);

   procedure Get_EGID (Returned : out Unsigned_64; Errno : out Errno_Value);

   --  Set the global and effective GIDs.
   procedure Set_GIDs
      (GID      : Unsigned_64;
       EGID     : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Get complementary group list.
   procedure Get_Groups
      (Count    : Unsigned_64;
       Addr     : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Set complementary group list.
   procedure Set_Groups
      (Count    : Unsigned_64;
       Addr     : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Get the name of a tty based on file descriptor.
   procedure TTY_Name
      (FD       : Unsigned_64;
       Addr     : Unsigned_64;
       Length   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   --  Advise the future use of a file.
   POSIX_FADV_NORMAL     : constant := 1;
   POSIX_FADV_SEQUENTIAL : constant := 2;
   POSIX_FADV_NOREUSE    : constant := 3;
   POSIX_FADV_DONTNEED   : constant := 4;
   POSIX_FADV_WILLNEED   : constant := 5;
   POSIX_FADV_RANDOM     : constant := 6;
   procedure FAdvise
      (FD       : Unsigned_64;
       Offset   : Unsigned_64;
       Length   : Unsigned_64;
       Advice   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   SHM_RDONLY : constant := 8#10000#;
   SHM_RND    : constant := 8#20000#;
   procedure SHMAt
      (ID       : Unsigned_64;
       Addr     : Unsigned_64;
       Flags    : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   type IPC_Perms is record
      IPC_Perm_Key : Unsigned_32;
      UID          : Unsigned_32;
      GID          : Unsigned_32;
      CUID         : Unsigned_32;
      CGID         : Unsigned_32;
      Mode         : Unsigned_32;
      IPC_Perm_Seq : Unsigned_32;
      Unused1      : Unsigned_64;
      Unused2      : Unsigned_64;
   end record;

   type SHMID_DS is record
      SHM_Perm   : IPC_Perms;
      SHM_SegSz  : Unsigned_64;
      SHM_ATime  : Unsigned_64;
      SHM_DTime  : Unsigned_64;
      SHM_CTime  : Unsigned_64;
      SHM_CPID   : Unsigned_32;
      SHM_LPID   : Unsigned_32;
      SHM_Nattch : Unsigned_64;
   end record;

   IPC_RMID : constant := 0;
   IPC_SET  : constant := 1;
   IPC_STAT : constant := 2;
   procedure SHMCtl
      (ID       : Unsigned_64;
       CMD      : Unsigned_64;
       Buffer   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure SHMDt
      (Address  : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   IPC_PRIVATE : constant := 0;
   IPC_CREAT   : constant := 8#1000#;
   IPC_EXCL    : constant := 8#2000#;
   IPC_NOWAIT  : constant := 8#4000#;
   procedure SHMGet
      (Key      : Unsigned_64;
       Size     : Unsigned_64;
       Flags    : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   SOL_SOCKET : constant := 1;

   SO_ACCEPTCONN : constant := 1;
   SO_ERROR      : constant := 5;
   SO_RCVTIMEO   : constant := 11;
   SO_SNDBUF     : constant := 13;
   SO_TYPE       : constant := 16;
   SO_PEERCRED   : constant := 18;
   SO_PASSCRED   : constant := 20;

   type UCred is record
      PID : Unsigned_32;
      UID : Unsigned_32;
      GID : Unsigned_32;
   end record;

   procedure GetSockOpt
      (Sock     : Unsigned_64;
       Level    : Unsigned_64;
       Opt      : Unsigned_64;
       Addr     : Unsigned_64;
       Len      : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure SetSockOpt
      (Sock     : Unsigned_64;
       Level    : Unsigned_64;
       Opt      : Unsigned_64;
       Addr     : Unsigned_64;
       Len      : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure Get_Thread_Name
      (TID      : Unsigned_64;
       Addr     : Unsigned_64;
       Length   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure Set_Thread_Name
      (TID      : Unsigned_64;
       Addr     : Unsigned_64;
       Length   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   type Fail_Modes is record
      Placeholder : Unsigned_64;
   end record;
   procedure Failure_Policy
      (Old_Addr : Unsigned_64;
       New_Addr : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure Create_Thread
      (Callback : Unsigned_64;
       Call_Arg : Unsigned_64;
       Stack    : Unsigned_64;
       TLS_Addr : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure Signal_Return
      (State    : in out Arch.Context.GP_Context;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value;
       Restored : out Boolean);

   SS_ONSTACK : constant := 1;
   SS_DISABLE : constant := 2;
   MINSIGSTKSZ : constant := 8192;
   type Stack is record
      Addr  : System.Address;
      Size  : Unsigned_64;
      Flags : Unsigned_32;
   end record with Pack;
   procedure Sigaltstack
      (New_Addr : Unsigned_64;
       Old_Addr : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   type CPU_Info is record
      Config_Cores : Unsigned_64;
      Online_Cores : Unsigned_64;
      Model_Name   : String (1 .. 64);
      Vendor_Name  : String (1 .. 64);
      Base_MHz     : Unsigned_32;
      Max_MHz      : Unsigned_32;
      Ref_MHz      : Unsigned_32;
   end record;
   procedure Get_CPU_Info
      (Addr     : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure Socket_Pair
      (Domain   : Unsigned_64;
       DataType : Unsigned_64;
       Protocol : Unsigned_64;
       FDs      : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   POSIX_MADV_NORMAL     : constant := 1;
   POSIX_MADV_SEQUENTIAL : constant := 2;
   POSIX_MADV_RANDOM     : constant := 3;
   POSIX_MADV_DONTNEED   : constant := 4;
   POSIX_MADV_WILLNEED   : constant := 5;
   procedure MAdvise
      (Addr     : Unsigned_64;
       Size     : Unsigned_64;
       Advice   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   type NVMM_Caps is record
      Version      : Unsigned_32; --  We are 2 since we add NVMM_VCPU_Stop.
      State_Size   : Unsigned_32;
      Max_Machines : Unsigned_32;
      Max_VCPUs    : Unsigned_32;
      Max_RAM      : Unsigned_64;
   end record;

   procedure NVMM_Capability
      (Cap_Addr : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure NVMM_Machine_Create
      (Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure NVMM_Machine_Destroy
      (Machine_ID : Unsigned_64;
       Returned   : out Unsigned_64;
       Errno      : out Errno_Value);

   procedure NVMM_Machine_Configure
      (Machine       : Unsigned_64;
       Operation     : Unsigned_64;
       Argument_Addr : Unsigned_64;
       Returned      : out Unsigned_64;
       Errno         : out Errno_Value);

   procedure NVMM_VCPU_Create
      (Machine_ID : Unsigned_64;
       CPU_ID     : Unsigned_64;
       Returned   : out Unsigned_64;
       Errno      : out Errno_Value);

   procedure NVMM_VCPU_Destroy
      (Machine_ID : Unsigned_64;
       CPU_ID     : Unsigned_64;
       Returned   : out Unsigned_64;
       Errno      : out Errno_Value);

   procedure NVMM_VCPU_Configure
      (Machine       : Unsigned_64;
       CPU_ID        : Unsigned_64;
       Operation     : Unsigned_64;
       Argument_Addr : Unsigned_64;
       Returned      : out Unsigned_64;
       Errno         : out Errno_Value);

   procedure NVMM_VCPU_SetState
      (Machine_ID : Unsigned_64;
       CPU_ID     : Unsigned_64;
       Operation  : Unsigned_64;
       State_Addr : Unsigned_64;
       Returned   : out Unsigned_64;
       Errno      : out Errno_Value);

   --  State options to get.
   VCPU_STATE_SEGS : constant := 16#0001#;  --  Segment registers
   VCPU_STATE_GPRS : constant := 16#0002#;  --  General purpose registers
   VCPU_STATE_CRS  : constant := 16#0004#;  --  Control registers
   VCPU_STATE_DRS  : constant := 16#0008#;  --  Debug registers
   VCPU_STATE_MSRS : constant := 16#0010#;  --  MSRs
   VCPU_STATE_INTR : constant := 16#0020#;  --  Interrupt state
   VCPU_STATE_FPU  : constant := 16#0040#;  --  FPU state
   VCPU_STATE_ALL  : constant := 16#007F#;
   procedure NVMM_VCPU_GetState
      (Machine_ID : Unsigned_64;
       CPU_ID     : Unsigned_64;
       Operation  : Unsigned_64;
       State_Addr : Unsigned_64;
       Returned   : out Unsigned_64;
       Errno      : out Errno_Value);

   procedure NVMM_VCPU_Inject
      (Machine    : Unsigned_64;
       CPU_ID     : Unsigned_64;
       Event_Addr : Unsigned_64;
       Returned   : out Unsigned_64;
       Errno      : out Errno_Value);

   procedure NVMM_VCPU_Run
      (Machine_ID : Unsigned_64;
       CPU_ID     : Unsigned_64;
       Exit_Addr  : Unsigned_64;
       Returned   : out Unsigned_64;
       Errno      : out Errno_Value);

   GPA_PROT_READ  : constant := 16#01#;
   GPA_PROT_WRITE : constant := 16#02#;
   GPA_PROT_EXEC  : constant := 16#04#;
   GPA_PROT_USER  : constant := 16#08#;
   procedure NVMM_GPA_Map
      (Machine_ID : Unsigned_64;
       HVA        : Unsigned_64;
       GPA        : Unsigned_64;
       Size       : Unsigned_64;
       Prot       : Unsigned_64;
       Returned   : out Unsigned_64;
       Errno      : out Errno_Value);

   procedure NVMM_GPA_Unmap
      (Machine_ID : Unsigned_64;
       HVA        : Unsigned_64;
       GPA        : Unsigned_64;
       Size       : Unsigned_64;
       Returned   : out Unsigned_64;
       Errno      : out Errno_Value);

   procedure NVMM_GVA_2_GPA
      (Machine   : Unsigned_64;
       CPU_ID    : Unsigned_64;
       GVA       : Unsigned_64;
       GPA_Addr  : Unsigned_64;
       Prot_Addr : Unsigned_64;
       Returned  : out Unsigned_64;
       Errno     : out Errno_Value);

   procedure NVMM_VCPU_Dump
      (Machine  : Unsigned_64;
       CPU_ID   : Unsigned_64;
       Addr     : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure NVMM_VCPU_Stop
      (Machine  : Unsigned_64;
       CPU_ID   : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure Set_SID
      (Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   type Control_Hdr is record
      Len : Unsigned_32;
      Level : Unsigned_32;
      Message_Type : Unsigned_32;
      Padding : Unsigned_32;
   end record with Pack, Size => 128;

   type Credentials_Control_Hdr is record
      Header : Control_Hdr;
      Creds : UCred;
   end record with Pack, Size => 224;

   SCM_CREDENTIALS : constant := 2;

   procedure Recv_Sock_Ctr
      (FD       : Unsigned_64;
       Addr     : Unsigned_64;
       Len      : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure Send_Sock_Ctr
      (FD       : Unsigned_64;
       Addr     : Unsigned_64;
       Len      : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure PCI_Read
      (Bus      : Unsigned_64;
       Slot     : Unsigned_64;
       Func     : Unsigned_64;
       Offset   : Unsigned_64;
       Addr     : Unsigned_64;
       Len      : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);

   procedure PCI_Write
      (Bus      : Unsigned_64;
       Slot     : Unsigned_64;
       Func     : Unsigned_64;
       Offset   : Unsigned_64;
       Addr     : Unsigned_64;
       Len      : Unsigned_64;
       Returned : out Unsigned_64;
       Errno    : out Errno_Value);
   ----------------------------------------------------------------------------
   --  Pre and post syscall hook.
   procedure Pre_Syscall_Hook (State : Arch.Context.GP_Context);
   procedure Post_Syscall_Hook (State : in out Arch.Context.GP_Context);

   --  Take a signal to a thread going back to its own code from an interrupt
   --  that came in while it ran that code, as the way out of a call does, so
   --  that a thread making no call takes its signals too: the time between a
   --  signal's generation and its delivery ordinarily cannot be seen by a
   --  program.
   procedure Interrupt_Return_Hook (State : in out Arch.Context.GP_Context);

   --  Give a signal a hardware fault raised to the very thread that faulted,
   --  on the frame it faulted with, so that a program may catch it and see
   --  where it happened.
   procedure Deliver_Fault
      (State : in out Arch.Context.GP_Context;
       Sig   : Userland.Process.Signal;
       Addr  : Unsigned_64;
       Code  : Unsigned_32;
       Taken : out Boolean);

   --  Check whether an address may be mapped by the user.
   procedure Check_Userland_Mappability
      (Map        : Memory.MMU.Page_Table_Acc;
       Addr       : Memory.Virtual_Address;
       Byte_Count : Unsigned_64;
       Can_Map    : out Boolean);

private

   function Ntohs (Port : Unsigned_16) return Unsigned_16;

   procedure Common_Syscall_Hook
      (Thread : TID;
       State  : Arch.Context.GP_Context);

   --  Translate an FS_Status to Errno.
   procedure Translate_Status
      (Status         : VFS.FS_Status;
       Success_Return : Unsigned_64;
       Returned       : out Unsigned_64;
       Errno          : out Errno_Value);

   procedure Translate_Status
      (Status         : IPC.Socket.Socket_Status;
       Success_Return : Unsigned_64;
       Returned       : out Unsigned_64;
       Errno          : out Errno_Value);

   procedure Translate_Status
      (Status         : IPC.FIFO.Pipe_Status;
       Success_Return : Unsigned_64;
       Returned       : out Unsigned_64;
       Errno          : out Errno_Value);

   procedure Translate_Status
      (Status         : IPC.PTY.Status;
       Success_Return : Unsigned_64;
       Returned       : out Unsigned_64;
       Errno          : out Errno_Value);

   --  Copy a NUL-terminated string out of userland. Budget is the room left
   --  for the string and its terminator, and is reduced by what both take.
   --  Errno is E2BIG when the string does not fit, EFAULT when it cannot be
   --  read, and Result is null unless Errno is Error_No_Error.
   procedure Take_C_String
      (Map    : Memory.MMU.Page_Table_Acc;
       Addr   : Unsigned_64;
       Budget : in out Natural;
       Result : out String_Acc;
       Errno  : out Errno_Value);

   --  Translate mmap permissions.
   function Get_Mmap_Prot (P : Unsigned_64) return Arch.MMU.Page_Permissions;

   --  Execute the policy chose by the user for the process.
   procedure Execute_MAC_Failure (Name : String; Curr_Proc : PID);

   --  Set MAC capabilities for a process from a bitmap.
   procedure Set_MAC_Capabilities (Proc : PID; Bits : Unsigned_64);

   procedure Lease_Interface
      (Interfaced : Devices.Device_Handle;
       Returned   : out Unsigned_64;
       Errno      : out Errno_Value);

   procedure Resolve_AT_Directive
      (Proc   : PID;
       Dir_FD : Unsigned_64;
       FS     : out VFS.FS_Handle;
       Ino    : out VFS.File_Inode_Number);

   procedure Translate_Signal
      (Val     : Unsigned_64;
       Sig     : out Signal;
       Success : out Boolean);

   --  Take a signal the calling thread can take, if any: enter its handler
   --  on State, or take its default action. In_Call says whether State is
   --  the frame of a call, which a signal may ask to be issued again and
   --  whose own mask is the one to put back, or that of an interrupt.
   procedure Clear_Process_Signals
      (Proc        : PID;
       State       : in out Arch.Context.GP_Context;
       In_Call     : Boolean;
       Has_Handled : out Boolean);


   function Is_Valid_Clock (ID : Unsigned_64) return Boolean;

   procedure Translate_Clock
      (ID      : Unsigned_64;
       Clock   : out Time.Clock_Type;
       Success : out Boolean);

   --  Unmap every page of a range that maps the matching page of a shared
   --  memory segment, and leave whatever else is mapped there.
   procedure Unmap_Segment
      (Map      : Memory.MMU.Page_Table_Acc;
       Address  : Unsigned_64;
       Seg_Addr : Unsigned_64;
       Size     : Unsigned_64);

   --  Describe a mount as listmounts and statvfs report it.
   procedure Fill_Mount_Info (FS : VFS.FS_Handle; Info : out Mount_Info);
end Userland.Syscall;
