;;;; hex/formats.lisp — templates for common file formats, and how to recognise them
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; These are ordinary templates (see hex/struct.lisp): :structdef lists them
;;;; and a file of your own can replace any of them. :struct auto looks at how
;;;; the file begins and reads the right one, in the file's byte order.

(in-package #:lvi)

(defparameter +builtin-templates+ "
# ELF: the header, then the program and section headers its offsets lead to.
struct elf_ident {
  bytes[4] magic
  u8 class = 1:32-bit 2:64-bit
  u8 data = 1:little-endian 2:big-endian
  u8 ident_version
  u8 osabi = 0:sysv 2:netbsd 3:linux 6:solaris 9:freebsd 12:openbsd
  pad[8]
}
struct elf64 {
  elf_ident
  u16 type = 1:relocatable 2:executable 3:shared 4:core
  u16 machine = 3:x86 8:mips 20:powerpc 21:powerpc64 40:arm 62:x86_64 183:aarch64 243:riscv
  u32 version
  u64 entry
  u64 phoff -> elf64_phdr[phnum]
  u64 shoff -> elf64_shdr[shnum]
  u32 flags
  u16 ehsize
  u16 phentsize
  u16 phnum
  u16 shentsize
  u16 shnum
  u16 shstrndx
}
struct elf64_phdr {
  u32 type = 0:null 1:load 2:dynamic 3:interp 4:note 6:phdr 7:tls
  u32 flags = 1:--x 2:-w- 3:-wx 4:r-- 5:r-x 6:rw- 7:rwx
  u64 offset
  u64 vaddr
  u64 paddr
  u64 filesz
  u64 memsz
  u64 align
}
struct elf64_shdr {
  u32 name
  u32 type = 0:null 1:progbits 2:symtab 3:strtab 4:rela 5:hash 6:dynamic 7:note 8:nobits 9:rel 11:dynsym
  u64 flags
  u64 addr
  u64 offset
  u64 size
  u32 link
  u32 info
  u64 addralign
  u64 entsize
}
struct elf32 {
  elf_ident
  u16 type = 1:relocatable 2:executable 3:shared 4:core
  u16 machine = 3:x86 8:mips 20:powerpc 40:arm 243:riscv
  u32 version
  u32 entry
  u32 phoff -> elf32_phdr[phnum]
  u32 shoff -> elf32_shdr[shnum]
  u32 flags
  u16 ehsize
  u16 phentsize
  u16 phnum
  u16 shentsize
  u16 shnum
  u16 shstrndx
}
struct elf32_phdr {
  u32 type = 0:null 1:load 2:dynamic 3:interp 4:note 6:phdr 7:tls
  u32 offset
  u32 vaddr
  u32 paddr
  u32 filesz
  u32 memsz
  u32 flags = 1:--x 2:-w- 3:-wx 4:r-- 5:r-x 6:rw- 7:rwx
  u32 align
}
struct elf32_shdr {
  u32 name
  u32 type = 0:null 1:progbits 2:symtab 3:strtab 4:rela 5:hash 6:dynamic 7:note 8:nobits 9:rel 11:dynsym
  u32 flags
  u32 addr
  u32 offset
  u32 size
  u32 link
  u32 info
  u32 addralign
  u32 entsize
}

# Mach-O: the header and its load commands.
struct macho_cmd {
  u32 cmd = 1:segment 2:symtab 11:dysymtab 12:load_dylib 13:id_dylib 14:load_dylinker 25:segment_64 27:uuid 29:code_signature 36:version_min_macosx 38:function_starts 41:data_in_code 42:source_version 50:build_version 2147483676:rpath 2147483682:dyld_info_only 2147483688:main 2147483699:dyld_exports_trie 2147483700:dyld_chained_fixups
  u32 cmdsize
  bytes[cmdsize-8] data
}
struct macho64 {
  u32 magic
  u32 cputype = 7:x86 12:arm 18:powerpc 16777223:x86_64 16777228:arm64
  u32 cpusubtype
  u32 filetype = 1:object 2:execute 4:core 6:dylib 7:dylinker 8:bundle 10:dsym 11:kext
  u32 ncmds
  u32 sizeofcmds
  u32 flags
  u32 reserved
  macho_cmd[ncmds] cmds
}
struct macho32 {
  u32 magic
  u32 cputype = 7:x86 12:arm 18:powerpc
  u32 cpusubtype
  u32 filetype = 1:object 2:execute 4:core 6:dylib 7:dylinker 8:bundle 10:dsym 11:kext
  u32 ncmds
  u32 sizeofcmds
  u32 flags
  macho_cmd[ncmds] cmds
}
struct macho_fat_arch {
  u32be cputype = 7:x86 12:arm 18:powerpc 16777223:x86_64 16777228:arm64
  u32be cpusubtype
  u32be offset
  u32be size
  u32be align
}
struct macho_fat {
  u32be magic
  u32be narch
  macho_fat_arch[narch] archs
}

# PNG: the signature, the image header, then every chunk.
struct png_chunk {
  u32be length
  char[4] type
  bytes[length] data
  u32be crc
}
struct png {
  bytes[8] signature
  u32be ihdr_length
  char[4] ihdr_type
  u32be width
  u32be height
  u8 depth
  u8 color = 0:gray 2:rgb 3:palette 4:gray+alpha 6:rgba
  u8 compression
  u8 filter
  u8 interlace = 0:none 1:adam7
  u32be ihdr_crc
  png_chunk[*] chunks
}

# ZIP: read from the record at its end, which leads to the directory, each
# entry of which leads to the file's own header.
struct zip_local {
  u32le signature
  u16le needs
  u16le flags
  u16le method = 0:stored 8:deflate 9:deflate64 12:bzip2 14:lzma 93:zstd
  dostimele modified
  u32le crc
  u32le csize
  u32le usize
  u16le name_len
  u16le extra_len
  char[name_len] name
  bytes[extra_len] extra
}
struct zip_entry {
  u32le signature
  u16le made_by
  u16le needs
  u16le flags
  u16le method = 0:stored 8:deflate 9:deflate64 12:bzip2 14:lzma 93:zstd
  dostimele modified
  u32le crc
  u32le csize
  u32le usize
  u16le name_len
  u16le extra_len
  u16le comment_len
  u16le disk
  u16le internal_attr
  u32le external_attr
  u32le local_offset -> zip_local
  char[name_len] name
  bytes[extra_len] extra
  char[comment_len] comment
}
struct zip {
  u32le signature
  u16le disk
  u16le cd_disk
  u16le entries_here
  u16le entries
  u32le cd_size
  u32le cd_offset -> zip_entry[entries]
  u16le comment_len
  char[comment_len] comment
}

# gzip: the fixed part of the header.
struct gzip {
  u8 id1
  u8 id2
  u8 method = 8:deflate
  u8 is_text:1
  u8 has_crc:1
  u8 has_extra:1
  u8 has_name:1
  u8 has_comment:1
  u8 reserved:3
  time32le mtime
  u8 extra_flags = 2:best 4:fastest
  u8 os = 0:fat 3:unix 7:macintosh 11:ntfs 255:unknown
}
")

(defun load-builtin-templates ()
  (load-struct-text +builtin-templates+))

(load-builtin-templates)

(defun find-zip-end (rope)
  "Offset of a ZIP file's end-of-central-directory record, or NIL."
  (let* ((size (rope-chars rope))
         (start (max 0 (- size 65557)))
         (tail (rope-substring rope start size))
         (hit (search (bytes-to-chars #(#x50 #x4b 5 6)) tail :from-end t)))
    (and hit (+ start hit))))

(defun detect-builtin-format (rope)
  (flet ((starts (&rest bytes)
           (rope-starts-with-p rope (coerce bytes '(simple-array (unsigned-byte 8) (*)))))
         (byte-at (i) (and (< i (rope-chars rope)) (char-byte (rope-char rope i)))))
    (cond ((starts #x7f #x45 #x4c #x46)
           (let ((wide (not (eql (byte-at 4) 1))) (big (eql (byte-at 5) 2)))
             (values (if wide "elf64" "elf32") 0 big
                     (format nil "ELF ~:[32~;64~]-bit ~:[little~;big~]-endian" wide big))))
          ((starts #xcf #xfa #xed #xfe) (values "macho64" 0 nil "Mach-O 64-bit"))
          ((starts #xfe #xed #xfa #xcf) (values "macho64" 0 t "Mach-O 64-bit big-endian"))
          ((starts #xce #xfa #xed #xfe) (values "macho32" 0 nil "Mach-O 32-bit"))
          ((starts #xfe #xed #xfa #xce) (values "macho32" 0 t "Mach-O 32-bit big-endian"))
          ;; Java class files begin the same way, with a version where the count is.
          ((and (starts #xca #xfe #xba #xbe) (eql (byte-at 4) 0) (eql (byte-at 5) 0)
                (eql (byte-at 6) 0) (< (or (byte-at 7) 255) 20))
           (values "macho_fat" 0 t "Mach-O universal binary"))
          ((starts #x89 #x50 #x4e #x47 #x0d #x0a #x1a #x0a) (values "png" 0 t "PNG image"))
          ((starts #x1f #x8b) (values "gzip" 0 nil "gzip"))
          ((or (starts #x50 #x4b 3 4) (starts #x50 #x4b 5 6))
           (let ((end (find-zip-end rope)))
             (if end
                 (values "zip" end nil "ZIP archive (from the record at its end)")
                 (values "zip_local" 0 nil "ZIP archive (no directory found: the first file)")))))))

(pushnew 'detect-builtin-format *format-detectors*)
