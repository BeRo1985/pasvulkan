(******************************************************************************
 *                                 PasVulkan                                  *
 ******************************************************************************
 *                       Version see PasVulkan.Framework.pas                  *
 ******************************************************************************
 *                                zlib license                                *
 *============================================================================*
 *                                                                            *
 * Copyright (C) 2016-2026, Benjamin Rosseaux (benjamin@rosseaux.de)          *
 *                                                                            *
 * This software is provided 'as-is', without any express or implied          *
 * warranty. In no event will the authors be held liable for any damages      *
 * arising from the use of this software.                                     *
 *                                                                            *
 * Permission is granted to anyone to use this software for any purpose,      *
 * including commercial applications, and to alter it and redistribute it     *
 * freely, subject to the following restrictions:                             *
 *                                                                            *
 * 1. The origin of this software must not be misrepresented; you must not    *
 *    claim that you wrote the original software. If you use this software    *
 *    in a product, an acknowledgement in the product documentation would be  *
 *    appreciated but is not required.                                        *
 * 2. Altered source versions must be plainly marked as such, and must not be *
 *    misrepresented as being the original software.                          *
 * 3. This notice may not be removed or altered from any source distribution. *
 *                                                                            *
 ******************************************************************************
 *                  General guidelines for code contributors                  *
 *============================================================================*
 *                                                                            *
 * 1. Make sure you are legally allowed to make a contribution under the zlib *
 *    license.                                                                *
 * 2. The zlib license header goes at the top of each source file, with       *
 *    appropriate copyright notice.                                           *
 * 3. This PasVulkan wrapper may be used only with the PasVulkan-own Vulkan   *
 *    Pascal header.                                                          *
 * 4. After a pull request, check the status of your pull request on          *
      http://github.com/BeRo1985/pasvulkan                                    *
 * 5. Write code which's compatible with Delphi >= 2009 and FreePascal >=     *
 *    3.1.1                                                                   *
 * 6. Don't use Delphi-only, FreePascal-only or Lazarus-only libraries/units, *
 *    but if needed, make it out-ifdef-able.                                  *
 * 7. No use of third-party libraries/units as possible, but if needed, make  *
 *    it out-ifdef-able.                                                      *
 * 8. Try to use const when possible.                                         *
 * 9. Make sure to comment out writeln, used while debugging.                 *
 * 10. Make sure the code compiles on 32-bit and 64-bit platforms (x86-32,    *
 *     x86-64, ARM, ARM64, etc.).                                             *
 * 11. Make sure the code runs on all platforms with Vulkan support           *
 *                                                                            *
 ******************************************************************************)
unit PasVulkan.Scene3D.Planet.Volume;
{$i PasVulkan.inc}
{$ifndef fpc}
 {$ifdef conditionalexpressions}
  {$if CompilerVersion>=24.0}
   {$legacyifend on}
  {$ifend}
 {$endif}
{$endif}

// The volume of a planet: ground dug out of it and heaped onto it in every direction, wherever the height map alone
// cannot describe it. The height map stays the ground; the volume only exists where somebody worked.
//
// Grid. The volume lies on the octahedral equal-area grid of the height map (columns), times radial levels from the
// bottom to the top radius. A column lies exactly where the planet puts the vertex of its height map texel, the
// corrected positions along the last row and column included, so that the volume and the surface share their
// vertices. The column resolution and the number of levels are chosen when the volume is created and saved with it;
// everything else is derived from these two values.
//
// Pages. The grid is cut into pages of 8 x 8 columns x 8 levels, without a stored border; whoever needs neighbor
// values reads them from the neighbor pages. A page only exists where a surface passes through it; other places are
// untouched (the height map alone decides), uniformly air or uniformly earth. The pages of a height map tile are
// found through the table of that tile, which itself only exists once the tile has volume, so the whole table is a
// directory of tiles plus one table per tile with volume.
//
// Fields. Each sample holds three signed 16 bit values in units of 1/4000 m:
//  Carve  greater than zero inside something dug
//  Fill   greater than zero inside something heaped up
//  Delta  a correction added to the composition (smoothing, flattening, pushing, walls)
// together with the normal of the composed field. A column keeps the height and material of the map at its first
// edit through all levels, until its last edited sample is gone. Stored pages share this base with the exception
// of imported pages that had different values. The composed value, greater than zero in air, is
//  V = -smoothmax(-smoothmax(clamp(r - Height, -4 m, 4 m), Carve, k), Fill, k) + Delta
// with k = 0.2 m, where a Carve or Fill that was never written takes no part. Within a band of 8 cells around a
// surface the values are exact distances; further out they are clamped. The distance to the ground is clamped as
// well, far beyond any band, so that a correction always fits into Delta.
//
// Color pages. Where something was painted, a page has a color page besides: eight blend weights and a grass value
// per sample, from a pool of its own.
//
// Pools. Pages and color pages live in blocks of 1024, which come as they are needed and are never moved, so that the
// GPU can address the same blocks through device addresses. A freed slot is handed out again only after a number of
// frames (the frames the GPU may still be working on), see AdvanceFrame.
//
// Journals. A stroke can carry a journal id. Every sample it changes is then noted with its value before and after,
// and UndoJournal takes the stroke back where a sample still holds what the stroke made of it, so that whatever was
// changed there since stays.
//
// This unit holds the data on the CPU (the mirror of the GPU side), the reference of every stroke, the saving and the
// loading. It knows nothing of Vulkan, so that it can be tested on its own.

interface

uses SysUtils,
     Classes,
     Math,
     PasMP,
     PasVulkan.Types,
     PasVulkan.Math,
     PasVulkan.Math.Double,
     PasVulkan.Scene3D.Planet.VolumeArithmetic;

type // Raised for volume data that cannot be read or does not fit
     EpvScene3DPlanetVolume=class(Exception);

     { TpvScene3DPlanetVolumeData }

     // The volume of a planet on the CPU, see the unit comment
     TpvScene3DPlanetVolumeData=class
      public

       // The page geometry: samples along each axis of a page, as a shift and as a count
       const PageShift=3;
             PageSize=1 shl PageShift;
             PageMask=PageSize-1;
             PageColumns=PageSize*PageSize;
             PageSamples=PageColumns*PageSize;

       // The stored units per meter of a sample, the value of a Carve or Fill sample nothing was written to, and the
       // range a written sample is clamped to
       const SampleScale=4000.0;
             SampleNever=-32768;
             SampleMinimum=-32767;
             SampleMaximum=32767;

       // The kinds of table entries: untouched (the height map alone), uniformly air, uniformly earth; from
       // EntryFirstPage on the entry names a stored page (its slot plus EntryFirstPage)
       const EntryUntouched=0;
             EntryAir=1;
             EntryEarth=2;
             EntryFirstPage=16;
             EntryPageMask=TpvUInt32($0fffffff);

       // Flags of an entry on the CPU only: the entry changed since the GPU last took it (and is in the list of
       // changed pages), and the data of its page changed on the CPU, so that the GPU needs it too
       const EntryFlagDirty=TpvUInt32($80000000);
             EntryFlagDataDirty=TpvUInt32($40000000);
             EntryFlagsMask=TpvUInt32($c0000000);

       // The slots of one storage block of each pool, which are allocated together and never moved
       const SlotsPerBlock=1024;

       // The color page field of a page without one; otherwise the field holds the color page slot plus one
       const ColorPageNone=0;

       // The distance in meters over which carved, filled and the ground round off into each other
       const Blend=Double(0.2);

       // The band in cells around a surface in which the values are kept exact
       const BandCells=8;

       // The distance to the ground in meters beyond which the composition clamps it, so that a correction never
       // has to add more than Delta holds; well beyond every band and every value a stroke writes
       const GroundRange=4.0;

       // How far the samples of the last column and row of a grid lie inwards of the place their index gives, in
       // columns (see ColumnDirectionAt)
       const LastColumnInset=0.5;

       // The smallest magnitude of a composed value: it is never exactly zero
       const MinimumValue=Double(1e-5);

       // The fit of the gradient (GetGradient, volumeGradient of planet_volume.glsl): the neighbors within so many
       // columns and levels, and the smallest determinant of the blocks of three unknowns its system is solved through,
       // in units of the height of a level, below which the neighbors do not determine the gradient
       const GradientColumns=2;
       const GradientLevels=1;
       const GradientDeterminantLimit=Double(1e-12);

       // The squared distance in units of the height of a level under which a neighbor of the fit counts as at the
       // place of the sample itself (an alias of it over a fold, at the middle of a folded edge, at the pole) and is
       // left out: the true neighbors lie at least about half a column away, and in single precision on the GPU the
       // aliases come out some micrometers apart, which the inverse fourth power of the distance would weigh above
       // everything else
       const GradientSamePlace=Double(0.01);

       // The number of blend weights of a material
       const MaterialWeights=8;

       // The number of pages the pool hands out at most, unless set otherwise: a limit against abuse, not a size
       const DefaultMaximumPages=262144;

       // The version of the saved data, and the shift of each page coordinate in a page key
//     const StreamVersion=1;
       // (the newest version read; the second one is the first followed by the history of the volume, which its
       // owner writes and reads behind it, see TpvScene3DPlanetVolumeHistory; written only where there is one)
       const StreamVersion=2;
             StreamVersionPlain=1;
             StreamVersionWithHistory=2;
             KeyShiftY=12;
             KeyShiftZ=24;
             KeyMask=TpvUInt32($fff);

       // The values of one field of a page, its normals and the heights of its columns
       type TSamples=array[0..PageSamples-1] of TpvInt16;
            TNormals=array[0..PageSamples-1] of TpvUInt16;
            THeights=array[0..PageColumns-1] of TpvFloat;

            // The blend weights of the eight material layers, as the blend map of the planet holds them
            TMaterial=packed array[0..MaterialWeights-1] of TpvUInt8;
            PMaterial=^TMaterial;

            // The materials of the columns of a page
            TMaterials=array[0..PageColumns-1] of TMaterial;

            // The first two words are the validity bits of the 64 ground columns, low word first.
            // Every stored level of the same block of columns carries the same bits.
            TPageReserved=array[0..2] of TpvUInt32;

            // A block of ground heights and materials. The key of a base has page layer zero;
            // a legacy exception names its own page layer and marks just the differing columns.
            TColumnBasis=packed record
             Key:TpvUInt32;
             Valid:TpvUInt64;
             Heights:THeights;
             Materials:TMaterials;
            end;
            PColumnBasis=^TColumnBasis;
            TColumnBases=array of TColumnBasis;

            // One page; the order of the samples is column x, then column y, then level, of the columns x, then y.
            // Packed, as it is saved, uploaded and read back as it is; every field starts on a multiple of four bytes
            // and the size is a multiple of sixteen, as the GPU reads it in words.
            TPage=packed record
             Carve:TSamples;
             Fill:TSamples;
             Delta:TSamples;
             Normals:TNormals;
             Heights:THeights;
             Materials:TMaterials;
             ColorPage:TpvUInt32;
             Reserved:TPageReserved;
            end;
            PPage=^TPage;

            // The blend weights of the samples of a color page, and their grass values
            TColorWeights=array[0..PageSamples-1] of TMaterial;
            TColorGrass=array[0..PageSamples-1] of TpvUInt8;

            // One color page
            TColorPage=packed record
             Weights:TColorWeights;
             Grass:TColorGrass;
            end;
            PColorPage=^TColorPage;

            // The three fields of one sample
            TSample=packed record
             Carve:TpvInt16;
             Fill:TpvInt16;
             Delta:TpvInt16;
            end;
            PSample=^TSample;

            // The parts a composed value is made of, in meters, for the field between samples (see GetParts,
            // ComposeParts, MixParts): the distance of the radius above the ground (not yet clamped), the carve and the
            // fill (one never written as low as the edge of the band, where a stroke stops writing, and so low that
            // it has no effect at its sample, see GetParts), the correction, and the value of the sample; or for a
            // sample on the lowest or the highest level its fixed value alone
            TParts=record
             Ground:TpvDouble;
             Carve:TpvDouble;
             Fill:TpvDouble;
             Delta:TpvDouble;
             Fixed:Boolean;
             Value:TpvDouble;
            end;
            PParts=^TParts;
            TCellParts=array[0..7] of TParts;

            // Slots of a pool, and the keys of pages
            TSlots=array of TpvUInt32;
            TPageKeys=array of TpvUInt32;

            // Indices of height map tiles
            TTileIndices=array of TpvInt32;

            // A page changed for the GPU: its key, its entry, and whether the GPU needs its data
            TDirtyPage=record
             Key:TpvUInt32;
             Entry:TpvUInt32;
             WithData:Boolean;
            end;
            PDirtyPage=^TDirtyPage;
            TDirtyPages=array of TDirtyPage;

            // A page the GPU is to initialize: its key, its slot and the entry it replaced (untouched, all air or
            // all earth)
            TGPUInitialization=record
             Key:TpvUInt32;
             Slot:TpvUInt32;
             Previous:TpvUInt32;
             // The slot of the stored page of the same column of pages its ground heights and materials are copied from
             // (see ColumnSourcePage), $ffffffff for those of the height map and the blend map
             Source:TpvUInt32;
            end;
            PGPUInitialization=^TGPUInitialization;
            TGPUInitializations=array of TGPUInitialization;

            // The entries of the table of one height map tile, page x fastest, then page y, then page layer
            TEntries=array of TpvUInt32;

            // The lowest stored page holds the common base. A uniform block without a stored
            // page keeps its one base separately until it gets a page.
            TColumnBlock=record
             First:PPage;
             Layer:TpvInt32;
             Detached:TColumnBases;
             Pending:Boolean;
            end;
            PColumnBlock=^TColumnBlock;
            TColumnBlocks=array of TColumnBlock;

            // The table of one height map tile and how many stored pages it holds
            TTileTable=record
             Entries:TEntries;
             CountPages:TpvSizeInt;
             Columns:TColumnBlocks;
            end;
            PTileTable=^TTileTable;
            TTileTables=array of PTileTable;

            // One sample a journaled stroke changed: where, what it was and what the stroke made of it. Packed, as
            // it is saved as it is.
            TJournalEntry=packed record
             Key:TpvUInt32;
             SampleIndex:TpvUInt16;
             Before:TSample;
             After:TSample;
            end;
            PJournalEntry=^TJournalEntry;
            TJournalEntries=array of TJournalEntry;

            // The journal of one id, as a door keeps it for the hole it bored
            TJournal=record
             ID:TpvUInt64;
             Entries:TJournalEntries;
             CountEntries:TpvSizeInt;
            end;
            PJournal=^TJournal;
            TJournals=array of TJournal;

            // A sample the undo of a journal changes: where, what it holds now and what the undo makes of it (see
            // CollectUndoSamples)
            TUndoSample=record
             Key:TpvUInt32;
             SampleIndex:TpvUInt16;
             Current:TSample;
             Restored:TSample;
            end;
            PUndoSample=^TUndoSample;
            TUndoSamples=array of TUndoSample;

            // What a transaction notes to be put back: an entry as it was (by the key of its page), a stored page as it
            // was (by its slot), a page it made, a journal and how many entries it had, a bit per slot
            TTransactionEntry=record
             Key:TpvUInt32;
             Value:TpvUInt32;
            end;
            TTransactionEntries=array of TTransactionEntry;
            TTransactionPage=record
             Slot:TpvUInt32;
             Page:TPage;
            end;
            TTransactionPages=array of TTransactionPage;
            TTransactionMadePage=record
             Key:TpvUInt32;
             Slot:TpvUInt32;
            end;
            TTransactionMadePages=array of TTransactionMadePage;
            TTransactionJournal=record
             Index:TpvSizeInt;
             CountEntries:TpvSizeInt;
            end;
            TTransactionJournals=array of TTransactionJournal;
            TTransactionBits=array of TpvUInt32;

            // The ground height of a column of a grid of the column resolution aResolution (that of the volume that
            // asks, which need not be the planet's own, as for a volume of another grid being converted), in meters
            // from the planet center; asked for from several threads at once (the normals after a conversion)
            TColumnHeightEvent=function(const aColumnX,aColumnY,aResolution:TpvInt32):TpvFloat of object;

            // The material of the height map at a column of a grid of the column resolution aResolution
            TColumnMaterialEvent=procedure(const aColumnX,aColumnY,aResolution:TpvInt32;out aMaterial:TMaterial) of object;

            { TPool }

            // Slots of a fixed size in blocks of SlotsPerBlock, which are never moved once allocated. A freed slot
            // waits a number of frames before it is handed out again.
            TPool=class
             public
              // A slot freed and the frame from which on it may be handed out again
              type TPendingSlot=record
                    Slot:TpvUInt32;
                    Frame:TpvUInt64;
                   end;
                   PPendingSlot=^TPendingSlot;
                   TPendingSlots=array of TPendingSlot;
                   // The blocks of the pool
                   TBlocks=array of Pointer;
             private
              fSlotSize:TpvSizeInt;
              fMaximumSlots:TpvSizeInt;
              fBlocks:TBlocks;
              fCountBlocks:TpvSizeInt;
              // Slots handed out ever since the last Clear, so the next new slot
              fCountSlots:TpvSizeInt;
              // Slots that may be handed out again
              fFreeSlots:TSlots;
              fCountFreeSlots:TpvSizeInt;
              // Slots freed but still waiting for their frame
              fPendingSlots:TPendingSlots;
              fCountPendingSlots:TpvSizeInt;
              // Slots in use
              fCountUsed:TpvSizeInt;
              // The current frame and the frames a freed slot waits
              fFrame:TpvUInt64;
              fFreeDelay:TpvUInt32;
             public
              constructor Create(const aSlotSize,aMaximumSlots:TpvSizeInt); reintroduce;
              destructor Destroy; override;
              function Allocate(out aSlot:TpvUInt32):Boolean;
              procedure Release(const aSlot:TpvUInt32);
              procedure ReserveReleases(const aCount:TpvSizeInt);
              procedure AdvanceFrame;
              function GetSlot(const aSlot:TpvUInt32):Pointer; inline;
              procedure Clear;
              function Compact(out aMap:TSlots):Boolean;
             public
              property SlotSize:TpvSizeInt read fSlotSize;
              property MaximumSlots:TpvSizeInt read fMaximumSlots write fMaximumSlots;
              property CountBlocks:TpvSizeInt read fCountBlocks;
              property CountUsed:TpvSizeInt read fCountUsed;
              property CountPending:TpvSizeInt read fCountPendingSlots;
              property FreeDelay:TpvUInt32 read fFreeDelay write fFreeDelay;
            end;

      private
       type TGradientSample=record
             Position:TpvVector3D;
             Value:TpvDouble;
            end;
            TGradientCache=array[-GradientLevels..PageMask+GradientLevels,
                                 -GradientColumns..PageMask+GradientColumns,
                                 -GradientColumns..PageMask+GradientColumns] of TGradientSample;
            PGradientCache=^TGradientCache;
            TTransactionDetached=record
             Block:PColumnBlock;
             Bases:TColumnBases;
            end;
            // A page as two copies of the volume compare it (see SyncPageHash): its three fields with the levels above
            // the grid as untouched, its color page with those levels zeroed, the ground heights and materials of the
            // valid columns of its column of pages as the lowest stored page holds them, and those its own layer holds
            // apart from them
            TSyncPage=record
             Carve:TSamples;
             Fill:TSamples;
             Delta:TSamples;
             HasColor:Boolean;
             Color:TColorPage;
             Valid:TpvUInt64;
             BaseHeights:THeights;
             BaseMaterials:TMaterials;
             Exceptions:TpvUInt64;
             Heights:THeights;
             Materials:TMaterials;
            end;
            PSyncPage=^TSyncPage;
            TSyncBytes=array of TpvUInt8;
      private
       fColumnResolution:TpvInt32;
       fCountLevels:TpvInt32;
       fTileMapResolution:TpvInt32;
       fBottomRadius:TpvDouble;
       fTopRadius:TpvDouble;
       fLevelHeight:TpvDouble;
       // The band in meters and its stored value
       fBand:TpvDouble;
       // The grid in micrometers for the integer arithmetic (TpvVolumeArithmetic): the bottom radius, the span to the
       // top radius, the intervals between the levels, and the band
       // The version of the data last read by LoadFromStream (whether the history follows it), 0 before any
       fLoadedStreamVersion:TpvUInt32;
       fBottomMicrometers:TpvInt64;
       fSpanMicrometers:TpvInt64;
       fBandMicrometers:TpvInt64;
       fBandSample:TpvInt16;
       // Pages along each horizontal axis of the planet and of a tile, and page layers from bottom to top
       fPagesPerAxis:TpvInt32;
       fPagesPerTileAxis:TpvInt32;
       fPageLayers:TpvInt32;
       fEntriesPerTile:TpvInt32;
       // The tables, nil for a tile without volume
       fTileTables:TTileTables;
       // The storage of the pages and of the color pages
       fPagePool:TPool;
       fColorPagePool:TPool;
       // The number of stored pages
       fCountPages:TpvSizeInt;
       // The keys of pages whose data or entry changed since the GPU last took them
       fDirtyKeys:TPageKeys;
       fCountDirtyKeys:TpvSizeInt;
       // The tiles whose table was created since the GPU last took them
       fDirtyTiles:TTileIndices;
       fCountDirtyTiles:TpvSizeInt;
       // The pages the GPU is to initialize itself
       fGPUInitializations:TGPUInitializations;
       fCountGPUInitializations:TpvSizeInt;
       // For each slot how many of these pages are in it, so that ColumnSourcePage finds a page still to be made by
       // the GPU without going through the whole list for each page (a large brush makes thousands of pages at once)
       fGPUInitializationSlotCounts:TpvUInt32DynamicArray;
       // The journals by id
       fJournals:TJournals;
       fCountJournals:TpvSizeInt;
       // Raised by every Clear, so that the GPU side knows to drop all it holds rather than only the marked pages
       fClearCount:TpvUInt64;
       fOnColumnHeight:TColumnHeightEvent;
       fOnColumnMaterial:TColumnMaterialEvent;
       fLoadingPages:Boolean;
       fNeedsColumnBases:Boolean;
       fPendingBases:TPageKeys;
       fCountPendingBases:TpvSizeInt;
       fPendingExceptions:TTransactionEntries;
       fCountPendingExceptions:TpvSizeInt;
       // An open transaction (see BeginTransaction): the entries as they were before it changed them (in the order
       // noted, put back the other way round), copies of the stored pages it changed, the pages it made, the tables it
       // made, the journals whose entries it added to, a bit per slot saved or made, and the counts at its beginning
       fTransactionActive:Boolean;
       fTransactionEntries:TTransactionEntries;
       fCountTransactionEntries:TpvSizeInt;
       fTransactionPages:TTransactionPages;
       fCountTransactionPages:TpvSizeInt;
       fTransactionDetached:array of TTransactionDetached;
       fTransactionMade:TTransactionMadePages;
       fCountTransactionMade:TpvSizeInt;
       fTransactionTables:TTileIndices;
       fCountTransactionTables:TpvSizeInt;
       fTransactionJournals:TTransactionJournals;
       fCountTransactionJournals:TpvSizeInt;
       fTransactionSlotBits:TTransactionBits;
       fTransactionCountJournals:TpvSizeInt;
       fTransactionCountDirtyKeys:TpvSizeInt;
       fTransactionCountDirtyTiles:TpvSizeInt;
       fTransactionCountGPUInitializations:TpvSizeInt;
       // The original list where TakeGPUInitializations handed it out during this transaction
       fTransactionGPUInitializations:TGPUInitializations;
       fTransactionCountPages:TpvSizeInt;
       // The keys of pages whose content may have changed since TakeSyncKeys took them last (doubles allowed), and
       // whether everything may have changed (after a Clear, or more changes than the list holds)
       fSyncKeys:TPageKeys;
       fCountSyncKeys:TpvSizeInt;
       fSyncAll:Boolean;
       procedure NoteSyncKey(const aKey:TpvUInt32);
       function CaptureSyncPage(const aPageX,aPageY,aPageZ:TpvInt32;out aSync:TSyncPage):Boolean;
       procedure EncodeSyncPage(const aKey:TpvUInt32;const aSync:PSyncPage;const aCompact:Boolean;out aBytes:TSyncBytes;out aCount:TpvSizeInt);
       function DecodeSyncPage(const aKey:TpvUInt32;const aBytes:TSyncBytes;const aCount:TpvSizeInt;out aSync:TSyncPage):Boolean;
       function ApplySyncPage(const aPageX,aPageY,aPageZ:TpvInt32;const aSync:TSyncPage):Boolean;
       procedure NoteEntry(const aKey,aValue:TpvUInt32);
       procedure NotePage(const aPageX,aPageY,aPageZ:TpvInt32);
       procedure NoteMade(const aKey,aSlot:TpvUInt32);
       procedure NoteTable(const aTileIndex:TpvSizeInt);
       procedure NoteJournal(const aIndex:TpvSizeInt);
       procedure ReserveMaking(const aCount:TpvSizeInt;const aForGPU:Boolean);
       procedure EnsureGPUInitializationSlot(const aSlot:TpvUInt32);
       procedure NoteGPUInitializationSlot(const aSlot:TpvUInt32);
       procedure ForgetGPUInitializationSlot(const aSlot:TpvUInt32);
       function GetTileTable(const aPageX,aPageY:TpvInt32;const aCreate:Boolean):PTileTable;
       function GetEntryPointer(const aPageX,aPageY,aPageZ:TpvInt32;const aCreate:Boolean):PpvUInt32;
       procedure MarkDirty(const aEntry:PpvUInt32;const aKey:TpvUInt32;const aWithData:Boolean);
       procedure UniformSample(const aEntry:TpvUInt32;out aSample:TSample);
       function ColumnBlock(const aPageX,aPageY:TpvInt32):PColumnBlock; inline;
       procedure RegisterPage(const aPageX,aPageY,aPageZ:TpvInt32;const aPage:PPage);
       procedure ReindexColumn(const aPageX,aPageY:TpvInt32);
       procedure SetUniformEntry(const aPageX,aPageY,aPageZ:TpvInt32;const aEntry:TpvUInt32);
       function BaseWouldChange(const aPageX,aPageY,aPageZ:TpvInt32):Boolean;
       class function PageMaskBits(const aPage:PPage):TpvUInt64; static; inline;
       class procedure SetPageMaskBits(const aPage:PPage;const aMask:TpvUInt64); static; inline;
       function PageCoverage(const aPage:PPage;const aPageZ:TpvInt32):TpvUInt64;
       function ColumnCoverage(const aPageX,aPageY:TpvInt32):TpvUInt64;
       procedure InitializeBases(const aStored:Boolean);
       procedure SetBasis(const aPageX,aPageY:TpvInt32;const aBasis:TColumnBasis;const aReplace:Boolean);
       function RefreshBasis(const aPageX,aPageY:TpvInt32):Boolean;
       procedure CheckException(const aPageX,aPageY,aPageZ,aColumn:TpvInt32);
       procedure IncludeExceptionPages(const aExceptions:TColumnBases;var aKeys:TPageKeys;var aCount:TpvSizeInt);
       procedure RefreshColumnNormals(const aKeys:TPageKeys;const aCount:TpvSizeInt;
                                      const aAround:TPageKeys=nil;const aCountAround:TpvSizeInt=0);
       procedure ResolvePendingBases(out aChanged:TPageKeys;out aCount:TpvSizeInt);
       procedure ApplyColumnBases(const aBases,aExceptions:TColumnBases;var aChanged:TPageKeys;var aCount:TpvSizeInt);
       function DoWriteSamples(const aSamples:TUndoSamples;const aCount:TpvSizeInt;const aCompact,aRestore:Boolean;
                               const aBases,aExceptions:TColumnBases):TpvSizeInt;
       procedure FinishBases;
       procedure DropPendingBases;
       function ColumnKeepsPage(const aPageX,aPageY,aPageZ:TpvInt32;const aKind:TpvUInt32):Boolean;
       procedure InitializePage(const aPage:PPage;const aPageX,aPageY,aPageZ:TpvInt32;const aEntry:TpvUInt32);
       procedure ReleasePage(const aPage:PPage;const aSlot:TpvUInt32);
       function FindJournal(const aID:TpvUInt64):PJournal;
       function GetJournalID(const aIndex:TpvSizeInt):TpvUInt64;
       function GetFreeDelay:TpvUInt32;
       procedure SetFreeDelay(const aFreeDelay:TpvUInt32);
       function GetMaximumPages:TpvSizeInt;
       procedure SetMaximumPages(const aMaximumPages:TpvSizeInt);
       procedure LoadNative(const aStream:TStream;const aCountEntries,aCountJournals:TpvUInt32);
       procedure ConvertFrom(const aSource:TpvScene3DPlanetVolumeData;const aSourceLastColumnInset:TpvDouble;
                             const aKeepSourceHeights:Boolean);
       function FitGradient(const aColumnX,aColumnY,aLevel:TpvInt32;const aCache:PGradientCache):TpvVector3D;
       procedure CompactSlots;
       procedure ComputePageNormals(const aPage:PPage;const aPageX,aPageY,aPageZ:TpvInt32);
       procedure ComputePageNormalsParallelForJob(const aJob:PPasMPJob;const aThreadIndex:TPasMPInt32;const aData:pointer;
                                                  const aFromIndex,aToIndex:TPasMPNativeInt);
      public
       constructor Create(const aColumnResolution,aCountLevels,aTileMapResolution:TpvInt32;
                          const aBottomRadius,aTopRadius:TpvDouble); reintroduce;
       destructor Destroy; override;
       class procedure WrapColumn(const aColumnX,aColumnY,aResolution:TpvInt32;out aWrappedX,aWrappedY:TpvInt32); static;
       class function OctEqualAreaUnsignedDecode(const aU,aV:TpvDouble):TpvVector3D; static;
       class procedure OctEqualAreaUnsignedEncode(const aDirection:TpvVector3D;out aU,aV:TpvDouble); static;
       procedure NearestColumn(const aDirection:TpvVector3D;out aColumnX,aColumnY:TpvInt32);
       class function ColumnDirectionAt(const aColumnX,aColumnY,aResolution:TpvInt32):TpvVector3D; static;
       class function HeightMapRadius(const aBottom,aTop,aTexel:TpvFloat):TpvFloat; static;
       class function EncodeSample(const aMeters:TpvDouble):TpvInt16; static;
       class function DecodeSample(const aValue:TpvInt16):TpvDouble; static; inline;
       class function SmoothMaximum(const aA,aB,aK:TpvDouble):TpvDouble; static;
       class function EncodeNormal(const aNormal:TpvVector3D):TpvUInt16; static;
       class function DecodeNormal(const aValue:TpvUInt16):TpvVector3D; static;
       class function SampleIndex(const aLocalX,aLocalY,aLocalZ:TpvInt32):TpvInt32; static; inline;
       function PageKey(const aPageX,aPageY,aPageZ:TpvInt32):TpvUInt32; inline;
       procedure KeyToPage(const aKey:TpvUInt32;out aPageX,aPageY,aPageZ:TpvInt32); inline;
       function LevelRadius(const aLevel:TpvInt32):TpvDouble; inline;
       function ColumnHeight(const aColumnX,aColumnY:TpvInt32):TpvDouble;
       procedure ColumnMaterial(const aColumnX,aColumnY:TpvInt32;out aMaterial:TMaterial);
       function ColumnDirection(const aColumnX,aColumnY:TpvInt32):TpvVector3D;
       function SamplePosition(const aColumnX,aColumnY,aLevel:TpvInt32):TpvVector3D;
       // The planet-local position of a sample in micrometers, by the integer arithmetic: the direction of its column
       // (TpvVolumeArithmetic.ColumnDirectionQ30) times the radius of its level in micrometers
       procedure SamplePositionMicrometers(const aColumnX,aColumnY,aLevel:TpvInt32;out aX,aY,aZ:TpvInt64);
       function GetSlotPage(const aSlot:TpvUInt32):PPage; inline;
       function GetSlotColorPage(const aSlot:TpvUInt32):PColorPage; inline;
       function GetTileTableByIndex(const aTileIndex:TpvSizeInt):PTileTable; inline;
       function GetEntry(const aPageX,aPageY,aPageZ:TpvInt32):TpvUInt32;
       function FindPage(const aPageX,aPageY,aPageZ:TpvInt32):PPage;
       function FindColorPage(const aPage:PPage):PColorPage;
       function AcquirePage(const aPageX,aPageY,aPageZ:TpvInt32;const aMarkExisting:Boolean=true):PPage;
       function AcquireColorPage(const aPageX,aPageY,aPageZ:TpvInt32):PColorPage;
       procedure SetUniform(const aPageX,aPageY,aPageZ:TpvInt32;const aEntry:TpvUInt32);
       procedure CopyUniformEntry(const aSource:TpvScene3DPlanetVolumeData;const aPageX,aPageY,aPageZ:TpvInt32);
       function CompactPage(const aPageX,aPageY,aPageZ:TpvInt32):Boolean;
       procedure GetSample(const aColumnX,aColumnY,aLevel:TpvInt32;out aSample:TSample);
       procedure SetSample(const aColumnX,aColumnY,aLevel:TpvInt32;const aSample:TSample);
       function TrySetSample(const aColumnX,aColumnY,aLevel:TpvInt32;const aSample:TSample):Boolean;
       function GetComposeHeight(const aColumnX,aColumnY,aLevel:TpvInt32):TpvDouble;
       // The ground height a sample of the column is composed with where this side keeps it (its own page, or the basis
       // of the column for a layer without page); false where it is the height map's (the column not edited)
       function GetStoredComposeHeight(const aColumnX,aColumnY,aLevel:TpvInt32;out aHeight:TpvDouble):Boolean;
       procedure GetComposeMaterial(const aColumnX,aColumnY,aLevel:TpvInt32;out aMaterial:TMaterial);
       function ColumnSourcePage(const aPageX,aPageY:TpvInt32;out aSlot:TpvUInt32):PPage;
       class function ColumnValid(const aPage:PPage;const aIndex:TpvInt32):Boolean; static; inline;
       procedure CaptureColumnBases(const aKeys:TPageKeys;const aCount:TpvSizeInt;out aBases:TColumnBases);
       procedure CaptureColumnExceptions(const aBases:TColumnBases;out aExceptions:TColumnBases);
       procedure RestoreColumnBases(const aBases,aExceptions:TColumnBases);
       function ComposeValue(const aRadius,aHeight:TpvDouble;const aSample:TSample):TpvDouble;
       function GetValue(const aColumnX,aColumnY,aLevel:TpvInt32):TpvDouble;
       procedure GetParts(const aColumnX,aColumnY,aLevel:TpvInt32;out aParts:TParts);
       procedure PartsOfSample(const aSample:TSample;const aLevel:TpvInt32;const aHeight:TpvDouble;out aParts:TParts);
       procedure CorrectSample(const aRadius,aHeight,aWanted:TpvDouble;var aSample:TSample);
       function ComposeParts(const aParts:TParts):TpvDouble;
       function ComposeShiftedParts(const aParts:TParts;const aShift:TpvDouble):TpvDouble;
       class procedure ShiftParts(const aParts:TParts;const aShift:TpvDouble;out aShifted:TParts); static;
       function MixParts(const aParts:TCellParts;const aU,aV,aW:TpvDouble):TpvDouble;
       function MixPartsAlong(const aFirst,aSecond:TParts;const aT:TpvDouble):TpvDouble;
       class procedure SmoothMaximumDerivatives(const aA,aB,aK:TpvDouble;out aDA,aDB:TpvDouble); static;
       procedure ComposeShiftedPartsDerivatives(const aParts:TParts;const aShift:TpvDouble;
                                                out aGround,aCarve,aFill:TpvDouble);
       function MixPartsGradient(const aParts:TCellParts;const aU,aV,aW:TpvDouble):TpvVector3D;
       function GetGradient(const aColumnX,aColumnY,aLevel:TpvInt32):TpvVector3D;
       procedure UpdatePageNormals(const aPageX,aPageY,aPageZ:TpvInt32);
       procedure UpdatePageNormalsAround(const aPageX,aPageY,aPageZ:TpvInt32);
       procedure AddJournalEntry(const aID:TpvUInt64;const aKey:TpvUInt32;const aSampleIndex:TpvInt32;
                                 const aBefore,aAfter:TSample);
       function HasJournal(const aID:TpvUInt64):Boolean;
       function GetJournal(const aID:TpvUInt64):PJournal;
       function ValidJournalPlace(const aKey:TpvUInt32;const aSampleIndex:TpvInt32):Boolean;
       function CollectUndoSamples(const aID:TpvUInt64;out aSamples:TUndoSamples):TpvSizeInt;
       class function SortUniqueKeys(const aKeys:TPageKeys;const aCount:TpvSizeInt;out aSorted:TPageKeys):TpvSizeInt; static;
       function FreePageSlots:TpvSizeInt;
       function CountMissingPages(const aKeys:TPageKeys;const aCount:TpvSizeInt):TpvSizeInt;
       procedure CompletePages(const aKeys:TPageKeys;const aCount:TpvSizeInt);
       procedure MarkPageForGPU(const aKey:TpvUInt32);
       procedure MarkTileForGPU(const aTileIndex:TpvSizeInt);
       procedure MarkAllPagesForGPU;
       function ReservePages(const aKeys:TPageKeys;const aCount:TpvSizeInt;const aForGPU:Boolean):Boolean;
       function PagesAround(const aKeys:TPageKeys;const aCount:TpvSizeInt;out aAround:TPageKeys):TpvSizeInt;
       procedure ReserveCompaction(const aCount:TpvSizeInt);
       procedure CompactPages(const aKeys:TPageKeys;const aCount:TpvSizeInt);
       procedure BeginTransaction;
       procedure CommitTransaction;
       procedure RollbackTransaction;
       function UndoJournal(const aID:TpvUInt64):TpvSizeInt;
       // Include the pages needed for a subsequent restoration of legacy ground values
       // in the same reservation as the samples, before any changes are made.
       function WriteSamples(const aSamples:TUndoSamples;const aCount:TpvSizeInt;const aCompact:Boolean=true;
                             const aExceptions:TColumnBases=nil):TpvSizeInt;
       function WriteSamplesWithBases(const aSamples:TUndoSamples;const aCount:TpvSizeInt;
                                      const aBases,aExceptions:TColumnBases):TpvSizeInt;
       procedure ForgetJournal(const aID:TpvUInt64);
       function TakeDirtyKeys(out aKeys:TPageKeys):TpvSizeInt;
       function TakeDirtyPages(out aPages:TDirtyPages):TpvSizeInt;
       function AcquirePageForGPU(const aPageX,aPageY,aPageZ:TpvInt32):PPage;
       function TakeGPUInitializations(out aInitializations:TGPUInitializations):TpvSizeInt;
       function ReplacePageData(const aPageX,aPageY,aPageZ:TpvInt32;const aPage:TPage):Boolean;
       function TakeDirtyTiles(out aTiles:TTileIndices):TpvSizeInt;
       procedure AdvanceFrame;
       function HasContent:Boolean;
       function HasGeometry:Boolean;
       procedure Clear;
       class procedure SaveEmptyToStream(const aStream:TStream;const aVersion:TpvUInt32;const aColumnResolution,aCountLevels:TpvInt32;
                                         const aBottomRadius,aTopRadius:TpvDouble); static;
       class function IsEmptyGrid(const aStream:TStream;const aTileMapResolution:TpvInt32;out aHistoryOffset:TpvSizeInt):Boolean; static;
       class procedure ReadStreamGrid(const aStream:TStream;out aColumnResolution,aCountLevels:TpvUInt32;out aLevelHeight:TpvDouble); static;
       procedure SaveToStream(const aStream:TStream;const aVersion:TpvUInt32=StreamVersionPlain);
       // If the two accompanying maps are still being loaded, defer any legacy uniform
       // columns until KeepColumnBases. Conversion to a different grid needs the maps now.
       procedure LoadFromStream(const aStream:TStream;const aDeferBases:Boolean=false);
       class function SeekHistory(const aStream:TStream):Boolean; static;
       function NeedsColumnBases:Boolean;
       // Gives every column of pages with uniform entries only (no stored page, so no ground heights and materials of
       // its own, as compaction of an older version gave them up) one stored page with the heights and materials of the
       // accompanying maps. Existing bases are preserved.
       procedure KeepColumnBases;
       function StreamNeedsConversion(const aStream:TStream):Boolean;
       procedure LoadFrom(const aSource:TpvScene3DPlanetVolumeData;const aSourceLastColumnInset:TpvDouble=LastColumnInset;
                          const aKeepSourceHeights:Boolean=false);
       // The comparison of pages between two copies of a volume of the same grid, page by page at their coordinates: the
       // xxHash64 of what a page means (its coordinates, its fields as they compose whether stored or uniform, its color
       // page, the ground heights and materials of the valid columns of its column of pages and those of its own layer
       // apart from them, the grid and the arithmetic contract), never of how it is stored (slot, padding, normals,
       // compaction), 0 for an untouched page (untouched fields, no color page, no ground of its own) and for a key
       // outside of the grid
       function SyncPageHash(const aKey:TpvUInt32):TpvUInt64;
       // Whether a page is untouched in that sense
       function SyncPageUntouched(const aKey:TpvUInt32):Boolean;
       // The keys of the pages that are not untouched, in the order of the keys from aCursor on, at most aMaximum; aCursor
       // follows the last key handed out (the key after the end of the grid at the end); 0 at the end
       function NextSyncPageKeys(var aCursor:TpvUInt64;const aMaximum:TpvSizeInt;var aKeys:TpvUInt32DynamicArray):TpvSizeInt;
       // The keys of the pages whose hash may have changed since the last call, each once and sorted (with the other
       // pages of their columns of pages that are not untouched entries, whose ground may have changed with them); -1
       // where anything may have changed (after a Clear, or more changes than were kept), with aKeys empty
       function TakeSyncKeys(var aKeys:TpvUInt32DynamicArray):TpvSizeInt;
       // A page written for another copy of the volume of the same grid (all its hash reads, an untouched one too) with
       // a head and a checksum of its own; false for a key outside of the grid
       function SaveSyncPage(const aKey:TpvUInt32;const aStream:TStream):Boolean;
       // A page as SaveSyncPage wrote it put in place of the page of aKey: its fields, its color page and the ground of
       // its column of pages and of its own layer, the pages changed marked for the GPU and their normals and those of
       // their neighbors made anew; false with nothing changed for data that is damaged or of another grid or key, and
       // where the pool cannot hold its pages (nothing changed that the hash reads). Not within a transaction.
       function LoadSyncPage(const aKey:TpvUInt32;const aStream:TStream):Boolean;
      public
       property ColumnResolution:TpvInt32 read fColumnResolution;
       property CountLevels:TpvInt32 read fCountLevels;
       property TileMapResolution:TpvInt32 read fTileMapResolution;
       property BottomRadius:TpvDouble read fBottomRadius;
       property TopRadius:TpvDouble read fTopRadius;
       property LevelHeight:TpvDouble read fLevelHeight;
       property Band:TpvDouble read fBand;
       property LoadedStreamVersion:TpvUInt32 read fLoadedStreamVersion;
       property BottomMicrometers:TpvInt64 read fBottomMicrometers;
       property SpanMicrometers:TpvInt64 read fSpanMicrometers;
       property BandMicrometers:TpvInt64 read fBandMicrometers;
       property BandSample:TpvInt16 read fBandSample;
       property PagesPerAxis:TpvInt32 read fPagesPerAxis;
       property PagesPerTileAxis:TpvInt32 read fPagesPerTileAxis;
       property PageLayers:TpvInt32 read fPageLayers;
       property EntriesPerTile:TpvInt32 read fEntriesPerTile;
       property CountPages:TpvSizeInt read fCountPages;
       property CountJournals:TpvSizeInt read fCountJournals;
       property JournalIDs[const aIndex:TpvSizeInt]:TpvUInt64 read GetJournalID;
       property TransactionActive:Boolean read fTransactionActive;
       property CountDirtyKeys:TpvSizeInt read fCountDirtyKeys;
       property CountDirtyTiles:TpvSizeInt read fCountDirtyTiles;
       property CountGPUInitializations:TpvSizeInt read fCountGPUInitializations;
       property PagePool:TPool read fPagePool;
       property ColorPagePool:TPool read fColorPagePool;
       property ClearCount:TpvUInt64 read fClearCount;
       property FreeDelay:TpvUInt32 read GetFreeDelay write SetFreeDelay;
       property MaximumPages:TpvSizeInt read GetMaximumPages write SetMaximumPages;
       property OnColumnHeight:TColumnHeightEvent read fOnColumnHeight write fOnColumnHeight;
       property OnColumnMaterial:TColumnMaterialEvent read fOnColumnMaterial write fOnColumnMaterial;
     end;

implementation

uses PasVulkan.Hash.xxHash64;

type // The signature of the saved data
     TVolumeStreamSignature=array[0..3] of AnsiChar;

const StreamSignature:TVolumeStreamSignature=('V','L','P','D');

      // The data of one page for another copy of the volume (see SaveSyncPage) and what the hash of a page reads: its
      // signature, its version, the version of the integer arithmetic every machine computes alike (VC1), the format of
      // the samples of the fields, and the most bytes its data may have
      SyncPageSignature:TVolumeStreamSignature=('V','L','P','S');
      SyncPageVersion=1;
      SyncPageContract=1;
      SyncPageFieldFormat=1;
      SyncPageMaximumBytes=65536;

      // The kinds of saved entries besides the uniform ones: a stored page, and a stored page with its color page
      StreamKindPage=16;
      StreamKindPageWithColor=17;
      // The old layout had no valid-column bits and no separate bases after the journals.
      StreamColumnBases=$314c4f43; // COL1

type // The head of the saved data: what the pages were made for and how much follows
     TVolumeStreamHeader=packed record
      Signature:TVolumeStreamSignature;
      Version:TpvUInt32;
      ColumnResolution:TpvUInt32;
      CountLevels:TpvUInt32;
      PageSize:TpvUInt32;
      Reserved:TpvUInt32;
      LevelHeight:TpvDouble;
      BottomRadius:TpvDouble;
      TopRadius:TpvDouble;
      CountEntries:TpvUInt32;
      CountJournals:TpvUInt32;
      CountPieces:TpvUInt32;
      Reserved2:TpvUInt32;
     end;

     // One saved table entry: the page coordinates and the entry kind; a stored page follows it, and its color page
     // follows that where it has one
     TVolumeStreamEntry=packed record
      PageX:TpvUInt16;
      PageY:TpvUInt16;
      PageZ:TpvUInt16;
      Kind:TpvUInt16;
     end;

{ TpvScene3DPlanetVolumeData.TPool }

// A pool of slots of aSlotSize bytes, at most aMaximumSlots of them in use
constructor TpvScene3DPlanetVolumeData.TPool.Create(const aSlotSize,aMaximumSlots:TpvSizeInt);
begin
 inherited Create;
 fSlotSize:=aSlotSize;
 fMaximumSlots:=aMaximumSlots;
 fBlocks:=nil;
 fCountBlocks:=0;
 fCountSlots:=0;
 fFreeSlots:=nil;
 fCountFreeSlots:=0;
 fPendingSlots:=nil;
 fCountPendingSlots:=0;
 fCountUsed:=0;
 fFrame:=0;
 fFreeDelay:=0;
end;

// Frees the blocks
destructor TpvScene3DPlanetVolumeData.TPool.Destroy;
begin
 Clear;
 inherited Destroy;
end;

// A slot to use, zeroed where it is new: a slot freed before and done waiting, else the next one, with a new block
// where the last one is full. False where the pool holds as many slots in use as it may.
function TpvScene3DPlanetVolumeData.TPool.Allocate(out aSlot:TpvUInt32):Boolean;
var Block:Pointer;
begin

 // Not beyond the limit
 if fCountUsed>=fMaximumSlots then begin
  aSlot:=0;
  result:=false;
  exit;
 end;

 // A slot freed before
 if fCountFreeSlots>0 then begin
  dec(fCountFreeSlots);
  aSlot:=fFreeSlots[fCountFreeSlots];
  inc(fCountUsed);
  result:=true;
  exit;
 end;

 // The next slot, with a new block where the last one is full
 if (fCountSlots div SlotsPerBlock)>=fCountBlocks then begin
  if length(fBlocks)<=fCountBlocks then begin
   SetLength(fBlocks,(fCountBlocks*2)+16);
  end;
  GetMem(Block,fSlotSize*SlotsPerBlock);
  FillChar(Block^,fSlotSize*SlotsPerBlock,#0);
  fBlocks[fCountBlocks]:=Block;
  inc(fCountBlocks);
 end;
 aSlot:=fCountSlots;
 inc(fCountSlots);
 inc(fCountUsed);
 result:=true;

end;

// A slot given back; it waits FreeDelay frames before it is handed out again
procedure TpvScene3DPlanetVolumeData.TPool.Release(const aSlot:TpvUInt32);
var PendingSlot:PPendingSlot;
begin
 // The room first, so that a failing allocation leaves the pool as it was
 ReserveReleases(1);
 dec(fCountUsed);
 if fFreeDelay=0 then begin
  fFreeSlots[fCountFreeSlots]:=aSlot;
  inc(fCountFreeSlots);
 end else begin
  PendingSlot:=@fPendingSlots[fCountPendingSlots];
  PendingSlot^.Slot:=aSlot;
  PendingSlot^.Frame:=fFrame+fFreeDelay;
  inc(fCountPendingSlots);
 end;
end;

// Makes room for aCount more slots given back, so that Release cannot fail on an allocation for them
procedure TpvScene3DPlanetVolumeData.TPool.ReserveReleases(const aCount:TpvSizeInt);
begin
 if length(fFreeSlots)<(fCountFreeSlots+aCount) then begin
  SetLength(fFreeSlots,((fCountFreeSlots+aCount)*2)+16);
 end;
 if length(fPendingSlots)<(fCountPendingSlots+aCount) then begin
  SetLength(fPendingSlots,((fCountPendingSlots+aCount)*2)+16);
 end;
end;

// The next frame: the freed slots whose wait is over may be handed out again. The pending slots are in the order of
// their frames, as every slot waits the same number of frames.
procedure TpvScene3DPlanetVolumeData.TPool.AdvanceFrame;
var Index,Done:TpvSizeInt;
begin
 inc(fFrame);

 // The slots done waiting
 Done:=0;
 while (Done<fCountPendingSlots) and (fPendingSlots[Done].Frame<=fFrame) do begin
  if length(fFreeSlots)<=fCountFreeSlots then begin
   SetLength(fFreeSlots,(fCountFreeSlots*2)+16);
  end;
  fFreeSlots[fCountFreeSlots]:=fPendingSlots[Done].Slot;
  inc(fCountFreeSlots);
  inc(Done);
 end;

 // The others to the front
 if Done>0 then begin
  for Index:=Done to fCountPendingSlots-1 do begin
   fPendingSlots[Index-Done]:=fPendingSlots[Index];
  end;
  dec(fCountPendingSlots,Done);
 end;

end;

// The memory of a slot
function TpvScene3DPlanetVolumeData.TPool.GetSlot(const aSlot:TpvUInt32):Pointer;
begin
 result:=Pointer(TpvPtrUInt(TpvPtrUInt(fBlocks[aSlot div SlotsPerBlock])+
                            (TpvPtrUInt(aSlot mod SlotsPerBlock)*TpvPtrUInt(fSlotSize))));
end;

// Forgets every slot and frees the blocks
procedure TpvScene3DPlanetVolumeData.TPool.Clear;
var Index:TpvSizeInt;
begin
 for Index:=0 to fCountBlocks-1 do begin
  FreeMem(fBlocks[Index]);
 end;
 fBlocks:=nil;
 fCountBlocks:=0;
 fCountSlots:=0;
 fFreeSlots:=nil;
 fCountFreeSlots:=0;
 fPendingSlots:=nil;
 fCountPendingSlots:=0;
 fCountUsed:=0;
end;

// Moves the slots in use to the front, in their order, and frees the blocks no longer needed; the free and the
// pending slots are forgotten, the slots after the last one in use zeroed as new ones are. aMap gives for each slot
// handed out before its new number (the free and pending ones keep theirs, as nothing refers to them). Only for a
// pool whose slots nobody else has seen yet (a volume filled anew before any of it went to the GPU), as every slot
// in use may get a new number. False where nothing moved.
function TpvScene3DPlanetVolumeData.TPool.Compact(out aMap:TSlots):Boolean;
type TSlotFlags=array of Boolean;
var Unused:TSlotFlags;
    Index,Next,CountBlocksNeeded:TpvSizeInt;
    Block:Pointer;
begin
 aMap:=nil;
 SetLength(aMap,fCountSlots);
 result:=false;

 // The slots not in use
 Unused:=nil;
 SetLength(Unused,fCountSlots);
 for Index:=0 to fCountSlots-1 do begin
  Unused[Index]:=false;
 end;
 for Index:=0 to fCountFreeSlots-1 do begin
  Unused[fFreeSlots[Index]]:=true;
 end;
 for Index:=0 to fCountPendingSlots-1 do begin
  Unused[fPendingSlots[Index].Slot]:=true;
 end;

 // Those in use to the front, in their order: a slot moves only to a lower number, whose own content went before
 Next:=0;
 for Index:=0 to fCountSlots-1 do begin
  if Unused[Index] then begin
   aMap[Index]:=Index;
  end else begin
   aMap[Index]:=Next;
   if Next<>Index then begin
    Move(GetSlot(Index)^,GetSlot(Next)^,fSlotSize);
    result:=true;
   end;
   inc(Next);
  end;
 end;
 Assert(Next=fCountUsed);

 // The blocks after the last one needed freed, the slots after the last one in use zeroed
 CountBlocksNeeded:=(Next+(SlotsPerBlock-1)) div SlotsPerBlock;
 for Index:=CountBlocksNeeded to fCountBlocks-1 do begin
  FreeMem(fBlocks[Index]);
  fBlocks[Index]:=nil;
  result:=true;
 end;
 fCountBlocks:=CountBlocksNeeded;
 if (Next mod SlotsPerBlock)<>0 then begin
  Block:=fBlocks[Next div SlotsPerBlock];
  FillChar(Pointer(TpvPtrUInt(TpvPtrUInt(Block)+(TpvPtrUInt(Next mod SlotsPerBlock)*TpvPtrUInt(fSlotSize))))^,
           (SlotsPerBlock-(Next mod SlotsPerBlock))*fSlotSize,
           #0);
 end;
 fCountSlots:=Next;
 fCountFreeSlots:=0;
 fCountPendingSlots:=0;
end;

{ TpvScene3DPlanetVolumeData }

// A volume for a planet whose grid has aColumnResolution columns along each axis and aCountLevels levels from
// aBottomRadius to aTopRadius, split along the height map tiles of a tile map of aTileMapResolution tiles per axis
constructor TpvScene3DPlanetVolumeData.Create(const aColumnResolution,aCountLevels,aTileMapResolution:TpvInt32;
                                              const aBottomRadius,aTopRadius:TpvDouble);
begin
 inherited Create;

 // The grid, which has to split into whole pages per tile and fit into the page keys
 if (aColumnResolution<PageSize) or ((aColumnResolution and PageMask)<>0) or
    (aTileMapResolution<1) or (((aColumnResolution shr PageShift) mod aTileMapResolution)<>0) or
    (aCountLevels<2) or (aTopRadius<=aBottomRadius) then begin
  raise EpvScene3DPlanetVolume.Create('Planet volume grid does not fit the pages and tiles');
 end;
 fColumnResolution:=aColumnResolution;
 fCountLevels:=aCountLevels;
 fTileMapResolution:=aTileMapResolution;
 fBottomRadius:=aBottomRadius;
 fTopRadius:=aTopRadius;
 fLevelHeight:=(aTopRadius-aBottomRadius)/(aCountLevels-1);
 fBand:=BandCells*fLevelHeight;
 fLoadedStreamVersion:=0;
 fBottomMicrometers:=Round(aBottomRadius*1000000.0);
 fSpanMicrometers:=Round(aTopRadius*1000000.0)-fBottomMicrometers;
 fBandMicrometers:=TpvVolumeArithmetic.DivRound(BandCells*fSpanMicrometers,aCountLevels-1);
 fBandSample:=EncodeSample(fBand);
 fPagesPerAxis:=aColumnResolution shr PageShift;
 fPagesPerTileAxis:=fPagesPerAxis div aTileMapResolution;
 fPageLayers:=(aCountLevels+PageMask) shr PageShift;
 fEntriesPerTile:=fPagesPerTileAxis*fPagesPerTileAxis*fPageLayers;
 if (fPagesPerAxis>(KeyMask+1)) or (fPageLayers>256) then begin
  raise EpvScene3DPlanetVolume.Create('Planet volume grid too large for the page keys');
 end;

 // The tables, none yet, and the pools
 fTileTables:=nil;
 SetLength(fTileTables,aTileMapResolution*aTileMapResolution);
 FillChar(fTileTables[0],length(fTileTables)*SizeOf(PTileTable),#0);
 fPagePool:=TPool.Create(SizeOf(TPage),DefaultMaximumPages);
 fColorPagePool:=TPool.Create(SizeOf(TColorPage),DefaultMaximumPages);
 fCountPages:=0;
 fDirtyKeys:=nil;
 fCountDirtyKeys:=0;
 fDirtyTiles:=nil;
 fCountDirtyTiles:=0;
 fGPUInitializations:=nil;
 fCountGPUInitializations:=0;
 fGPUInitializationSlotCounts:=nil;
 fJournals:=nil;
 fCountJournals:=0;
 fClearCount:=0;
 fSyncKeys:=nil;
 fCountSyncKeys:=0;
 fSyncAll:=false;
 fOnColumnHeight:=nil;
 fOnColumnMaterial:=nil;

end;

// Frees the tables, the pages and the journals
destructor TpvScene3DPlanetVolumeData.Destroy;
begin
 Clear;
 FreeAndNil(fPagePool);
 FreeAndNil(fColorPagePool);
 fTileTables:=nil;
 inherited Destroy;
end;

// The column a column coordinate outside of the grid stands for: the octahedral map folds over its edges, the same
// rule as WrapOctahedralTexelCoordinatesEx of the planet
class procedure TpvScene3DPlanetVolumeData.WrapColumn(const aColumnX,aColumnY,aResolution:TpvInt32;
                                                      out aWrappedX,aWrappedY:TpvInt32);
var FoldX,FoldY:TpvInt32;
begin
 aWrappedX:=((aColumnX mod aResolution)+aResolution) mod aResolution;
 aWrappedY:=((aColumnY mod aResolution)+aResolution) mod aResolution;
 FoldX:=Abs(aColumnX div aResolution)+(Ord(aColumnX<0) and 1);
 FoldY:=Abs(aColumnY div aResolution)+(Ord(aColumnY<0) and 1);
 if ((FoldX xor FoldY) and 1)<>0 then begin
  aWrappedX:=((aResolution-(aWrappedX+1))+aResolution) mod aResolution;
  aWrappedY:=((aResolution-(aWrappedY+1))+aResolution) mod aResolution;
 end;
end;

// The direction of the unsigned octahedral equal-area coordinates (u, v) in [0, 1], the double precision twin of
// OctEqualAreaUnsignedDecode of the planet, around the z axis
class function TpvScene3DPlanetVolumeData.OctEqualAreaUnsignedDecode(const aU,aV:TpvDouble):TpvVector3D;
const PIover4=Double(0.78539816339744830962);
var SignedU,SignedV,AbsU,AbsV,d,r,f,Phi,PhiSin,PhiCos:TpvDouble;
begin
 SignedU:=(aU*2.0)-1.0;
 SignedV:=(aV*2.0)-1.0;
 AbsU:=abs(SignedU);
 AbsV:=abs(SignedV);
 d:=1.0-(AbsU+AbsV);
 r:=1.0-abs(d);
 if r=0.0 then begin
  Phi:=0.0;
 end else begin
  Phi:=(((AbsV-AbsU)/Max(Double(1e-17),r))+1.0)*PIover4;
 end;
 SinCos(Phi,PhiSin,PhiCos);
 f:=r*sqrt(2.0-sqr(r));
 result:=TpvVector3D.Create(abs(PhiCos*f)*(((ord(SignedU>=0.0) and 1) shl 1)-1),
                            abs(PhiSin*f)*(((ord(SignedV>=0.0) and 1) shl 1)-1),
                            (1.0-sqr(r))*(((ord(d>=0.0) and 1) shl 1)-1)).Normalize;
end;

// The unsigned octahedral equal-area coordinates (u, v) in [0, 1] of a direction, the double precision twin of
// OctEqualAreaUnsignedEncode of the planet, around the z axis
class procedure TpvScene3DPlanetVolumeData.OctEqualAreaUnsignedEncode(const aDirection:TpvVector3D;out aU,aV:TpvDouble);
const OneOverHalfPi=Double(0.63661977236758134308);
var Direction:TpvVector3D;
    u,v,t:TpvDouble;
begin
 Direction:=aDirection.Normalize;
 u:=sqrt(Max(0.0,1.0-abs(Direction.z)));
 v:=u*ArcTan2(abs(Direction.y),Max(Double(1e-17),abs(Direction.x)))*OneOverHalfPi;
 u:=u-v;
 if Direction.z<0.0 then begin
  t:=u;
  u:=1.0-v;
  v:=1.0-t;
 end;
 if Direction.x<0.0 then begin
  u:=-u;
 end;
 if Direction.y<0.0 then begin
  v:=-v;
 end;
 aU:=(u*0.5)+0.5;
 aV:=(v*0.5)+0.5;
end;

// The column of this grid nearest to a direction
procedure TpvScene3DPlanetVolumeData.NearestColumn(const aDirection:TpvVector3D;out aColumnX,aColumnY:TpvInt32);
var u,v:TpvDouble;
begin
 OctEqualAreaUnsignedEncode(aDirection,u,v);
 WrapColumn(Round(u*fColumnResolution),Round(v*fColumnResolution),fColumnResolution,aColumnX,aColumnY);
end;

// Match the precise operations of volumeHeightMapColumnHeight. On the x87 a single expression
// retains the product in extended precision, which can move the ground across a grid level.
class function TpvScene3DPlanetVolumeData.HeightMapRadius(const aBottom,aTop,aTexel:TpvFloat):TpvFloat;
var Span,Offset:TpvFloat;
begin
 Span:=aTop-aBottom;
 Offset:=Span*aTexel;
 result:=aBottom+Offset;
end;

// The direction of a column of a grid of aResolution columns per axis, as the planet places the vertex of that height
// map texel: at the column divided by the resolution, but half a column back along the last row and column, where the
// octahedral map would otherwise crowd them (correctedOctPlanetUnsignedDecode of the shaders)
class function TpvScene3DPlanetVolumeData.ColumnDirectionAt(const aColumnX,aColumnY,aResolution:TpvInt32):TpvVector3D;
var u,v:TpvDouble;
begin
 u:=aColumnX;
 v:=aColumnY;
 if aColumnX=(aResolution-1) then begin
  u:=u-0.5;
  if aColumnY=(aResolution-1) then begin
   v:=v-0.5;
  end;
 end else if aColumnY=(aResolution-1) then begin
  v:=v-0.5;
 end;
 result:=OctEqualAreaUnsignedDecode(u/aResolution,v/aResolution);
end;

// A distance in meters as a stored sample, clamped to the range a sample holds
class function TpvScene3DPlanetVolumeData.EncodeSample(const aMeters:TpvDouble):TpvInt16;
var Value:TpvInt64;
begin
 Value:=Round(aMeters*SampleScale);
 if Value<SampleMinimum then begin
  Value:=SampleMinimum;
 end else if Value>SampleMaximum then begin
  Value:=SampleMaximum;
 end;
 result:=Value;
end;

// A stored sample in meters
class function TpvScene3DPlanetVolumeData.DecodeSample(const aValue:TpvInt16):TpvDouble;
begin
 result:=aValue*(1.0/SampleScale);
end;

// The larger of both, rounded off where they are less than aK apart
class function TpvScene3DPlanetVolumeData.SmoothMaximum(const aA,aB,aK:TpvDouble):TpvDouble;
var h:TpvDouble;
begin
 h:=aK-abs(aA-aB);
 if aA>aB then begin
  result:=aA;
 end else begin
  result:=aB;
 end;
 if h>0.0 then begin
  result:=result+((h*h)/(aK*4.0));
 end;
end;

// A unit normal in 16 bits: octahedral, 8 bits per coordinate; the zero vector as the center
class function TpvScene3DPlanetVolumeData.EncodeNormal(const aNormal:TpvVector3D):TpvUInt16;
var Sum,u,v,t:TpvDouble;
begin
 Sum:=abs(aNormal.x)+abs(aNormal.y)+abs(aNormal.z);
 if Sum<Double(1e-12) then begin
  result:=TpvUInt16($8080);
  exit;
 end;
 u:=aNormal.x/Sum;
 v:=aNormal.y/Sum;
 if aNormal.z<0.0 then begin
  t:=u;
  if t>=0.0 then begin
   u:=1.0-abs(v);
  end else begin
   u:=abs(v)-1.0;
  end;
  if v>=0.0 then begin
   v:=1.0-abs(t);
  end else begin
   v:=abs(t)-1.0;
  end;
 end;
 result:=TpvUInt16(Min(Max(Round(((u*0.5)+0.5)*255.0),0),255)) or
         (TpvUInt16(Min(Max(Round(((v*0.5)+0.5)*255.0),0),255)) shl 8);
end;

// The unit normal of a value of EncodeNormal
class function TpvScene3DPlanetVolumeData.DecodeNormal(const aValue:TpvUInt16):TpvVector3D;
var u,v,t:TpvDouble;
begin
 u:=(((aValue and $ff)/255.0)*2.0)-1.0;
 v:=(((aValue shr 8)/255.0)*2.0)-1.0;
 result:=TpvVector3D.Create(u,v,1.0-(abs(u)+abs(v)));
 if result.z<0.0 then begin
  t:=result.x;
  if t>=0.0 then begin
   result.x:=1.0-abs(result.y);
  end else begin
   result.x:=abs(result.y)-1.0;
  end;
  if result.y>=0.0 then begin
   result.y:=1.0-abs(t);
  end else begin
   result.y:=abs(t)-1.0;
  end;
 end;
 result:=result.Normalize;
end;

// The index of a sample within its page
class function TpvScene3DPlanetVolumeData.SampleIndex(const aLocalX,aLocalY,aLocalZ:TpvInt32):TpvInt32;
begin
 result:=(((aLocalZ shl PageShift)+aLocalY) shl PageShift)+aLocalX;
end;

// The key of a page, its coordinates packed into 32 bits
function TpvScene3DPlanetVolumeData.PageKey(const aPageX,aPageY,aPageZ:TpvInt32):TpvUInt32;
begin
 result:=TpvUInt32(aPageX) or (TpvUInt32(aPageY) shl KeyShiftY) or (TpvUInt32(aPageZ) shl KeyShiftZ);
end;

// The coordinates of a page key
procedure TpvScene3DPlanetVolumeData.KeyToPage(const aKey:TpvUInt32;out aPageX,aPageY,aPageZ:TpvInt32);
begin
 aPageX:=aKey and KeyMask;
 aPageY:=(aKey shr KeyShiftY) and KeyMask;
 aPageZ:=aKey shr KeyShiftZ;
end;

// The radius of a level
function TpvScene3DPlanetVolumeData.LevelRadius(const aLevel:TpvInt32):TpvDouble;
begin
 result:=fBottomRadius+(aLevel*fLevelHeight);
end;

// The ground height of a column as the planet gives it, or the middle between both radii without anybody to ask
function TpvScene3DPlanetVolumeData.ColumnHeight(const aColumnX,aColumnY:TpvInt32):TpvDouble;
begin
 if assigned(fOnColumnHeight) then begin
  result:=fOnColumnHeight(aColumnX,aColumnY,fColumnResolution);
 end else begin
  result:=(fBottomRadius+fTopRadius)*0.5;
 end;
end;

// The material of the height map at a column as the planet gives it, or the first layer alone without anybody to ask
procedure TpvScene3DPlanetVolumeData.ColumnMaterial(const aColumnX,aColumnY:TpvInt32;out aMaterial:TMaterial);
begin
 if assigned(fOnColumnMaterial) then begin
  fOnColumnMaterial(aColumnX,aColumnY,fColumnResolution,aMaterial);
 end else begin
  FillChar(aMaterial,SizeOf(TMaterial),#0);
  aMaterial[0]:=255;
 end;
end;

// The direction of a column of this grid, see ColumnDirectionAt
function TpvScene3DPlanetVolumeData.ColumnDirection(const aColumnX,aColumnY:TpvInt32):TpvVector3D;
var ColumnX,ColumnY:TpvInt32;
begin
 WrapColumn(aColumnX,aColumnY,fColumnResolution,ColumnX,ColumnY);
 result:=ColumnDirectionAt(ColumnX,ColumnY,fColumnResolution);
end;

// The planet-local position of a sample; levels outside of the grid continue its spacing
function TpvScene3DPlanetVolumeData.SamplePosition(const aColumnX,aColumnY,aLevel:TpvInt32):TpvVector3D;
begin
 result:=ColumnDirection(aColumnX,aColumnY)*LevelRadius(aLevel);
end;

procedure TpvScene3DPlanetVolumeData.SamplePositionMicrometers(const aColumnX,aColumnY,aLevel:TpvInt32;out aX,aY,aZ:TpvInt64);
var ColumnX,ColumnY:TpvInt32;
    DirectionX,DirectionY,DirectionZ,Radius:TpvInt64;
begin
 WrapColumn(aColumnX,aColumnY,fColumnResolution,ColumnX,ColumnY);
 TpvVolumeArithmetic.ColumnDirectionQ30(ColumnX,ColumnY,fColumnResolution,DirectionX,DirectionY,DirectionZ);
 Radius:=TpvVolumeArithmetic.LevelRadiusMicrometers(aLevel,fBottomMicrometers,fSpanMicrometers,fCountLevels-1);
 aX:=TpvVolumeArithmetic.ScaleQ30(DirectionX,Radius);
 aY:=TpvVolumeArithmetic.ScaleQ30(DirectionY,Radius);
 aZ:=TpvVolumeArithmetic.ScaleQ30(DirectionZ,Radius);
end;

// The page in a slot of the page pool
function TpvScene3DPlanetVolumeData.GetSlotPage(const aSlot:TpvUInt32):PPage;
begin
 result:=fPagePool.GetSlot(aSlot);
end;

// The color page in a slot of the color page pool
function TpvScene3DPlanetVolumeData.GetSlotColorPage(const aSlot:TpvUInt32):PColorPage;
begin
 result:=fColorPagePool.GetSlot(aSlot);
end;

// The table of a tile by its index, nil where the tile has no volume
function TpvScene3DPlanetVolumeData.GetTileTableByIndex(const aTileIndex:TpvSizeInt):PTileTable;
begin
 result:=fTileTables[aTileIndex];
end;

// The table of the tile a page lies in, created on request (and noted for the GPU), nil otherwise where the tile has
// no volume
function TpvScene3DPlanetVolumeData.GetTileTable(const aPageX,aPageY:TpvInt32;const aCreate:Boolean):PTileTable;
var TileIndex:TpvSizeInt;
begin
 TileIndex:=((aPageY div fPagesPerTileAxis)*fTileMapResolution)+(aPageX div fPagesPerTileAxis);
 result:=fTileTables[TileIndex];
 if (not assigned(result)) and aCreate then begin
  // Everything that can fail before the table is put in
  if length(fDirtyTiles)<=fCountDirtyTiles then begin
   SetLength(fDirtyTiles,(fCountDirtyTiles*2)+16);
  end;
  if fTransactionActive then begin
   NoteTable(TileIndex);
  end;
  GetMem(result,SizeOf(TTileTable));
  try
   FillChar(result^,SizeOf(TTileTable),#0);
   System.Initialize(result^);
   SetLength(result^.Entries,fEntriesPerTile);
   SetLength(result^.Columns,fPagesPerTileAxis*fPagesPerTileAxis);
  except
   System.Finalize(result^);
   FreeMem(result);
   raise;
  end;
  FillChar(result^.Entries[0],fEntriesPerTile*SizeOf(TpvUInt32),#0);
  result^.CountPages:=0;
  fTileTables[TileIndex]:=result;
  fDirtyTiles[fCountDirtyTiles]:=TileIndex;
  inc(fCountDirtyTiles);
 end;
end;

// The entry of a page in the table of its tile, nil outside of the grid and where the tile has no table and none is
// to be created
function TpvScene3DPlanetVolumeData.GetEntryPointer(const aPageX,aPageY,aPageZ:TpvInt32;
                                                    const aCreate:Boolean):PpvUInt32;
var Table:PTileTable;
    LocalX,LocalY:TpvInt32;
begin
 if (aPageX<0) or (aPageY<0) or (aPageZ<0) or
    (aPageX>=fPagesPerAxis) or (aPageY>=fPagesPerAxis) or (aPageZ>=fPageLayers) then begin
  result:=nil;
  exit;
 end;
 Table:=GetTileTable(aPageX,aPageY,aCreate);
 if assigned(Table) then begin
  LocalX:=aPageX mod fPagesPerTileAxis;
  LocalY:=aPageY mod fPagesPerTileAxis;
  result:=@Table^.Entries[(((aPageZ*fPagesPerTileAxis)+LocalY)*fPagesPerTileAxis)+LocalX];
 end else begin
  result:=nil;
 end;
end;

// Notes a page as changed for the GPU, once; with its data where the CPU changed that
procedure TpvScene3DPlanetVolumeData.MarkDirty(const aEntry:PpvUInt32;const aKey:TpvUInt32;const aWithData:Boolean);
begin
 // The room in the list first and the entry noted for an open transaction, so that a failure changes nothing
 if length(fDirtyKeys)<=fCountDirtyKeys then begin
  SetLength(fDirtyKeys,(fCountDirtyKeys*2)+16);
 end;
 if fTransactionActive then begin
  NoteEntry(aKey,aEntry^);
 end;
 NoteSyncKey(aKey);
 if aWithData then begin
  aEntry^:=aEntry^ or EntryFlagDataDirty;
 end;
 if (aEntry^ and EntryFlagDirty)=0 then begin
  aEntry^:=aEntry^ or EntryFlagDirty;
  fDirtyKeys[fCountDirtyKeys]:=aKey;
  inc(fCountDirtyKeys);
 end;
end;

// The fields an entry without page stands for: untouched (nothing written), all air (carved by the band) or all
// earth (filled by the band)
procedure TpvScene3DPlanetVolumeData.UniformSample(const aEntry:TpvUInt32;out aSample:TSample);
begin
 case aEntry of
  EntryAir:begin
   aSample.Carve:=fBandSample;
   aSample.Fill:=SampleNever;
  end;
  EntryEarth:begin
   aSample.Carve:=SampleNever;
   aSample.Fill:=fBandSample;
  end;
  else begin
   aSample.Carve:=SampleNever;
   aSample.Fill:=SampleNever;
  end;
 end;
 aSample.Delta:=0;
end;

function TpvScene3DPlanetVolumeData.ColumnBlock(const aPageX,aPageY:TpvInt32):PColumnBlock;
var Table:PTileTable;
begin
 Table:=GetTileTable(aPageX,aPageY,false);
 if assigned(Table) then begin
  result:=@Table^.Columns[((aPageY mod fPagesPerTileAxis)*fPagesPerTileAxis)+(aPageX mod fPagesPerTileAxis)];
 end else begin
  result:=nil;
 end;
end;

// Keep the lowest page handy for composition even at levels which have no page of their own.
procedure TpvScene3DPlanetVolumeData.RegisterPage(const aPageX,aPageY,aPageZ:TpvInt32;const aPage:PPage);
var Block:PColumnBlock;
begin
 Block:=ColumnBlock(aPageX,aPageY);
 if (not assigned(Block^.First)) or (aPageZ<Block^.Layer) then begin
  Block^.First:=aPage;
  Block^.Layer:=aPageZ;
 end;
 if not fTransactionActive then begin
  Block^.Detached:=nil;
 end;
end;

// Rebuild the pointer after a release. This also works without allocating during rollback.
procedure TpvScene3DPlanetVolumeData.ReindexColumn(const aPageX,aPageY:TpvInt32);
var Block:PColumnBlock;
    PageZ:TpvInt32;
begin
 Block:=ColumnBlock(aPageX,aPageY);
 for PageZ:=0 to fPageLayers-1 do begin
  Block^.First:=FindPage(aPageX,aPageY,PageZ);
  if assigned(Block^.First) then begin
   Block^.Layer:=PageZ;
   break;
  end;
 end;
end;

class function TpvScene3DPlanetVolumeData.ColumnValid(const aPage:PPage;const aIndex:TpvInt32):Boolean;
begin
 result:=assigned(aPage) and ((aPage^.Reserved[aIndex shr 5] and (TpvUInt32(1) shl (aIndex and 31)))<>0);
end;

class function TpvScene3DPlanetVolumeData.PageMaskBits(const aPage:PPage):TpvUInt64;
begin
 result:=TpvUInt64(aPage^.Reserved[0]) or (TpvUInt64(aPage^.Reserved[1]) shl 32);
end;

class procedure TpvScene3DPlanetVolumeData.SetPageMaskBits(const aPage:PPage;const aMask:TpvUInt64);
begin
 aPage^.Reserved[0]:=TpvUInt32(aMask and $ffffffff);
 aPage^.Reserved[1]:=TpvUInt32(aMask shr 32);
end;

function TpvScene3DPlanetVolumeData.PageCoverage(const aPage:PPage;const aPageZ:TpvInt32):TpvUInt64;
var Index:TpvInt32;
begin
 result:=0;
 for Index:=0 to (Min(PageSize,fCountLevels-(aPageZ shl PageShift))*PageColumns)-1 do begin
  if (aPage^.Carve[Index]<>SampleNever) or (aPage^.Fill[Index]<>SampleNever) or (aPage^.Delta[Index]<>0) then begin
   result:=result or (TpvUInt64(1) shl (Index and (PageColumns-1)));
  end;
 end;
end;

function TpvScene3DPlanetVolumeData.ColumnCoverage(const aPageX,aPageY:TpvInt32):TpvUInt64;
var PageZ:TpvInt32;
    Entry:TpvUInt32;
begin
 result:=0;
 for PageZ:=0 to fPageLayers-1 do begin
  Entry:=GetEntry(aPageX,aPageY,PageZ) and EntryPageMask;
  if Entry>=EntryFirstPage then begin
   result:=result or PageCoverage(GetSlotPage(Entry-EntryFirstPage),PageZ);
  end else if Entry<>EntryUntouched then begin
   result:=High(TpvUInt64);
  end;
  if result=High(TpvUInt64) then begin
   break;
  end;
 end;
end;

// A legacy block may have different values in different layers. The first stored layer
// supplies the common base, the others keep their own values for as long as needed.
procedure TpvScene3DPlanetVolumeData.InitializeBases(const aStored:Boolean);
var TileIndex,Index,PageX,PageY,PageZ:TpvInt32;
    Table:PTileTable;
    Page:PPage;
    Mask:TpvUInt64;
begin
 fNeedsColumnBases:=false;
 for TileIndex:=0 to length(fTileTables)-1 do begin
  Table:=fTileTables[TileIndex];
  if assigned(Table) then begin
   for Index:=0 to length(Table^.Columns)-1 do begin
    if assigned(Table^.Columns[Index].First) then begin
     PageX:=((TileIndex mod fTileMapResolution)*fPagesPerTileAxis)+(Index mod fPagesPerTileAxis);
     PageY:=((TileIndex div fTileMapResolution)*fPagesPerTileAxis)+(Index div fPagesPerTileAxis);
     Mask:=ColumnCoverage(PageX,PageY);
     for PageZ:=Table^.Columns[Index].Layer to fPageLayers-1 do begin
      Page:=FindPage(PageX,PageY,PageZ);
      if assigned(Page) then begin
       if aStored and (PageMaskBits(Page)<>Mask) then begin
        raise EpvScene3DPlanetVolume.Create('Planet volume ground mask does not match the stored samples');
       end;
       SetPageMaskBits(Page,Mask);
      end;
     end;
    end else if length(Table^.Columns[Index].Detached)=0 then begin
     for PageZ:=0 to fPageLayers-1 do begin
      if (Table^.Entries[(PageZ*length(Table^.Columns))+Index] and EntryPageMask)<>EntryUntouched then begin
       if aStored then begin
        raise EpvScene3DPlanetVolume.Create('Missing uniform planet volume ground block');
       end;
       fNeedsColumnBases:=true;
       break;
      end;
     end;
    end;
   end;
  end;
 end;
end;

// Propagate a change to all layers together. Ordinary changes touch only columns
// which acquire or lose their base, leaving every other legacy value alone.
procedure TpvScene3DPlanetVolumeData.SetBasis(const aPageX,aPageY:TpvInt32;const aBasis:TColumnBasis;const aReplace:Boolean);
var Block:PColumnBlock;
    Page:PPage;
    Index,PageZ:TpvInt32;
    Slot:TpvSizeInt;
    Changed:TpvUInt64;
begin
 Block:=ColumnBlock(aPageX,aPageY);
 if not assigned(Block) then begin
  exit;
 end;
 // The ground of every page of the block may change with it
 NoteSyncKey(PageKey(aPageX,aPageY,0));
 if not assigned(Block^.First) then begin
  // There is no stored page to note in an untouched uniform block. Retain the
  // original array separately in case a later normal calculation fails.
  if fTransactionActive and ((length(Block^.Detached)>0) or (aBasis.Valid<>0)) then begin
   Slot:=length(fTransactionDetached);
   SetLength(fTransactionDetached,Slot+1);
   fTransactionDetached[Slot].Block:=Block;
   fTransactionDetached[Slot].Bases:=Block^.Detached;
   Block^.Detached:=nil;
  end;
  if aBasis.Valid<>0 then begin
   SetLength(Block^.Detached,1);
   Block^.Detached[0]:=aBasis;
  end else begin
   Block^.Detached:=nil;
  end;
  exit;
 end;
 Changed:=PageMaskBits(Block^.First) xor aBasis.Valid;
 if aReplace or (Changed<>0) then begin
  for PageZ:=Block^.Layer to fPageLayers-1 do begin
   Page:=FindPage(aPageX,aPageY,PageZ);
   if assigned(Page) then begin
    if fTransactionActive then begin
     NotePage(aPageX,aPageY,PageZ);
    end;
    MarkDirty(GetEntryPointer(aPageX,aPageY,PageZ,false),PageKey(aPageX,aPageY,PageZ),true);
    SetPageMaskBits(Page,aBasis.Valid);
    if aReplace then begin
     Page^.Heights:=aBasis.Heights;
     Page^.Materials:=aBasis.Materials;
    end else begin
     for Index:=0 to PageColumns-1 do begin
      if (Changed and (TpvUInt64(1) shl Index))<>0 then begin
       Page^.Heights[Index]:=aBasis.Heights[Index];
       Page^.Materials[Index]:=aBasis.Materials[Index];
      end;
     end;
    end;
   end;
  end;
 end;
end;

// Reduce the final fields of one event. Intermediate writes of the same event
// may remove the last sample at one depth before writing at another.
function TpvScene3DPlanetVolumeData.RefreshBasis(const aPageX,aPageY:TpvInt32):Boolean;
var Block:PColumnBlock;
    Basis:TColumnBasis;
    Old,Changed:TpvUInt64;
    Index,ColumnX,ColumnY:TpvInt32;
begin
 Block:=ColumnBlock(aPageX,aPageY);
 if assigned(Block^.First) then begin
  Old:=PageMaskBits(Block^.First);
 end else if length(Block^.Detached)>0 then begin
  Old:=Block^.Detached[0].Valid;
  Basis:=Block^.Detached[0];
 end else begin
  Old:=0;
 end;
 Basis.Valid:=ColumnCoverage(aPageX,aPageY);
 Changed:=Old xor Basis.Valid;
 result:=(Old and Changed)<>0;
 if Changed<>0 then begin
  Basis.Key:=PageKey(aPageX,aPageY,0);
  for Index:=0 to PageColumns-1 do begin
   if (Changed and (TpvUInt64(1) shl Index))<>0 then begin
    ColumnX:=(aPageX shl PageShift)+(Index and PageMask);
    ColumnY:=(aPageY shl PageShift)+(Index shr PageShift);
    Basis.Heights[Index]:=ColumnHeight(ColumnX,ColumnY);
    ColumnMaterial(ColumnX,ColumnY,Basis.Materials[Index]);
   end;
  end;
  SetBasis(aPageX,aPageY,Basis,false);
 end;
end;

// Only a transition of this layer to untouched can retire a legacy exception.
// The page was written through TrySetSample, which has already noted and marked it.
procedure TpvScene3DPlanetVolumeData.CheckException(const aPageX,aPageY,aPageZ,aColumn:TpvInt32);
var Block:PColumnBlock;
    Page:PPage;
    Index:TpvInt32;
begin
 Block:=ColumnBlock(aPageX,aPageY);
 Page:=FindPage(aPageX,aPageY,aPageZ);
 for Index:=0 to Min(PageSize,fCountLevels-(aPageZ shl PageShift))-1 do begin
  if (Page^.Carve[(Index*PageColumns)+aColumn]<>SampleNever) or
     (Page^.Fill[(Index*PageColumns)+aColumn]<>SampleNever) or
     (Page^.Delta[(Index*PageColumns)+aColumn]<>0) then begin
   exit;
  end;
 end;
 Page^.Heights[aColumn]:=Block^.First^.Heights[aColumn];
 Page^.Materials[aColumn]:=Block^.First^.Materials[aColumn];
end;

// For a changed base a distant stored neighbor may read this column even at a
// level where the column itself has no page. Gather its whole horizontal ring.
// The pages are noted serially (changed for the GPU, in the transaction), their normals then computed side by side on
// the workers (each page writes its own normals only, as in ConvertFrom): a restore of many columns has hundreds of
// pages, whose fitted normals one after another took longer than a frame may stand still.
procedure TpvScene3DPlanetVolumeData.RefreshColumnNormals(const aKeys:TPageKeys;const aCount:TpvSizeInt;
                                                          const aAround:TPageKeys;const aCountAround:TpvSizeInt);
var Blocks,Sorted,Pages:TPageKeys;
    Index,Count,Left,Right,Middle,CountPages:TpvSizeInt;
    Key:TpvUInt32;
    PageX,PageY,PageZ,x,y,ColumnX,ColumnY:TpvInt32;
    PasMPInstance:TPasMP;
 procedure NotePageForNormals(const aPageX,aPageY,aPageZ:TpvInt32);
 begin
  // As UpdatePageNormals, but the normals themselves are computed afterwards, all pages together
  if not assigned(FindPage(aPageX,aPageY,aPageZ)) then begin
   exit;
  end;
  if fTransactionActive then begin
   NotePage(aPageX,aPageY,aPageZ);
  end;
  MarkDirty(GetEntryPointer(aPageX,aPageY,aPageZ,false),PageKey(aPageX,aPageY,aPageZ),true);
  if length(Pages)<=CountPages then begin
   SetLength(Pages,(CountPages*2)+64);
  end;
  Pages[CountPages]:=PageKey(aPageX,aPageY,aPageZ);
  inc(CountPages);
 end;
begin
 if (aCount<=0) and (aCountAround<=0) then begin
  exit;
 end;
 if fCountPendingBases>0 then begin
  FinishBases;
 end;
 Pages:=nil;
 CountPages:=0;
 Blocks:=nil;
 SetLength(Blocks,aCount*9);
 Count:=0;
 for Index:=0 to aCount-1 do begin
  KeyToPage(aKeys[Index],PageX,PageY,PageZ);
  for y:=-1 to 1 do begin
   for x:=-1 to 1 do begin
    WrapColumn((PageX+x) shl PageShift,(PageY+y) shl PageShift,fColumnResolution,ColumnX,ColumnY);
    Blocks[Count]:=PageKey(ColumnX shr PageShift,ColumnY shr PageShift,0);
    inc(Count);
   end;
  end;
 end;
 Count:=SortUniqueKeys(Blocks,Count,Sorted);
 for Index:=0 to Count-1 do begin
  KeyToPage(Sorted[Index],PageX,PageY,PageZ);
  for PageZ:=0 to fPageLayers-1 do begin
// UpdatePageNormals(PageX,PageY,PageZ);
   NotePageForNormals(PageX,PageY,PageZ);
  end;
 end;
 // The ordinary sample neighborhood is already unique. Skip its pages
 // wherever a whole column of pages has just had its normals renewed.
 for Index:=0 to aCountAround-1 do begin
  Key:=aAround[Index] and ((TpvUInt32(1) shl KeyShiftZ)-1);
  Left:=0;
  Right:=Count;
  while Left<Right do begin
   Middle:=Left+((Right-Left) shr 1);
   if Sorted[Middle]<Key then begin
    Left:=Middle+1;
   end else begin
    Right:=Middle;
   end;
  end;
  if (Left=Count) or (Sorted[Left]<>Key) then begin
   KeyToPage(aAround[Index],PageX,PageY,PageZ);
// UpdatePageNormals(PageX,PageY,PageZ);
   NotePageForNormals(PageX,PageY,PageZ);
  end;
 end;
 // The normals of all pages noted, side by side (none of them twice: the column blocks are unique, the neighborhood
 // is unique and skips the columns of pages renewed whole)
 if CountPages>0 then begin
  PasMPInstance:=TPasMP.GetGlobalInstance;
  PasMPInstance.Invoke(PasMPInstance.ParallelFor(pointer(Pages),0,CountPages-1,ComputePageNormalsParallelForJob,4));
 end;
 Pages:=nil;
end;

procedure TpvScene3DPlanetVolumeData.ResolvePendingBases(out aChanged:TPageKeys;out aCount:TpvSizeInt);
var Index,PageX,PageY,PageZ:TpvInt32;
begin
 for Index:=0 to fCountPendingExceptions-1 do begin
  KeyToPage(fPendingExceptions[Index].Key,PageX,PageY,PageZ);
  CheckException(PageX,PageY,PageZ,fPendingExceptions[Index].Value);
 end;
 fCountPendingExceptions:=0;
 aChanged:=nil;
 aCount:=0;
 for Index:=0 to fCountPendingBases-1 do begin
  KeyToPage(fPendingBases[Index],PageX,PageY,PageZ);
  if RefreshBasis(PageX,PageY) then begin
   if aCount=0 then begin
    SetLength(aChanged,fCountPendingBases);
   end;
   aChanged[aCount]:=fPendingBases[Index];
   inc(aCount);
  end;
  ColumnBlock(PageX,PageY)^.Pending:=false;
 end;
 fCountPendingBases:=0;
end;

procedure TpvScene3DPlanetVolumeData.FinishBases;
var Changed:TPageKeys;
    Count:TpvSizeInt;
begin
 ResolvePendingBases(Changed,Count);
 RefreshColumnNormals(Changed,Count);
end;

procedure TpvScene3DPlanetVolumeData.DropPendingBases;
var Index,PageX,PageY,PageZ:TpvInt32;
begin
 fCountPendingExceptions:=0;
 for Index:=0 to fCountPendingBases-1 do begin
  KeyToPage(fPendingBases[Index],PageX,PageY,PageZ);
  ColumnBlock(PageX,PageY)^.Pending:=false;
 end;
 fCountPendingBases:=0;
end;

// One snapshot per distinct horizontal block, including those with no valid column.
procedure TpvScene3DPlanetVolumeData.CaptureColumnBases(const aKeys:TPageKeys;const aCount:TpvSizeInt;out aBases:TColumnBases);
var Keys,Sorted:TPageKeys;
    Count,Index:TpvSizeInt;
    PageX,PageY,PageZ:TpvInt32;
    Block:PColumnBlock;
    Basis:PColumnBasis;
begin
 Keys:=nil;
 SetLength(Keys,aCount);
 for Index:=0 to aCount-1 do begin
  Keys[Index]:=aKeys[Index] and ((TpvUInt32(1) shl KeyShiftZ)-1);
 end;
 Count:=SortUniqueKeys(Keys,aCount,Sorted);
 aBases:=nil;
 SetLength(aBases,Count);
 for Index:=0 to Count-1 do begin
  Basis:=@aBases[Index];
  Basis^.Key:=Sorted[Index];
  KeyToPage(Basis^.Key,PageX,PageY,PageZ);
  if (PageX>=fPagesPerAxis) or (PageY>=fPagesPerAxis) then begin
   raise EpvScene3DPlanetVolume.Create('Planet volume ground block outside the grid');
  end;
  Block:=ColumnBlock(PageX,PageY);
  if assigned(Block) then begin
   if assigned(Block^.First) then begin
    Basis^.Valid:=PageMaskBits(Block^.First);
    Basis^.Heights:=Block^.First^.Heights;
    Basis^.Materials:=Block^.First^.Materials;
   end else if length(Block^.Detached)>0 then begin
    Basis^:=Block^.Detached[0];
   end;
  end;
 end;
end;

procedure TpvScene3DPlanetVolumeData.CaptureColumnExceptions(const aBases:TColumnBases;out aExceptions:TColumnBases);
var Count,Index:TpvSizeInt;
    PageX,PageY,PageZ,Column:TpvInt32;
    Page:PPage;
    Basis:PColumnBasis;
    Mask,Bit:TpvUInt64;
begin
 aExceptions:=nil;
 Count:=0;
 for Index:=0 to length(aBases)-1 do begin
  Basis:=@aBases[Index];
  if Basis^.Valid=0 then begin
   continue;
  end;
  KeyToPage(Basis^.Key,PageX,PageY,PageZ);
  for PageZ:=0 to fPageLayers-1 do begin
   Page:=FindPage(PageX,PageY,PageZ);
   if assigned(Page) then begin
    Mask:=0;
    for Column:=0 to PageColumns-1 do begin
     Bit:=TpvUInt64(1) shl Column;
     if ((Basis^.Valid and Bit)<>0) and
        ((Page^.Heights[Column]<>Basis^.Heights[Column]) or
         not CompareMem(@Page^.Materials[Column],@Basis^.Materials[Column],SizeOf(TMaterial))) then begin
      Mask:=Mask or Bit;
     end;
    end;
    if Mask<>0 then begin
     if length(aExceptions)<=Count then begin
      SetLength(aExceptions,(Count*2)+4);
     end;
     aExceptions[Count].Key:=PageKey(PageX,PageY,PageZ);
     aExceptions[Count].Valid:=Mask;
     aExceptions[Count].Heights:=Page^.Heights;
     aExceptions[Count].Materials:=Page^.Materials;
     inc(Count);
    end;
   end;
  end;
 end;
 SetLength(aExceptions,Count);
end;

// Losing the last edited sample can free a layer that carried just a base or
// an exception. Neither layer is necessarily among the samples restored by undo.
// Reuse a lower layer wherever possible, otherwise put the common base in layer zero.
procedure TpvScene3DPlanetVolumeData.IncludeExceptionPages(const aExceptions:TColumnBases;var aKeys:TPageKeys;var aCount:TpvSizeInt);
var First:array of TpvUInt16;
    Index,Slot:TpvSizeInt;
    PageX,PageY,PageZ:TpvInt32;
    Block:PColumnBlock;
begin
 if length(aExceptions)=0 then begin
  exit;
 end;
 First:=nil;
 SetLength(First,fPagesPerAxis*fPagesPerAxis);
 SetLength(aKeys,aCount+(length(aExceptions)*2));
 for Index:=0 to length(aExceptions)-1 do begin
  aKeys[aCount+Index]:=aExceptions[Index].Key;
 end;
 // Lowest planned layer plus one per block, zero where no page is planned.
 for Index:=0 to (aCount+length(aExceptions))-1 do begin
  KeyToPage(aKeys[Index],PageX,PageY,PageZ);
  if (PageX>=fPagesPerAxis) or (PageY>=fPagesPerAxis) or (PageZ>=fPageLayers) or
     ((Index>=aCount) and (PageZ=0)) then begin
   raise EpvScene3DPlanetVolume.Create('Invalid planet volume ground exception');
  end;
  Slot:=(PageY*fPagesPerAxis)+PageX;
  if (First[Slot]=0) or (PageZ<First[Slot]) then begin
   First[Slot]:=PageZ+1;
  end;
 end;
 inc(aCount,length(aExceptions));
 for Index:=0 to length(aExceptions)-1 do begin
  KeyToPage(aExceptions[Index].Key,PageX,PageY,PageZ);
  Slot:=(PageY*fPagesPerAxis)+PageX;
  if First[Slot]=(PageZ+1) then begin
   Block:=ColumnBlock(PageX,PageY);
   if (not assigned(Block)) or (not assigned(Block^.First)) or (Block^.Layer>=PageZ) then begin
    aKeys[aCount]:=PageKey(PageX,PageY,0);
    inc(aCount);
    First[Slot]:=1;
   end;
  end;
 end;
end;

// Restore the common values first, then the exceptions. No normal may see a partial restore.
procedure TpvScene3DPlanetVolumeData.RestoreColumnBases(const aBases,aExceptions:TColumnBases);
var Keys,Changed:TPageKeys;
    Count,CountChanged:TpvSizeInt;
begin
 Keys:=nil;
 Count:=0;
 IncludeExceptionPages(aExceptions,Keys,Count);
 if (Count>0) and not ReservePages(Keys,Count,false) then begin
  raise EpvScene3DPlanetVolume.Create('Planet volume ground exception beyond the page limit');
 end;
 ResolvePendingBases(Changed,CountChanged);
 ApplyColumnBases(aBases,aExceptions,Changed,CountChanged);
 RefreshColumnNormals(Changed,CountChanged);
end;

procedure TpvScene3DPlanetVolumeData.ApplyColumnBases(const aBases,aExceptions:TColumnBases;
                                                      var aChanged:TPageKeys;var aCount:TpvSizeInt);
var Index:TpvSizeInt;
    PageX,PageY,PageZ,Column:TpvInt32;
    Page:PPage;
    Basis:PColumnBasis;
begin
 SetLength(aChanged,aCount+length(aBases));
 for Index:=0 to length(aBases)-1 do begin
  Basis:=@aBases[Index];
  KeyToPage(Basis^.Key,PageX,PageY,PageZ);
  if (PageX>=fPagesPerAxis) or (PageY>=fPagesPerAxis) or (PageZ<>0) then begin
   raise EpvScene3DPlanetVolume.Create('Invalid planet volume ground block');
  end;
  SetBasis(PageX,PageY,Basis^,true);
  aChanged[aCount]:=Basis^.Key;
  inc(aCount);
 end;
 for Index:=0 to length(aExceptions)-1 do begin
  Basis:=@aExceptions[Index];
  KeyToPage(Basis^.Key,PageX,PageY,PageZ);
  Page:=FindPage(PageX,PageY,PageZ);
  if not assigned(Page) then begin
   raise EpvScene3DPlanetVolume.Create('Missing planet volume page for a ground exception');
  end;
  if fTransactionActive then begin
   NotePage(PageX,PageY,PageZ);
  end;
  for Column:=0 to PageColumns-1 do begin
   if (Basis^.Valid and (TpvUInt64(1) shl Column))<>0 then begin
    Page^.Heights[Column]:=Basis^.Heights[Column];
    Page^.Materials[Column]:=Basis^.Materials[Column];
   end;
  end;
 end;
 //RefreshColumnNormals(Keys,length(Keys));
end;

// The stored page whose ground heights and materials a new page of the same column of pages takes, so that a column
// has one height and one material as long as it has anything stored (the lowest such page, by a fixed rule, where old
// pages of a column differ); nil where the column of pages has no stored page, or only pages whose data the GPU has
// still to make (those of the batch being prepared, whose copies here hold the height map of this side only)
function TpvScene3DPlanetVolumeData.ColumnSourcePage(const aPageX,aPageY:TpvInt32;out aSlot:TpvUInt32):PPage;
var PageZ{,Index}:TpvInt32;
    Entry:PpvUInt32;
    Slot:TpvUInt32;
    Pending:Boolean;
begin
 result:=nil;
 aSlot:=$ffffffff;
 for PageZ:=0 to fPageLayers-1 do begin
  Entry:=GetEntryPointer(aPageX,aPageY,PageZ,false);
  if assigned(Entry) and ((Entry^ and EntryPageMask)>=EntryFirstPage) then begin
   Slot:=(Entry^ and EntryPageMask)-EntryFirstPage;
{  Pending:=false;
   for Index:=0 to fCountGPUInitializations-1 do begin
    if fGPUInitializations[Index].Slot=Slot then begin
     Pending:=true;
     break;
    end;
   end;}
   Pending:=(Slot<TpvUInt32(length(fGPUInitializationSlotCounts))) and (fGPUInitializationSlotCounts[Slot]<>0);
   if not Pending then begin
    aSlot:=Slot;
    result:=GetSlotPage(Slot);
    exit;
   end;
  end;
 end;
end;

// Neither a legacy exception nor the lowest stored base followed by such an
// exception can be dropped, even if its three sample fields are uniform.
function TpvScene3DPlanetVolumeData.BaseWouldChange(const aPageX,aPageY,aPageZ:TpvInt32):Boolean;
var Block:PColumnBlock;
    Other:PPage;
    PageZ,Index:TpvInt32;
begin
 result:=false;
 Block:=ColumnBlock(aPageX,aPageY);
 Other:=FindPage(aPageX,aPageY,aPageZ);
 if not assigned(Other) then begin
  exit;
 end;
 if Block^.First=Other then begin
  Other:=nil;
  for PageZ:=aPageZ+1 to fPageLayers-1 do begin
   Other:=FindPage(aPageX,aPageY,PageZ);
   if assigned(Other) then begin
    break;
   end;
  end;
 end;
 if assigned(Other) then begin
  for Index:=0 to PageColumns-1 do begin
   if ColumnValid(Block^.First,Index) and
      ((Block^.First^.Heights[Index]<>Other^.Heights[Index]) or
       not CompareMem(@Block^.First^.Materials[Index],@Other^.Materials[Index],SizeOf(TMaterial))) then begin
    result:=true;
    break;
   end;
  end;
 end;
end;

// Whether a page of a column of pages has to stay stored as its ground heights and materials would else be lost: it
// is the last stored page of the column of pages, and anything of the column would stay apart from untouched after it
// became an entry of aKind (a page made there later takes them from a stored page, see ColumnSourcePage)
function TpvScene3DPlanetVolumeData.ColumnKeepsPage(const aPageX,aPageY,aPageZ:TpvInt32;const aKind:TpvUInt32):Boolean;
var PageZ:TpvInt32;
    Entry:PpvUInt32;
    Kind:TpvUInt32;
begin
 if BaseWouldChange(aPageX,aPageY,aPageZ) then begin
  result:=true;
  exit;
 end;
 if aKind<>EntryUntouched then begin
  result:=true;
 end else begin
  result:=false;
 end;
 for PageZ:=0 to fPageLayers-1 do begin
  if PageZ<>aPageZ then begin
   Entry:=GetEntryPointer(aPageX,aPageY,PageZ,false);
   if assigned(Entry) then begin
    Kind:=Entry^ and EntryPageMask;
    if Kind>=EntryFirstPage then begin
     // Another stored page holds them
     result:=false;
     exit;
    end else if Kind<>EntryUntouched then begin
     result:=true;
    end;
   end;
  end;
 end;
end;

// A fresh page as the entry it replaces stood for, with the ground heights and the materials of its columns from a
// stored page of the same column of pages where there is one (ColumnSourcePage), else as they are now, the normals of
// the ground and no color page
procedure TpvScene3DPlanetVolumeData.InitializePage(const aPage:PPage;const aPageX,aPageY,aPageZ:TpvInt32;
                                                    const aEntry:TpvUInt32);
var Index,ColumnX,ColumnY,Level:TpvInt32;
    Source:PPage;
    SourceSlot:TpvUInt32;
    Block:PColumnBlock;
    Sample:TSample;
    Normal:TpvUInt16;
begin
 // The complete saved page follows the entry. Do not query either map while loading it.
 if fLoadingPages then begin
  FillChar(aPage^,SizeOf(TPage),#0);
  exit;
 end;

 // The fields as the entry stood for them
 UniformSample(aEntry and EntryPageMask,Sample);
 for Index:=0 to PageSamples-1 do begin
  aPage^.Carve[Index]:=Sample.Carve;
  aPage^.Fill[Index]:=Sample.Fill;
  aPage^.Delta[Index]:=Sample.Delta;
 end;

 // The ground heights and the materials of the columns
 Block:=ColumnBlock(aPageX,aPageY);
 Source:=ColumnSourcePage(aPageX,aPageY,SourceSlot);
 if assigned(Source) then begin
  aPage^.Heights:=Source^.Heights;
  aPage^.Materials:=Source^.Materials;
  SetPageMaskBits(aPage,PageMaskBits(Source));
 end else if length(Block^.Detached)>0 then begin
  aPage^.Heights:=Block^.Detached[0].Heights;
  aPage^.Materials:=Block^.Detached[0].Materials;
  SetPageMaskBits(aPage,Block^.Detached[0].Valid);
 end else begin
  if (aEntry and EntryPageMask)<>EntryUntouched then begin
   SetPageMaskBits(aPage,High(TpvUInt64));
  end else begin
   SetPageMaskBits(aPage,0);
  end;
  for Index:=0 to PageColumns-1 do begin
   ColumnX:=(aPageX shl PageShift)+(Index and PageMask);
   ColumnY:=(aPageY shl PageShift)+(Index shr PageShift);
   aPage^.Heights[Index]:=ColumnHeight(ColumnX,ColumnY);
   ColumnMaterial(ColumnX,ColumnY,aPage^.Materials[Index]);
  end;
 end;

 // The normals: up along each column, where the field of an untouched or uniform page points to the air; one per
 // column, the same for all levels of it (the samples of a level follow each other column by column, see PageColumns)
{for Index:=0 to PageSamples-1 do begin
  ColumnX:=(aPageX shl PageShift)+(Index and PageMask);
  ColumnY:=(aPageY shl PageShift)+((Index shr PageShift) and PageMask);
  Normal:=EncodeNormal(ColumnDirection(ColumnX,ColumnY));
  aPage^.Normals[Index]:=Normal;
 end;}
 for Index:=0 to PageColumns-1 do begin
  ColumnX:=(aPageX shl PageShift)+(Index and PageMask);
  ColumnY:=(aPageY shl PageShift)+((Index shr PageShift) and PageMask);
  Normal:=EncodeNormal(ColumnDirection(ColumnX,ColumnY));
  Level:=Index;
  while Level<PageSamples do begin
   aPage^.Normals[Level]:=Normal;
   inc(Level,PageColumns);
  end;
 end;

 aPage^.ColorPage:=ColorPageNone;
 //aPage^.Reserved[0]:=0;
 //aPage^.Reserved[1]:=0;
 aPage^.Reserved[2]:=0;

end;

// Gives a page and its color page back to their pools
procedure TpvScene3DPlanetVolumeData.ReleasePage(const aPage:PPage;const aSlot:TpvUInt32);
begin
 if aPage^.ColorPage<>ColorPageNone then begin
  fColorPagePool.Release(aPage^.ColorPage-1);
  aPage^.ColorPage:=ColorPageNone;
 end;
 fPagePool.Release(aSlot);
end;

// The entry of a page; untouched where its tile has no table or the page lies outside of the grid
function TpvScene3DPlanetVolumeData.GetEntry(const aPageX,aPageY,aPageZ:TpvInt32):TpvUInt32;
var Entry:PpvUInt32;
begin
 Entry:=GetEntryPointer(aPageX,aPageY,aPageZ,false);
 if assigned(Entry) then begin
  result:=Entry^ and not EntryFlagsMask;
 end else begin
  result:=EntryUntouched;
 end;
end;

// The stored page at these coordinates, nil where there is none
function TpvScene3DPlanetVolumeData.FindPage(const aPageX,aPageY,aPageZ:TpvInt32):PPage;
var Entry:TpvUInt32;
begin
 Entry:=GetEntry(aPageX,aPageY,aPageZ) and EntryPageMask;
 if Entry>=EntryFirstPage then begin
  result:=GetSlotPage(Entry-EntryFirstPage);
 end else begin
  result:=nil;
 end;
end;

// The color page of a page, nil where it has none
function TpvScene3DPlanetVolumeData.FindColorPage(const aPage:PPage):PColorPage;
begin
 if assigned(aPage) and (aPage^.ColorPage<>ColorPageNone) then begin
  result:=GetSlotColorPage(aPage^.ColorPage-1);
 end else begin
  result:=nil;
 end;
end;

// The stored page at these coordinates, created from what the place was where there is none yet; nil outside of the
// volume and where the pool is at its limit. A new page is always noted for the GPU; an existing one only with
// aMarkExisting, which a change on the CPU wants, but not the copy of a page the GPU changed itself.
function TpvScene3DPlanetVolumeData.AcquirePage(const aPageX,aPageY,aPageZ:TpvInt32;const aMarkExisting:Boolean):PPage;
var Entry:PpvUInt32;
    Slot:TpvUInt32;
    Table:PTileTable;
begin

 // Nothing outside of the grid
 if (aPageX<0) or (aPageY<0) or (aPageZ<0) or
    (aPageX>=fPagesPerAxis) or (aPageY>=fPagesPerAxis) or (aPageZ>=fPageLayers) then begin
  result:=nil;
  exit;
 end;

 // A page stored already
 Entry:=GetEntryPointer(aPageX,aPageY,aPageZ,false);
 if assigned(Entry) and ((Entry^ and EntryPageMask)>=EntryFirstPage) then begin
  result:=GetSlotPage((Entry^ and EntryPageMask)-EntryFirstPage);
  if aMarkExisting then begin
   MarkDirty(Entry,PageKey(aPageX,aPageY,aPageZ),true);
  end;
  exit;
 end;

 // A new page from what the entry stood for, with the table of the tile created where it has none yet; the room in the
 // lists first, and the slot given back where making the page raises (no memory, the height or material callback),
 // with the entry as it was
 ReserveMaking(1,false);
 if not fPagePool.Allocate(Slot) then begin
  result:=nil;
  exit;
 end;
 try
  Entry:=GetEntryPointer(aPageX,aPageY,aPageZ,true);
  result:=GetSlotPage(Slot);
  InitializePage(result,aPageX,aPageY,aPageZ,Entry^);
 except
  fPagePool.Release(Slot);
  raise;
 end;
 if fTransactionActive then begin
  NoteEntry(PageKey(aPageX,aPageY,aPageZ),Entry^);
  NoteMade(PageKey(aPageX,aPageY,aPageZ),Slot);
 end;
 Entry^:=(Entry^ and EntryFlagsMask) or (Slot+EntryFirstPage);
 Table:=GetTileTable(aPageX,aPageY,false);
 inc(Table^.CountPages);
 inc(fCountPages);
 RegisterPage(aPageX,aPageY,aPageZ,result);
 MarkDirty(Entry,PageKey(aPageX,aPageY,aPageZ),true);

end;

// The color page of the page at these coordinates, created with the material of each column where it has none yet
// (and the page with it); nil where either cannot be had
function TpvScene3DPlanetVolumeData.AcquireColorPage(const aPageX,aPageY,aPageZ:TpvInt32):PColorPage;
var Page:PPage;
    Slot:TpvUInt32;
    Index:TpvInt32;
    Materials:TMaterials;
begin
 Page:=AcquirePage(aPageX,aPageY,aPageZ,true);
 if not assigned(Page) then begin
  result:=nil;
  exit;
 end;
 if Page^.ColorPage<>ColorPageNone then begin
  result:=GetSlotColorPage(Page^.ColorPage-1);
  exit;
 end;
 // A page may be older than the first write of any one of its columns.
 Materials:=Page^.Materials;
 if not fLoadingPages then begin
  for Index:=0 to PageColumns-1 do begin
   if not ColumnValid(Page,Index) then begin
    ColumnMaterial((aPageX shl PageShift)+(Index and PageMask),(aPageY shl PageShift)+(Index shr PageShift),Materials[Index]);
   end;
  end;
 end;
 if not fColorPagePool.Allocate(Slot) then begin
  result:=nil;
  exit;
 end;
 result:=GetSlotColorPage(Slot);
 for Index:=0 to PageSamples-1 do begin
  //result^.Weights[Index]:=Page^.Materials[Index and (PageColumns-1)];
  result^.Weights[Index]:=Materials[Index and (PageColumns-1)];
  result^.Grass[Index]:=0;
 end;
 Page^.ColorPage:=Slot+1;
end;

// Sets a page to untouched, all air or all earth, freeing its stored page where it has one
procedure TpvScene3DPlanetVolumeData.SetUniform(const aPageX,aPageY,aPageZ:TpvInt32;const aEntry:TpvUInt32);
var Block:PColumnBlock;
    Page:PPage;
    Basis:TColumnBasis;
    Sample:TSample;
    Index:TpvInt32;
begin
 if fTransactionActive then begin
  raise EpvScene3DPlanetVolume.Create('Planet volume page given up within a transaction');
 end;
 if not assigned(GetEntryPointer(aPageX,aPageY,aPageZ,aEntry<>EntryUntouched)) then begin
  exit;
 end;
 Block:=ColumnBlock(aPageX,aPageY);
 Page:=FindPage(aPageX,aPageY,aPageZ);
 if assigned(Page) and BaseWouldChange(aPageX,aPageY,aPageZ) and
    ((Page=Block^.First) or (aEntry<>EntryUntouched)) then begin
  // An explicit change can leave a uniform field in a page whose base still has to stay.
  if Page^.ColorPage<>ColorPageNone then begin
   fColorPagePool.Release(Page^.ColorPage-1);
   Page^.ColorPage:=ColorPageNone;
  end;
  UniformSample(aEntry,Sample);
  for Index:=0 to PageSamples-1 do begin
   Page^.Carve[Index]:=Sample.Carve;
   Page^.Fill[Index]:=Sample.Fill;
   Page^.Delta[Index]:=Sample.Delta;
  end;
  MarkPageForGPU(PageKey(aPageX,aPageY,aPageZ));
 end else begin
  if assigned(Page) and (Page=Block^.First) then begin
   Basis.Key:=PageKey(aPageX,aPageY,0);
   Basis.Valid:=PageMaskBits(Page);
   Basis.Heights:=Page^.Heights;
   Basis.Materials:=Page^.Materials;
  end else begin
   Basis.Valid:=0;
  end;
  SetUniformEntry(aPageX,aPageY,aPageZ,aEntry);
  if (not assigned(Block^.First)) and (Basis.Valid<>0) then begin
   SetBasis(aPageX,aPageY,Basis,true);
  end;
 end;
 RefreshBasis(aPageX,aPageY);
end;

// A snapshot copies all layers of this block. Stored pages carry their own bases;
// a block of only uniform entries also needs the input captured by its source.
procedure TpvScene3DPlanetVolumeData.CopyUniformEntry(const aSource:TpvScene3DPlanetVolumeData;const aPageX,aPageY,aPageZ:TpvInt32);
var Entry:TpvUInt32;
    Origin,Target:PColumnBlock;
begin
 Entry:=aSource.GetEntry(aPageX,aPageY,aPageZ) and EntryPageMask;
 if ((Entry<>EntryAir) and (Entry<>EntryEarth)) or
    (GetEntry(aPageX,aPageY,aPageZ)<>EntryUntouched) then begin
  raise EpvScene3DPlanetVolume.Create('Invalid uniform planet volume snapshot entry');
 end;
 SetUniformEntry(aPageX,aPageY,aPageZ,Entry);
 Origin:=aSource.ColumnBlock(aPageX,aPageY);
 if (not assigned(Origin^.First)) and (length(Origin^.Detached)>0) then begin
  Target:=ColumnBlock(aPageX,aPageY);
  if length(Target^.Detached)=0 then begin
   Target^.Detached:=Copy(Origin^.Detached,0,1);
  end;
 end;
end;

// Only change the representation, preserving the logically independent ground columns.
procedure TpvScene3DPlanetVolumeData.SetUniformEntry(const aPageX,aPageY,aPageZ:TpvInt32;const aEntry:TpvUInt32);
var Entry:PpvUInt32;
    Table:PTileTable;
    Value:TpvUInt32;
begin
 // A page given up cannot be put back by a rollback
 if fTransactionActive then begin
  raise EpvScene3DPlanetVolume.Create('Planet volume page given up within a transaction');
 end;
 Entry:=GetEntryPointer(aPageX,aPageY,aPageZ,aEntry<>EntryUntouched);
 if not assigned(Entry) then begin
  exit;
 end;
 Value:=Entry^ and EntryPageMask;
 if Value>=EntryFirstPage then begin
  ReleasePage(GetSlotPage(Value-EntryFirstPage),Value-EntryFirstPage);
  Table:=GetTileTable(aPageX,aPageY,false);
  dec(Table^.CountPages);
  dec(fCountPages);
 end;
 if Value<>aEntry then begin
  Entry^:=(Entry^ and EntryFlagDirty) or aEntry;
  if Value>=EntryFirstPage then begin
   ReindexColumn(aPageX,aPageY);
  end;
  MarkDirty(Entry,PageKey(aPageX,aPageY,aPageZ),false);
 end;
end;

// Gives a page up where it says nothing a uniform entry would not: untouched, all air or all earth, no correction and
// no color page. True where it was given up.
function TpvScene3DPlanetVolumeData.CompactPage(const aPageX,aPageY,aPageZ:TpvInt32):Boolean;
var Page:PPage;
    Index:TpvInt32;
    Kind:TpvUInt32;
    Carve,Fill:TpvInt16;
begin
 result:=false;
 Page:=FindPage(aPageX,aPageY,aPageZ);
 if (not assigned(Page)) or (Page^.ColorPage<>ColorPageNone) then begin
  exit;
 end;

 // The kind the first sample stands for
 Carve:=Page^.Carve[0];
 Fill:=Page^.Fill[0];
 if (Carve=SampleNever) and (Fill=SampleNever) then begin
  Kind:=EntryUntouched;
 end else if (Carve=fBandSample) and (Fill=SampleNever) then begin
  Kind:=EntryAir;
 end else if (Carve=SampleNever) and (Fill=fBandSample) then begin
  Kind:=EntryEarth;
 end else begin
  exit;
 end;

 // Every other sample the same, and no correction anywhere
 for Index:=0 to PageSamples-1 do begin
  if (Page^.Carve[Index]<>Carve) or (Page^.Fill[Index]<>Fill) or (Page^.Delta[Index]<>0) then begin
   exit;
  end;
 end;

 // Never the last stored page of a column of pages that keeps anything else, as its ground heights and materials would
 // be lost (a page made there later takes them from a stored page)
 if ColumnKeepsPage(aPageX,aPageY,aPageZ,Kind) then begin
  exit;
 end;

 //SetUniform(aPageX,aPageY,aPageZ,Kind);
 SetUniformEntry(aPageX,aPageY,aPageZ,Kind);
 result:=true;
end;

// The three fields of a sample, as its page holds them or as an untouched or uniform page stands for them; levels
// below the grid count as the lowest level, levels above it as the highest
procedure TpvScene3DPlanetVolumeData.GetSample(const aColumnX,aColumnY,aLevel:TpvInt32;out aSample:TSample);
var ColumnX,ColumnY,Level,Index:TpvInt32;
    Page:PPage;
begin
 WrapColumn(aColumnX,aColumnY,fColumnResolution,ColumnX,ColumnY);
 Level:=Min(Max(aLevel,0),fCountLevels-1);
 Page:=FindPage(ColumnX shr PageShift,ColumnY shr PageShift,Level shr PageShift);
 if assigned(Page) then begin
  Index:=SampleIndex(ColumnX and PageMask,ColumnY and PageMask,Level and PageMask);
  aSample.Carve:=Page^.Carve[Index];
  aSample.Fill:=Page^.Fill[Index];
  aSample.Delta:=Page^.Delta[Index];
 end else begin
  UniformSample(GetEntry(ColumnX shr PageShift,ColumnY shr PageShift,Level shr PageShift) and EntryPageMask,aSample);
 end;
end;

// Writes the three fields of a sample, creating its page where needed; nothing outside of the levels
procedure TpvScene3DPlanetVolumeData.SetSample(const aColumnX,aColumnY,aLevel:TpvInt32;const aSample:TSample);
begin
 TrySetSample(aColumnX,aColumnY,aLevel,aSample);
end;

// Writes the three fields of a sample as SetSample does; false where it was not written (outside of the levels, or
// its page was missing and the pool is at its limit)
function TpvScene3DPlanetVolumeData.TrySetSample(const aColumnX,aColumnY,aLevel:TpvInt32;const aSample:TSample):Boolean;
var ColumnX,ColumnY,Index,LocalColumn:TpvInt32;
    Page:PPage;
    Block:PColumnBlock;
    Old,Active:Boolean;
begin
 result:=false;
 if (aLevel<0) or (aLevel>=fCountLevels) then begin
  exit;
 end;
 WrapColumn(aColumnX,aColumnY,fColumnResolution,ColumnX,ColumnY);
 // In an open transaction the stored page as it was first (a page made in it is not copied)
 if fTransactionActive then begin
  NotePage(ColumnX shr PageShift,ColumnY shr PageShift,aLevel shr PageShift);
 end;
 Page:=AcquirePage(ColumnX shr PageShift,ColumnY shr PageShift,aLevel shr PageShift);
 if assigned(Page) then begin
  Index:=SampleIndex(ColumnX and PageMask,ColumnY and PageMask,aLevel and PageMask);
  Old:=(Page^.Carve[Index]<>SampleNever) or (Page^.Fill[Index]<>SampleNever) or (Page^.Delta[Index]<>0);
  Active:=(aSample.Carve<>SampleNever) or (aSample.Fill<>SampleNever) or (aSample.Delta<>0);
  Page^.Carve[Index]:=aSample.Carve;
  Page^.Fill[Index]:=aSample.Fill;
  Page^.Delta[Index]:=aSample.Delta;
  LocalColumn:=Index and (PageColumns-1);
  if (Old<>Active) and ((not Active) or not ColumnValid(Page,LocalColumn)) then begin
   Block:=ColumnBlock(ColumnX shr PageShift,ColumnY shr PageShift);
   if (not Active) and (Page<>Block^.First) and
      ((Page^.Heights[LocalColumn]<>Block^.First^.Heights[LocalColumn]) or
       not CompareMem(@Page^.Materials[LocalColumn],@Block^.First^.Materials[LocalColumn],SizeOf(TMaterial))) then begin
    if fTransactionActive then begin
     if length(fPendingExceptions)<=fCountPendingExceptions then begin
      SetLength(fPendingExceptions,(fCountPendingExceptions*2)+8);
     end;
     fPendingExceptions[fCountPendingExceptions].Key:=PageKey(ColumnX shr PageShift,ColumnY shr PageShift,aLevel shr PageShift);
     fPendingExceptions[fCountPendingExceptions].Value:=LocalColumn;
     inc(fCountPendingExceptions);
    end else begin
     CheckException(ColumnX shr PageShift,ColumnY shr PageShift,aLevel shr PageShift,LocalColumn);
    end;
   end;
   if fTransactionActive then begin
    if not Block^.Pending then begin
     if length(fPendingBases)<=fCountPendingBases then begin
      SetLength(fPendingBases,(fCountPendingBases*2)+16);
     end;
     fPendingBases[fCountPendingBases]:=PageKey(ColumnX shr PageShift,ColumnY shr PageShift,0);
     inc(fCountPendingBases);
     Block^.Pending:=true;
    end;
   end else begin
    RefreshBasis(ColumnX shr PageShift,ColumnY shr PageShift);
   end;
  end;
  result:=true;
 end;
end;

// A layer can have its own legacy value. Missing layers use the common base.
// The input map is authoritative only where the whole column is unedited.
function TpvScene3DPlanetVolumeData.GetComposeHeight(const aColumnX,aColumnY,aLevel:TpvInt32):TpvDouble;
var ColumnX,ColumnY:TpvInt32;
begin
 if not GetStoredComposeHeight(aColumnX,aColumnY,aLevel,result) then begin
  WrapColumn(aColumnX,aColumnY,fColumnResolution,ColumnX,ColumnY);
  result:=ColumnHeight(ColumnX,ColumnY);
 end;
end;
(*
function TpvScene3DPlanetVolumeData.GetComposeHeight(const aColumnX,aColumnY,aLevel:TpvInt32):TpvDouble;
var ColumnX,ColumnY,Level,Index:TpvInt32;
    Page:PPage;
    Block:PColumnBlock;
begin
 WrapColumn(aColumnX,aColumnY,fColumnResolution,ColumnX,ColumnY);
 Level:=Min(Max(aLevel,0),fCountLevels-1);
 Index:=((ColumnY and PageMask) shl PageShift)+(ColumnX and PageMask);
 Page:=FindPage(ColumnX shr PageShift,ColumnY shr PageShift,Level shr PageShift);
 if not assigned(Page) then begin
  Block:=ColumnBlock(ColumnX shr PageShift,ColumnY shr PageShift);
  if assigned(Block) then begin
   Page:=Block^.First;
   if (not assigned(Page)) and (length(Block^.Detached)>0) then begin
    result:=Block^.Detached[0].Heights[Index];
    exit;
   end;
  end;
 end;
 //if assigned(Page) then begin
 if ColumnValid(Page,Index) then begin
  //result:=Page^.Heights[((ColumnY and PageMask) shl PageShift)+(ColumnX and PageMask)];
  result:=Page^.Heights[Index];
 end else begin
  result:=ColumnHeight(ColumnX,ColumnY);
 end;
end;
*)

// A layer can have its own legacy value. Missing layers use the common base (or the first detached base of the column).
// The input map is authoritative only where the whole column is unedited (false then).
function TpvScene3DPlanetVolumeData.GetStoredComposeHeight(const aColumnX,aColumnY,aLevel:TpvInt32;out aHeight:TpvDouble):Boolean;
var ColumnX,ColumnY,Level,Index:TpvInt32;
    Page:PPage;
    Block:PColumnBlock;
begin
 WrapColumn(aColumnX,aColumnY,fColumnResolution,ColumnX,ColumnY);
 Level:=Min(Max(aLevel,0),fCountLevels-1);
 Index:=((ColumnY and PageMask) shl PageShift)+(ColumnX and PageMask);
 Page:=FindPage(ColumnX shr PageShift,ColumnY shr PageShift,Level shr PageShift);
 if not assigned(Page) then begin
  Block:=ColumnBlock(ColumnX shr PageShift,ColumnY shr PageShift);
  if assigned(Block) then begin
   Page:=Block^.First;
   if (not assigned(Page)) and (length(Block^.Detached)>0) then begin
    aHeight:=Block^.Detached[0].Heights[Index];
    result:=true;
    exit;
   end;
  end;
 end;
 result:=ColumnValid(Page,Index);
 if result then begin
  aHeight:=Page^.Heights[Index];
 end else begin
  aHeight:=0.0;
 end;
end;

procedure TpvScene3DPlanetVolumeData.GetComposeMaterial(const aColumnX,aColumnY,aLevel:TpvInt32;out aMaterial:TMaterial);
var ColumnX,ColumnY,Level,Index:TpvInt32;
    Page:PPage;
    Block:PColumnBlock;
begin
 WrapColumn(aColumnX,aColumnY,fColumnResolution,ColumnX,ColumnY);
 Level:=Min(Max(aLevel,0),fCountLevels-1);
 Index:=((ColumnY and PageMask) shl PageShift)+(ColumnX and PageMask);
 Page:=FindPage(ColumnX shr PageShift,ColumnY shr PageShift,Level shr PageShift);
 if not assigned(Page) then begin
  Block:=ColumnBlock(ColumnX shr PageShift,ColumnY shr PageShift);
  if assigned(Block) then begin
   Page:=Block^.First;
   if (not assigned(Page)) and (length(Block^.Detached)>0) then begin
    aMaterial:=Block^.Detached[0].Materials[Index];
    exit;
   end;
  end;
 end;
 if ColumnValid(Page,Index) then begin
  aMaterial:=Page^.Materials[Index];
 end else begin
  ColumnMaterial(ColumnX,ColumnY,aMaterial);
 end;
end;

// The composed value at aRadius of a column with the ground at aHeight and the fields aSample, greater than zero in
// air, see the unit comment. The distance to the ground is clamped to GroundRange, so that whatever a correction has
// to add to the composition always fits into Delta.
function TpvScene3DPlanetVolumeData.ComposeValue(const aRadius,aHeight:TpvDouble;const aSample:TSample):TpvDouble;
begin
 result:=Min(Max(aRadius-aHeight,-GroundRange),GroundRange);
 if aSample.Carve<>SampleNever then begin
  result:=SmoothMaximum(result,DecodeSample(aSample.Carve),Blend);
 end;
 if aSample.Fill<>SampleNever then begin
  result:=-SmoothMaximum(-result,DecodeSample(aSample.Fill),Blend);
 end;
 result:=result+DecodeSample(aSample.Delta);
end;

// The composed value of a sample in meters, greater than zero in air. The lowest level and everything under it is
// always earth (-1), the highest level and everything over it always air (+1), and the value is never exactly zero
// (ties go to the air), so that every surface is closed and has one side.
function TpvScene3DPlanetVolumeData.GetValue(const aColumnX,aColumnY,aLevel:TpvInt32):TpvDouble;
var Sample:TSample;
begin
 if aLevel<=0 then begin
  result:=-1.0;
 end else if aLevel>=(fCountLevels-1) then begin
  result:=1.0;
 end else begin
  GetSample(aColumnX,aColumnY,aLevel,Sample);
  result:=ComposeValue(LevelRadius(aLevel),GetComposeHeight(aColumnX,aColumnY,aLevel),Sample);
  if abs(result)<MinimumValue then begin
   result:=MinimumValue;
  end;
 end;
end;

// The parts of the composed value of a sample (see TParts): the field between samples is composed from the parts mixed
// there, not mixed from the composed values, so that where two of them meet within a cell (the ground and a carve at
// the rim of a pit, a carve and a fill) their smooth maximum is that of the parts there and not a chord through it
procedure TpvScene3DPlanetVolumeData.GetParts(const aColumnX,aColumnY,aLevel:TpvInt32;out aParts:TParts);
var Sample:TSample;
begin
 if (aLevel<=0) or (aLevel>=(fCountLevels-1)) then begin
  FillChar(Sample,SizeOf(Sample),#0);
  PartsOfSample(Sample,aLevel,0.0,aParts);
 end else begin
  GetSample(aColumnX,aColumnY,aLevel,Sample);
  PartsOfSample(Sample,aLevel,GetComposeHeight(aColumnX,aColumnY,aLevel),aParts);
 end;
end;

// Sets the correction of a sample at aRadius with the ground at aHeight so that it composes aWanted as near as a stored
// correction holds it, and on the side of aWanted in any case: the stored correction is rounded, and where that puts
// the value (never exactly zero, see GetValue) on the other side of the surface, it is moved by its smallest steps
// until it is not (as far as a correction reaches)
procedure TpvScene3DPlanetVolumeData.CorrectSample(const aRadius,aHeight,aWanted:TpvDouble;var aSample:TSample);
const MaximumSteps=16;
var Base,Value:TpvDouble;
    Step:TpvInt32;
    Delta:TpvInt32;
 function ValueOf(const aDelta:TpvInt32):TpvDouble;
 begin
  aSample.Delta:=aDelta;
  result:=ComposeValue(aRadius,aHeight,aSample);
  if abs(result)<MinimumValue then begin
   result:=MinimumValue;
  end;
 end;
begin
 aSample.Delta:=0;
 Base:=ComposeValue(aRadius,aHeight,aSample);
 Delta:=EncodeSample(aWanted-Base);
 Value:=ValueOf(Delta);
 Step:=0;
 while ((Value<0.0)<>(aWanted<0.0)) and (Step<MaximumSteps) do begin
  if aWanted<0.0 then begin
   if Delta<=(Low(TpvInt16)+1) then begin
    break;
   end;
   dec(Delta);
  end else begin
   if Delta>=High(TpvInt16) then begin
    break;
   end;
   inc(Delta);
  end;
  Value:=ValueOf(Delta);
  inc(Step);
 end;
 aSample.Delta:=Delta;
end;

// The parts of a sample given at a level of this grid with the ground at aHeight (see GetParts), for samples not
// stored, as the states of a journal
procedure TpvScene3DPlanetVolumeData.PartsOfSample(const aSample:TSample;const aLevel:TpvInt32;const aHeight:TpvDouble;
                                                   out aParts:TParts);
var Sample:TSample;
    Clamped,AfterCarve:TpvDouble;
begin
 Sample:=aSample;
 aParts.Fixed:=(aLevel<=0) or (aLevel>=(fCountLevels-1));
 if aParts.Fixed then begin
  if aLevel<=0 then begin
   aParts.Value:=-1.0;
  end else begin
   aParts.Value:=1.0;
  end;
  aParts.Ground:=0.0;
  aParts.Carve:=-fBand;
  aParts.Fill:=-fBand;
  aParts.Delta:=0.0;
  exit;
 end;
 aParts.Ground:=LevelRadius(aLevel)-aHeight;
 // A field never written stands in as low as the band and at least the blend below what it would meet in the smooth
 // maximum at this sample, so that there it has no effect at all and the parts compose to the value of the sample
 // exactly (ComposeValue skips such a field); between samples it then reaches as far as at the edge of the band
 Clamped:=Min(Max(aParts.Ground,-GroundRange),GroundRange);
 if Sample.Carve<>SampleNever then begin
  aParts.Carve:=DecodeSample(Sample.Carve);
  AfterCarve:=SmoothMaximum(Clamped,aParts.Carve,Blend);
 end else begin
  aParts.Carve:=Min(-fBand,Clamped-Blend);
  AfterCarve:=Clamped;
 end;
 if Sample.Fill<>SampleNever then begin
  aParts.Fill:=DecodeSample(Sample.Fill);
 end else begin
  aParts.Fill:=Min(-fBand,(-AfterCarve)-Blend);
 end;
 aParts.Delta:=DecodeSample(Sample.Delta);
 // The value of the sample as GetValue gives it (never exactly zero)
 aParts.Value:=ComposeParts(aParts);
end;

// The composed value of parts, as ComposeValue composes a sample, and never exactly zero as GetValue gives it (ties go
// to the air), so that at a sample the field of the parts has the sign of the sample
function TpvScene3DPlanetVolumeData.ComposeParts(const aParts:TParts):TpvDouble;
begin
 result:=ComposeShiftedParts(aParts,0.0);
end;

// The composed value of parts shifted by aShift (ShiftParts): the same value as ComposeParts gives for the parts
// unshifted, since both smooth maxima and the sum move along with their arguments and the clamp of the ground moves
// along with its bounds. Shifted by the correction of a sample near them, all that is composed stays as small as the
// value itself where a large correction meets a large fill or carve (as flattening leaves them), so that in single
// precision the field between the samples stays as exact as the samples, and with it its differences
function TpvScene3DPlanetVolumeData.ComposeShiftedParts(const aParts:TParts;const aShift:TpvDouble):TpvDouble;
begin
 result:=Min(Max(aParts.Ground,aShift-GroundRange),aShift+GroundRange);
 result:=SmoothMaximum(result,aParts.Carve,Blend);
 result:=-SmoothMaximum(-result,aParts.Fill,Blend);
 result:=result+aParts.Delta;
 if abs(result)<MinimumValue then begin
  result:=MinimumValue;
 end;
end;

// Parts shifted by aShift for ComposeShiftedParts: the ground and the carve up by it, the fill and the correction down
// by it
class procedure TpvScene3DPlanetVolumeData.ShiftParts(const aParts:TParts;const aShift:TpvDouble;out aShifted:TParts);
begin
 aShifted.Ground:=aParts.Ground+aShift;
 aShifted.Carve:=aParts.Carve+aShift;
 aShifted.Fill:=aParts.Fill-aShift;
 aShifted.Delta:=aParts.Delta-aShift;
 aShifted.Fixed:=aParts.Fixed;
 aShifted.Value:=aParts.Value;
end;

// The composed field within a cell at its coordinates (aU, aV along the corners 0 to 1 and 0 to 2, aW up to the
// corners 4 to 7): the parts of its eight corners trilinear, then composed; where a corner is on the lowest or the
// highest level the values of the corners trilinear instead
function TpvScene3DPlanetVolumeData.MixParts(const aParts:TCellParts;const aU,aV,aW:TpvDouble):TpvDouble;
type TWeights=array[0..7] of TpvDouble;
var Weights:TWeights;
    Mixed,Shifted:TParts;
    Shift:TpvDouble;
    Corner:TpvInt32;
    AnyFixed:Boolean;
begin
 Weights[0]:=(1.0-aU)*(1.0-aV)*(1.0-aW);
 Weights[1]:=aU*(1.0-aV)*(1.0-aW);
 Weights[2]:=(1.0-aU)*aV*(1.0-aW);
 Weights[3]:=aU*aV*(1.0-aW);
 Weights[4]:=(1.0-aU)*(1.0-aV)*aW;
 Weights[5]:=aU*(1.0-aV)*aW;
 Weights[6]:=(1.0-aU)*aV*aW;
 Weights[7]:=aU*aV*aW;
 AnyFixed:=false;
 for Corner:=0 to 7 do begin
  if aParts[Corner].Fixed then begin
   AnyFixed:=true;
   break;
  end;
 end;
 if AnyFixed then begin
  result:=0.0;
  for Corner:=0 to 7 do begin
   result:=result+(aParts[Corner].Value*Weights[Corner]);
  end;
  exit;
 end;
 // Shifted by the correction of the first corner (see ComposeShiftedParts)
 Shift:=aParts[0].Delta;
 Mixed.Ground:=0.0;
 Mixed.Carve:=0.0;
 Mixed.Fill:=0.0;
 Mixed.Delta:=0.0;
 for Corner:=0 to 7 do begin
  ShiftParts(aParts[Corner],Shift,Shifted);
  Mixed.Ground:=Mixed.Ground+(Shifted.Ground*Weights[Corner]);
  Mixed.Carve:=Mixed.Carve+(Shifted.Carve*Weights[Corner]);
  Mixed.Fill:=Mixed.Fill+(Shifted.Fill*Weights[Corner]);
  Mixed.Delta:=Mixed.Delta+(Shifted.Delta*Weights[Corner]);
 end;
 Mixed.Fixed:=false;
 result:=ComposeShiftedParts(Mixed,Shift);
end;

// The composed field between two samples at aT from the first: their parts linear, then composed (the values linear
// where either is on the lowest or the highest level)
function TpvScene3DPlanetVolumeData.MixPartsAlong(const aFirst,aSecond:TParts;const aT:TpvDouble):TpvDouble;
var Mixed,First,Second:TParts;
    Shift:TpvDouble;
begin
 if aFirst.Fixed or aSecond.Fixed then begin
  result:=(aFirst.Value*(1.0-aT))+(aSecond.Value*aT);
  exit;
 end;
 // Shifted by the correction of the first (see ComposeShiftedParts)
 Shift:=aFirst.Delta;
 ShiftParts(aFirst,Shift,First);
 ShiftParts(aSecond,Shift,Second);
 Mixed.Ground:=(First.Ground*(1.0-aT))+(Second.Ground*aT);
 Mixed.Carve:=(First.Carve*(1.0-aT))+(Second.Carve*aT);
 Mixed.Fill:=(First.Fill*(1.0-aT))+(Second.Fill*aT);
 Mixed.Delta:=(First.Delta*(1.0-aT))+(Second.Delta*aT);
 Mixed.Fixed:=false;
 result:=ComposeShiftedParts(Mixed,Shift);
end;

// The derivatives of SmoothMaximum by its two arguments: within the blend linear from one to the other, outside it the
// one the maximum takes, which the clamp gives at once
class procedure TpvScene3DPlanetVolumeData.SmoothMaximumDerivatives(const aA,aB,aK:TpvDouble;out aDA,aDB:TpvDouble);
begin
 aDA:=Min(Max(0.5+((aA-aB)/(aK*2.0)),0.0),1.0);
 aDB:=1.0-aDA;
end;

// The derivatives of ComposeShiftedParts by the ground, the carve and the fill (by the correction it is always one);
// the rule that the value is never exactly zero does not count, it only decides ties
procedure TpvScene3DPlanetVolumeData.ComposeShiftedPartsDerivatives(const aParts:TParts;const aShift:TpvDouble;
                                                                    out aGround,aCarve,aFill:TpvDouble);
var Ground,Carved,ByGround,ByCarve,ByCarved,ByFill,GroundSlope:TpvDouble;
begin
 if (aParts.Ground>(aShift-GroundRange)) and (aParts.Ground<(aShift+GroundRange)) then begin
  GroundSlope:=1.0;
 end else begin
  GroundSlope:=0.0;
 end;
 Ground:=Min(Max(aParts.Ground,aShift-GroundRange),aShift+GroundRange);
 SmoothMaximumDerivatives(Ground,aParts.Carve,Blend,ByGround,ByCarve);
 Carved:=SmoothMaximum(Ground,aParts.Carve,Blend);
 SmoothMaximumDerivatives(-Carved,aParts.Fill,Blend,ByCarved,ByFill);
 aGround:=ByCarved*ByGround*GroundSlope;
 aCarve:=ByCarved*ByCarve;
 aFill:=-ByFill;
end;

// The gradient of MixParts by aU, aV and aW: through the composition by the chain rule, from the differences of the
// parts along the edges of the cell, never from differences of composed values, so that it stays as exact as the parts
// where large parts cancel each other in the value (as a large correction against a large fill)
function TpvScene3DPlanetVolumeData.MixPartsGradient(const aParts:TCellParts;const aU,aV,aW:TpvDouble):TpvVector3D;
type TEdgeCorners=array[0..2,0..3,0..1] of TpvInt32;
     TEdgeWeights=array[0..3] of TpvDouble;
     TAxisValues=array[0..2] of TpvDouble;
const EdgeCorners:TEdgeCorners=(((0,1),(2,3),(4,5),(6,7)),
                                ((0,2),(1,3),(4,6),(5,7)),
                                ((0,4),(1,5),(2,6),(3,7)));
var Weights:TEdgeWeights;
    Mixed,Shifted:TParts;
    Shift,ByGround,ByCarve,ByFill,Sum,Weight:TpvDouble;
    Corner,Axis,Edge,First,Second:TpvInt32;
    AnyFixed:Boolean;
    Gradient:TAxisValues;
begin
 AnyFixed:=false;
 for Corner:=0 to 7 do begin
  if aParts[Corner].Fixed then begin
   AnyFixed:=true;
   break;
  end;
 end;

 // The derivatives of the composition at the parts mixed there (unless the values are mixed instead)
 ByGround:=0.0;
 ByCarve:=0.0;
 ByFill:=0.0;
 if not AnyFixed then begin
  Shift:=aParts[0].Delta;
  Mixed.Ground:=0.0;
  Mixed.Carve:=0.0;
  Mixed.Fill:=0.0;
  Mixed.Delta:=0.0;
  for Corner:=0 to 7 do begin
   ShiftParts(aParts[Corner],Shift,Shifted);
   Weight:=(((Corner and 1)*aU)+((1-(Corner and 1))*(1.0-aU)))*
           ((((Corner shr 1) and 1)*aV)+((1-((Corner shr 1) and 1))*(1.0-aV)))*
           (((Corner shr 2)*aW)+((1-(Corner shr 2))*(1.0-aW)));
   Mixed.Ground:=Mixed.Ground+(Shifted.Ground*Weight);
   Mixed.Carve:=Mixed.Carve+(Shifted.Carve*Weight);
   Mixed.Fill:=Mixed.Fill+(Shifted.Fill*Weight);
   Mixed.Delta:=Mixed.Delta+(Shifted.Delta*Weight);
  end;
  Mixed.Fixed:=false;
  ComposeShiftedPartsDerivatives(Mixed,Shift,ByGround,ByCarve,ByFill);
 end;

 // Per axis the differences along its four edges, weighted by the other two coordinates
 for Axis:=0 to 2 do begin
  case Axis of
   0:begin
    Weights[0]:=(1.0-aV)*(1.0-aW);
    Weights[1]:=aV*(1.0-aW);
    Weights[2]:=(1.0-aV)*aW;
    Weights[3]:=aV*aW;
   end;
   1:begin
    Weights[0]:=(1.0-aU)*(1.0-aW);
    Weights[1]:=aU*(1.0-aW);
    Weights[2]:=(1.0-aU)*aW;
    Weights[3]:=aU*aW;
   end;
   else begin
    Weights[0]:=(1.0-aU)*(1.0-aV);
    Weights[1]:=aU*(1.0-aV);
    Weights[2]:=(1.0-aU)*aV;
    Weights[3]:=aU*aV;
   end;
  end;
  Sum:=0.0;
  for Edge:=0 to 3 do begin
   First:=EdgeCorners[Axis,Edge,0];
   Second:=EdgeCorners[Axis,Edge,1];
   if AnyFixed then begin
    Sum:=Sum+((aParts[Second].Value-aParts[First].Value)*Weights[Edge]);
   end else begin
    Sum:=Sum+((((aParts[Second].Ground-aParts[First].Ground)*ByGround)+
               ((aParts[Second].Carve-aParts[First].Carve)*ByCarve)+
               ((aParts[Second].Fill-aParts[First].Fill)*ByFill)+
               (aParts[Second].Delta-aParts[First].Delta))*Weights[Edge]);
   end;
  end;
  Gradient[Axis]:=Sum;
 end;
 result:=TpvVector3D.Create(Gradient[0],Gradient[1],Gradient[2]);
end;

// The planet-local gradient of the composed field at a sample, across neighbor pages and the folds of the octahedral
// map: the field around it fitted by least squares as the value at the sample plus the gradient and the second
// derivatives, over its neighbors within two columns and one level (GradientColumns, GradientLevels) at their true
// places, each weighted by the inverse fourth power of its distance. Where the grid is regular this is as exact as the
// central differences; where it is not (the last column half a column off, the neighbors over a fold mirrored, those
// at the middle of a folded edge and at the pole falling together) it stays exact up to the second order, as the
// neighbors on the far side of a fold lie within the two columns. Distances in units of the height of a level, so that
// the system is well conditioned also in single precision on the GPU (volumeGradient, planet_volume.glsl). The system
// of the normal equations is kept in blocks of three unknowns each: the gradient (G), the halved squares of the offset
// (S: xx, yy, zz) and its mixed products (M: xy, yz, zx); the second derivatives are eliminated block by block through
// the Schur complements, the mixed products first, then the squares, which leaves a system of three unknowns for the
// gradient, exactly as on the GPU. It points into the air; zero where the neighbors do not determine it (a block with a
// determinant under GradientDeterminantLimit).
function TpvScene3DPlanetVolumeData.GetGradient(const aColumnX,aColumnY,aLevel:TpvInt32):TpvVector3D;
begin
 result:=FitGradient(aColumnX,aColumnY,aLevel,nil);
end;

// With a cache all three coordinates are relative to the page. Only the sources
// of the positions and values change, the order of the fit stays the same.
function TpvScene3DPlanetVolumeData.FitGradient(const aColumnX,aColumnY,aLevel:TpvInt32;const aCache:PGradientCache):TpvVector3D;
type TTriple=array[0..2] of TpvDouble;
     TBlock=array[0..2,0..2] of TpvDouble; // [row,column]
 // aBlock plus aWeight times the outer product of aLeft and aRight
 procedure AddOuter(var aBlock:TBlock;const aLeft,aRight:TTriple;const aWeight:TpvDouble);
 var Row,Column:TpvInt32;
 begin
  for Row:=0 to 2 do begin
   for Column:=0 to 2 do begin
    aBlock[Row,Column]:=aBlock[Row,Column]+(aWeight*aLeft[Row]*aRight[Column]);
   end;
  end;
 end;
 // aLeft times aRight
 function Multiply(const aLeft,aRight:TBlock):TBlock;
 var Row,Column:TpvInt32;
 begin
  for Row:=0 to 2 do begin
   for Column:=0 to 2 do begin
    result[Row,Column]:=(aLeft[Row,0]*aRight[0,Column])+(aLeft[Row,1]*aRight[1,Column])+(aLeft[Row,2]*aRight[2,Column]);
   end;
  end;
 end;
 // aBlock minus aLeft times aRight transposed
 function SubtractTransposed(const aBlock,aLeft,aRight:TBlock):TBlock;
 var Row,Column:TpvInt32;
 begin
  for Row:=0 to 2 do begin
   for Column:=0 to 2 do begin
    result[Row,Column]:=aBlock[Row,Column]-((aLeft[Row,0]*aRight[Column,0])+(aLeft[Row,1]*aRight[Column,1])+(aLeft[Row,2]*aRight[Column,2]));
   end;
  end;
 end;
 // aVector minus aBlock times aOther
 function SubtractTransformed(const aVector:TTriple;const aBlock:TBlock;const aOther:TTriple):TTriple;
 var Row:TpvInt32;
 begin
  for Row:=0 to 2 do begin
   result[Row]:=aVector[Row]-((aBlock[Row,0]*aOther[0])+(aBlock[Row,1]*aOther[1])+(aBlock[Row,2]*aOther[2]));
  end;
 end;
 function Determinant(const aBlock:TBlock):TpvDouble;
 begin
  result:=(aBlock[0,0]*((aBlock[1,1]*aBlock[2,2])-(aBlock[1,2]*aBlock[2,1])))-
          (aBlock[0,1]*((aBlock[1,0]*aBlock[2,2])-(aBlock[1,2]*aBlock[2,0])))+
          (aBlock[0,2]*((aBlock[1,0]*aBlock[2,1])-(aBlock[1,1]*aBlock[2,0])));
 end;
 // The inverse by the adjugate, of a block with a determinant of aDeterminant
 function Inverse(const aBlock:TBlock;const aDeterminant:TpvDouble):TBlock;
 var Factor:TpvDouble;
 begin
  Factor:=1.0/aDeterminant;
  result[0,0]:=((aBlock[1,1]*aBlock[2,2])-(aBlock[1,2]*aBlock[2,1]))*Factor;
  result[0,1]:=((aBlock[0,2]*aBlock[2,1])-(aBlock[0,1]*aBlock[2,2]))*Factor;
  result[0,2]:=((aBlock[0,1]*aBlock[1,2])-(aBlock[0,2]*aBlock[1,1]))*Factor;
  result[1,0]:=((aBlock[1,2]*aBlock[2,0])-(aBlock[1,0]*aBlock[2,2]))*Factor;
  result[1,1]:=((aBlock[0,0]*aBlock[2,2])-(aBlock[0,2]*aBlock[2,0]))*Factor;
  result[1,2]:=((aBlock[0,2]*aBlock[1,0])-(aBlock[0,0]*aBlock[1,2]))*Factor;
  result[2,0]:=((aBlock[1,0]*aBlock[2,1])-(aBlock[1,1]*aBlock[2,0]))*Factor;
  result[2,1]:=((aBlock[0,1]*aBlock[2,0])-(aBlock[0,0]*aBlock[2,1]))*Factor;
  result[2,2]:=((aBlock[0,0]*aBlock[1,1])-(aBlock[0,1]*aBlock[1,0]))*Factor;
 end;
var GG,GS,GM,SS,SM,MM,ByMMG,ByMMS,ReducedGG,ReducedGS,ReducedSS,BySS,Complement:TBlock;
    G,S,M,ReducedG,ReducedS,Right,Offset,Squares,Products:TTriple;
    OffsetX,OffsetY,OffsetZ,Row:TpvInt32;
    Origin,Delta:TpvVector3D;
    Scale,Value,Difference,Weight,DeterminantValue:TpvDouble;
begin
 result:=TpvVector3D.Create(0.0,0.0,0.0);
 FillChar(GG,SizeOf(TBlock),#0);
 FillChar(GS,SizeOf(TBlock),#0);
 FillChar(GM,SizeOf(TBlock),#0);
 FillChar(SS,SizeOf(TBlock),#0);
 FillChar(SM,SizeOf(TBlock),#0);
 FillChar(MM,SizeOf(TBlock),#0);
 FillChar(G,SizeOf(TTriple),#0);
 FillChar(S,SizeOf(TTriple),#0);
 FillChar(M,SizeOf(TTriple),#0);
 Scale:=1.0/fLevelHeight;
 if assigned(aCache) then begin
  Origin:=aCache^[aLevel,aColumnY,aColumnX].Position;
  Value:=aCache^[aLevel,aColumnY,aColumnX].Value;
 end else begin
  Origin:=SamplePosition(aColumnX,aColumnY,aLevel);
  Value:=GetValue(aColumnX,aColumnY,aLevel);
 end;
 for OffsetZ:=-GradientLevels to GradientLevels do begin
  for OffsetY:=-GradientColumns to GradientColumns do begin
   for OffsetX:=-GradientColumns to GradientColumns do begin
    if (OffsetX=0) and (OffsetY=0) and (OffsetZ=0) then begin
     continue;
    end;
    if assigned(aCache) then begin
     Delta:=(aCache^[aLevel+OffsetZ,aColumnY+OffsetY,aColumnX+OffsetX].Position-Origin)*Scale;
    end else begin
     Delta:=(SamplePosition(aColumnX+OffsetX,aColumnY+OffsetY,aLevel+OffsetZ)-Origin)*Scale;
    end;
    Weight:=Delta.SquaredLength;
    if Weight<GradientSamePlace then begin
     // A neighbor at the place of the sample itself (an alias over a fold, the middle of a folded edge, the pole)
     // tells nothing
     continue;
    end;
    Weight:=1.0/sqr(Weight);
    if assigned(aCache) then begin
     Difference:=aCache^[aLevel+OffsetZ,aColumnY+OffsetY,aColumnX+OffsetX].Value-Value;
    end else begin
     Difference:=GetValue(aColumnX+OffsetX,aColumnY+OffsetY,aLevel+OffsetZ)-Value;
    end;
    Offset[0]:=Delta.x;
    Offset[1]:=Delta.y;
    Offset[2]:=Delta.z;
    Squares[0]:=0.5*Delta.x*Delta.x;
    Squares[1]:=0.5*Delta.y*Delta.y;
    Squares[2]:=0.5*Delta.z*Delta.z;
    Products[0]:=Delta.x*Delta.y;
    Products[1]:=Delta.y*Delta.z;
    Products[2]:=Delta.z*Delta.x;
    AddOuter(GG,Offset,Offset,Weight);
    AddOuter(GS,Offset,Squares,Weight);
    AddOuter(GM,Offset,Products,Weight);
    AddOuter(SS,Squares,Squares,Weight);
    AddOuter(SM,Squares,Products,Weight);
    AddOuter(MM,Products,Products,Weight);
    for Row:=0 to 2 do begin
     G[Row]:=G[Row]+(Weight*Offset[Row]*Difference);
     S[Row]:=S[Row]+(Weight*Squares[Row]*Difference);
     M[Row]:=M[Row]+(Weight*Products[Row]*Difference);
    end;
   end;
  end;
 end;
 // The mixed products eliminated
 DeterminantValue:=Determinant(MM);
 if DeterminantValue<GradientDeterminantLimit then begin
  exit;
 end;
 ByMMG:=Multiply(GM,Inverse(MM,DeterminantValue));
 ByMMS:=Multiply(SM,Inverse(MM,DeterminantValue));
 ReducedGG:=SubtractTransposed(GG,ByMMG,GM);
 ReducedGS:=SubtractTransposed(GS,ByMMG,SM);
 ReducedSS:=SubtractTransposed(SS,ByMMS,SM);
 ReducedG:=SubtractTransformed(G,ByMMG,M);
 ReducedS:=SubtractTransformed(S,ByMMS,M);
 // The squares eliminated
 DeterminantValue:=Determinant(ReducedSS);
 if DeterminantValue<GradientDeterminantLimit then begin
  exit;
 end;
 BySS:=Multiply(ReducedGS,Inverse(ReducedSS,DeterminantValue));
 Complement:=SubtractTransposed(ReducedGG,BySS,ReducedGS);
 Right:=SubtractTransformed(ReducedG,BySS,ReducedS);
 // The gradient, back from the units of a level
 DeterminantValue:=Determinant(Complement);
 if DeterminantValue<GradientDeterminantLimit then begin
  exit;
 end;
 Complement:=Inverse(Complement,DeterminantValue);
 result:=TpvVector3D.Create((Complement[0,0]*Right[0])+(Complement[0,1]*Right[1])+(Complement[0,2]*Right[2]),
                            (Complement[1,0]*Right[0])+(Complement[1,1]*Right[1])+(Complement[1,2]*Right[2]),
                            (Complement[2,0]*Right[0])+(Complement[2,1]*Right[1])+(Complement[2,2]*Right[2]))*Scale;
end;

// The normals of a stored page from the gradient of the composed field, see GetGradient; the page counts as changed
// for the GPU
procedure TpvScene3DPlanetVolumeData.UpdatePageNormals(const aPageX,aPageY,aPageZ:TpvInt32);
var Page:PPage;
begin
 if fCountPendingBases>0 then begin
  FinishBases;
 end;
 Page:=FindPage(aPageX,aPageY,aPageZ);
 if not assigned(Page) then begin
  exit;
 end;
 if fTransactionActive then begin
  NotePage(aPageX,aPageY,aPageZ);
 end;
 MarkDirty(GetEntryPointer(aPageX,aPageY,aPageZ,false),PageKey(aPageX,aPageY,aPageZ),true);
 ComputePageNormals(Page,aPageX,aPageY,aPageZ);
end;

// The normals of the stored pages of a list of page keys, a job of a parallel loop over the list (Data): each page
// reads the values around it and writes its own normals only, so that pages are worked on side by side
procedure TpvScene3DPlanetVolumeData.ComputePageNormalsParallelForJob(const aJob:PPasMPJob;const aThreadIndex:TPasMPInt32;
                                                                      const aData:pointer;const aFromIndex,aToIndex:TPasMPNativeInt);
var Index:TPasMPNativeInt;
    PageX,PageY,PageZ:TpvInt32;
    Page:PPage;
begin
 for Index:=aFromIndex to aToIndex do begin
  KeyToPage(TPageKeys(aData)[Index],PageX,PageY,PageZ);
  Page:=FindPage(PageX,PageY,PageZ);
  if assigned(Page) then begin
   ComputePageNormals(Page,PageX,PageY,PageZ);
  end;
 end;
end;

// The pages and the color pages moved to the front of their pools and the blocks after them freed, the entries of the
// tables, the color pages of the pages and the pages the GPU is to initialize renumbered with them. Only for a volume
// filled anew (see ConvertFrom), none of whose slots went to the GPU yet: a conversion makes pages for every place the
// source reaches and gives most of them up again, which leaves the pools full of holes, and the GPU takes as many
// blocks as the pools have (twice, with the page mirror of the frames).
procedure TpvScene3DPlanetVolumeData.CompactSlots;
var PageMap,ColorMap:TSlots;
    TileIndex,EntryIndex,Index:TpvSizeInt;
    Table:PTileTable;
    Value:TpvUInt32;
    Page:PPage;
begin

 // The pages, and the entries that name them
 if fPagePool.Compact(PageMap) then begin
  for TileIndex:=0 to length(fTileTables)-1 do begin
   Table:=fTileTables[TileIndex];
   if assigned(Table) then begin
    for EntryIndex:=0 to fEntriesPerTile-1 do begin
     Value:=Table^.Entries[EntryIndex] and EntryPageMask;
     if Value>=EntryFirstPage then begin
      Table^.Entries[EntryIndex]:=(Table^.Entries[EntryIndex] and not EntryPageMask) or
                                  (PageMap[Value-EntryFirstPage]+EntryFirstPage);
     end;
    end;
   end;
  end;
  for Index:=0 to fCountGPUInitializations-1 do begin
   ForgetGPUInitializationSlot(fGPUInitializations[Index].Slot);
   fGPUInitializations[Index].Slot:=PageMap[fGPUInitializations[Index].Slot];
   if fGPUInitializations[Index].Source<>TpvUInt32($ffffffff) then begin
    fGPUInitializations[Index].Source:=PageMap[fGPUInitializations[Index].Source];
   end;
  end;
  for Index:=0 to fCountGPUInitializations-1 do begin
   NoteGPUInitializationSlot(fGPUInitializations[Index].Slot);
  end;
  // The lowest page of each column of pages, which the column blocks point at, found again where it moved to
  for TileIndex:=0 to length(fTileTables)-1 do begin
   Table:=fTileTables[TileIndex];
   if assigned(Table) then begin
    for EntryIndex:=0 to length(Table^.Columns)-1 do begin
     if assigned(Table^.Columns[EntryIndex].First) then begin
      ReindexColumn(((TileIndex mod fTileMapResolution)*fPagesPerTileAxis)+(EntryIndex mod fPagesPerTileAxis),
                    ((TileIndex div fTileMapResolution)*fPagesPerTileAxis)+(EntryIndex div fPagesPerTileAxis));
     end;
    end;
   end;
  end;
 end;

 // The color pages, and the pages that name them
 if fColorPagePool.Compact(ColorMap) then begin
  for TileIndex:=0 to length(fTileTables)-1 do begin
   Table:=fTileTables[TileIndex];
   if assigned(Table) then begin
    for EntryIndex:=0 to fEntriesPerTile-1 do begin
     Value:=Table^.Entries[EntryIndex] and EntryPageMask;
     if Value>=EntryFirstPage then begin
      Page:=GetSlotPage(Value-EntryFirstPage);
      if Page^.ColorPage<>ColorPageNone then begin
       Page^.ColorPage:=ColorMap[Page^.ColorPage-1]+1;
      end;
     end;
    end;
   end;
  end;
 end;

end;

// The normals of a stored page from the gradient of the composed field, see GetGradient, alone (UpdatePageNormals
// also marks the page as changed); it reads and writes nothing shared but the normals of the page
procedure TpvScene3DPlanetVolumeData.ComputePageNormals(const aPage:PPage;const aPageX,aPageY,aPageZ:TpvInt32);
var LocalX,LocalY,LocalZ,ColumnX,ColumnY,Level:TpvInt32;
    Cache:PGradientCache;
begin
 // Each worker owns its cache on the heap. Include the halo in the unfurled
 // coordinates so that both accessors handle folds and end levels as usual.
 GetMem(Cache,SizeOf(TGradientCache));
 try
  for LocalZ:=-GradientLevels to PageMask+GradientLevels do begin
   Level:=(aPageZ shl PageShift)+LocalZ;
   for LocalY:=-GradientColumns to PageMask+GradientColumns do begin
    ColumnY:=(aPageY shl PageShift)+LocalY;
    for LocalX:=-GradientColumns to PageMask+GradientColumns do begin
     ColumnX:=(aPageX shl PageShift)+LocalX;
     Cache^[LocalZ,LocalY,LocalX].Position:=SamplePosition(ColumnX,ColumnY,Level);
     Cache^[LocalZ,LocalY,LocalX].Value:=GetValue(ColumnX,ColumnY,Level);
    end;
   end;
  end;
  for LocalZ:=0 to PageMask do begin
   for LocalY:=0 to PageMask do begin
    for LocalX:=0 to PageMask do begin
     aPage^.Normals[SampleIndex(LocalX,LocalY,LocalZ)]:=EncodeNormal(FitGradient(LocalX,LocalY,LocalZ,Cache));
    end;
   end;
  end;
 finally
  FreeMem(Cache);
 end;
 {for LocalZ:=0 to PageMask do begin
  Level:=(aPageZ shl PageShift)+LocalZ;
  for LocalY:=0 to PageMask do begin
   ColumnY:=(aPageY shl PageShift)+LocalY;
   for LocalX:=0 to PageMask do begin
    ColumnX:=(aPageX shl PageShift)+LocalX;
    aPage^.Normals[SampleIndex(LocalX,LocalY,LocalZ)]:=EncodeNormal(GetGradient(ColumnX,ColumnY,Level));
   end;
  end;
 end;}
end;

// The normals of the stored pages of a page and its 26 neighbors, across the folds of the octahedral map, as a
// change of a page changes the border values its neighbors read
procedure TpvScene3DPlanetVolumeData.UpdatePageNormalsAround(const aPageX,aPageY,aPageZ:TpvInt32);
var OffsetX,OffsetY,OffsetZ,ColumnX,ColumnY:TpvInt32;
begin
 for OffsetZ:=-1 to 1 do begin
  for OffsetY:=-1 to 1 do begin
   for OffsetX:=-1 to 1 do begin
    WrapColumn((aPageX+OffsetX) shl PageShift,(aPageY+OffsetY) shl PageShift,fColumnResolution,ColumnX,ColumnY);
    UpdatePageNormals(ColumnX shr PageShift,ColumnY shr PageShift,aPageZ+OffsetZ);
   end;
  end;
 end;
end;

// The id of the journal at an index (0 to CountJournals-1)
function TpvScene3DPlanetVolumeData.GetJournalID(const aIndex:TpvSizeInt):TpvUInt64;
begin
 result:=fJournals[aIndex].ID;
end;

// The journal of an id, nil where there is none
function TpvScene3DPlanetVolumeData.FindJournal(const aID:TpvUInt64):PJournal;
var Index:TpvSizeInt;
begin
 for Index:=0 to fCountJournals-1 do begin
  if fJournals[Index].ID=aID then begin
   result:=@fJournals[Index];
   exit;
  end;
 end;
 result:=nil;
end;

// The frames a freed slot waits
function TpvScene3DPlanetVolumeData.GetFreeDelay:TpvUInt32;
begin
 result:=fPagePool.FreeDelay;
end;

// Sets the frames a freed slot waits, for both pools
procedure TpvScene3DPlanetVolumeData.SetFreeDelay(const aFreeDelay:TpvUInt32);
begin
 fPagePool.FreeDelay:=aFreeDelay;
 fColorPagePool.FreeDelay:=aFreeDelay;
end;

// The number of pages the pools hand out at most
function TpvScene3DPlanetVolumeData.GetMaximumPages:TpvSizeInt;
begin
 result:=fPagePool.MaximumSlots;
end;

// Sets the number of pages the pools hand out at most
procedure TpvScene3DPlanetVolumeData.SetMaximumPages(const aMaximumPages:TpvSizeInt);
begin
 fPagePool.MaximumSlots:=aMaximumPages;
 fColorPagePool.MaximumSlots:=aMaximumPages;
end;

// Notes in the journal of aID that a stroke changed a sample from aBefore to aAfter
procedure TpvScene3DPlanetVolumeData.AddJournalEntry(const aID:TpvUInt64;
                                                     const aKey:TpvUInt32;
                                                     const aSampleIndex:TpvInt32;
                                                     const aBefore,aAfter:TSample);
var Journal:PJournal;
    Entry:PJournalEntry;
    JournalIndex,NoteIndex:TpvSizeInt;
    Noted:Boolean;
begin

 // Only a sample of this grid, refused before anything is changed
 if not ValidJournalPlace(aKey,aSampleIndex) then begin
  raise EpvScene3DPlanetVolume.Create('Planet volume journal entry outside of the grid');
 end;

 // The journal, a new one where the id has none yet; in an open transaction an existing journal noted with its count
 // once (a new one is given up by the count of journals)
 Journal:=FindJournal(aID);
 if not assigned(Journal) then begin
  if length(fJournals)<=fCountJournals then begin
   SetLength(fJournals,(fCountJournals*2)+16);
  end;
  Journal:=@fJournals[fCountJournals];
  inc(fCountJournals);
  Journal^.ID:=aID;
  Journal^.Entries:=nil;
  Journal^.CountEntries:=0;
 end else if fTransactionActive then begin
  JournalIndex:=(TpvPtrUInt(Journal)-TpvPtrUInt(@fJournals[0])) div SizeOf(TJournal);
  if JournalIndex<fTransactionCountJournals then begin
   Noted:=false;
   for NoteIndex:=0 to fCountTransactionJournals-1 do begin
    if fTransactionJournals[NoteIndex].Index=JournalIndex then begin
     Noted:=true;
     break;
    end;
   end;
   if not Noted then begin
    NoteJournal(JournalIndex);
   end;
  end;
 end;

 // The entry
 if length(Journal^.Entries)<=Journal^.CountEntries then begin
  SetLength(Journal^.Entries,(Journal^.CountEntries*2)+16);
 end;
 Entry:=@Journal^.Entries[Journal^.CountEntries];
 inc(Journal^.CountEntries);
 Entry^.Key:=aKey;
 Entry^.SampleIndex:=aSampleIndex;
 Entry^.Before:=aBefore;
 Entry^.After:=aAfter;

end;

// Whether there is a journal for aID
function TpvScene3DPlanetVolumeData.HasJournal(const aID:TpvUInt64):Boolean;
begin
 result:=assigned(FindJournal(aID));
end;

// The journal of aID, nil where there is none
function TpvScene3DPlanetVolumeData.GetJournal(const aID:TpvUInt64):PJournal;
begin
 result:=FindJournal(aID);
end;

// Whether a journal entry names a sample of this grid: its page within the grid, its index within a page and its level
// within the levels
function TpvScene3DPlanetVolumeData.ValidJournalPlace(const aKey:TpvUInt32;const aSampleIndex:TpvInt32):Boolean;
var PageX,PageY,PageZ:TpvInt32;
begin
 KeyToPage(aKey,PageX,PageY,PageZ);
 result:=(aSampleIndex>=0) and (aSampleIndex<PageSamples) and
         (PageX<fPagesPerAxis) and (PageY<fPagesPerAxis) and (PageZ<fPageLayers) and
         (((PageZ shl PageShift)+(aSampleIndex shr (PageShift*2)))<fCountLevels);
end;

// The samples taking the journal of aID back changes, each once and sorted by page key and sample index, with what
// each holds now and what the undo makes of it: from the current value, the entries of that sample taken back from the
// last to the first, each of the three fields only where it still holds what the entry made of it, so that what
// somebody else changed since stays. Samples the undo leaves as they are, and entries naming no sample of this grid,
// are left out. Nothing is changed. This is the rule of UndoJournal and of the undo on the GPU alike, which writes
// these results. The number of samples, zero where there is no journal of aID.
function TpvScene3DPlanetVolumeData.CollectUndoSamples(const aID:TpvUInt64;out aSamples:TUndoSamples):TpvSizeInt;
type TSampleNumbers=array of TpvUInt64;
     TEntryIndices=array of TpvSizeInt;
var Journal:PJournal;
    Numbers:TSampleNumbers;
    Indices:TEntryIndices;
    CountEntries,Index,First,Last,EntryIndex:TpvSizeInt;
    Entry:PJournalEntry;
    PageX,PageY,PageZ,ColumnX,ColumnY,Level:TpvInt32;
    Current,Restored:TSample;
    UndoSample:PUndoSample;

 // Whether the entry at aA comes before the one at aB: by sample, then in the order of the journal
 function Before(const aA,aB:TpvSizeInt):Boolean;
 begin
  result:=(Numbers[aA]<Numbers[aB]) or ((Numbers[aA]=Numbers[aB]) and (Indices[aA]<Indices[aB]));
 end;

 // Swaps two places of the sort
 procedure Swap(const aA,aB:TpvSizeInt);
 var Number:TpvUInt64;
     EntryIndex:TpvSizeInt;
 begin
  Number:=Numbers[aA];
  Numbers[aA]:=Numbers[aB];
  Numbers[aB]:=Number;
  EntryIndex:=Indices[aA];
  Indices[aA]:=Indices[aB];
  Indices[aB]:=EntryIndex;
 end;

 // Heap sort, as journals may be large
 procedure Sort;
  procedure SiftDown(aRoot:TpvSizeInt;const aEnd:TpvSizeInt);
  var Child:TpvSizeInt;
  begin
   while ((aRoot*2)+1)<aEnd do begin
    Child:=(aRoot*2)+1;
    if ((Child+1)<aEnd) and Before(Child,Child+1) then begin
     inc(Child);
    end;
    if Before(aRoot,Child) then begin
     Swap(aRoot,Child);
     aRoot:=Child;
    end else begin
     break;
    end;
   end;
  end;
 var Start,EndIndex:TpvSizeInt;
 begin
  if CountEntries<2 then begin
   exit;
  end;
  for Start:=(CountEntries div 2)-1 downto 0 do begin
   SiftDown(Start,CountEntries);
  end;
  for EndIndex:=CountEntries-1 downto 1 do begin
   Swap(0,EndIndex);
   SiftDown(0,EndIndex);
  end;
 end;

begin
 result:=0;
 aSamples:=nil;
 Journal:=FindJournal(aID);
 if not assigned(Journal) then begin
  exit;
 end;

 // The entries that name a sample of this grid, by sample and in the order of the journal
 Numbers:=nil;
 Indices:=nil;
 SetLength(Numbers,Journal^.CountEntries);
 SetLength(Indices,Journal^.CountEntries);
 CountEntries:=0;
 for EntryIndex:=0 to Journal^.CountEntries-1 do begin
  Entry:=@Journal^.Entries[EntryIndex];
  if ValidJournalPlace(Entry^.Key,Entry^.SampleIndex) then begin
   Numbers[CountEntries]:=(TpvUInt64(Entry^.Key) shl (PageShift*3)) or TpvUInt64(Entry^.SampleIndex);
   Indices[CountEntries]:=EntryIndex;
   inc(CountEntries);
  end;
 end;
 Sort;

 // Each sample from its current value, its entries backwards
 First:=0;
 while First<CountEntries do begin
  Last:=First;
  while ((Last+1)<CountEntries) and (Numbers[Last+1]=Numbers[First]) do begin
   inc(Last);
  end;
  Entry:=@Journal^.Entries[Indices[First]];
  KeyToPage(Entry^.Key,PageX,PageY,PageZ);
  ColumnX:=(PageX shl PageShift)+(Entry^.SampleIndex and PageMask);
  ColumnY:=(PageY shl PageShift)+((Entry^.SampleIndex shr PageShift) and PageMask);
  Level:=(PageZ shl PageShift)+(Entry^.SampleIndex shr (PageShift*2));
  GetSample(ColumnX,ColumnY,Level,Current);
  Restored:=Current;
  for Index:=Last downto First do begin
   Entry:=@Journal^.Entries[Indices[Index]];
   if Restored.Carve=Entry^.After.Carve then begin
    Restored.Carve:=Entry^.Before.Carve;
   end;
   if Restored.Fill=Entry^.After.Fill then begin
    Restored.Fill:=Entry^.Before.Fill;
   end;
   if Restored.Delta=Entry^.After.Delta then begin
    Restored.Delta:=Entry^.Before.Delta;
   end;
  end;
  if (Restored.Carve<>Current.Carve) or (Restored.Fill<>Current.Fill) or (Restored.Delta<>Current.Delta) then begin
   if length(aSamples)<=result then begin
    SetLength(aSamples,(result*2)+16);
   end;
   UndoSample:=@aSamples[result];
   UndoSample^.Key:=Entry^.Key;
   UndoSample^.SampleIndex:=Entry^.SampleIndex;
   UndoSample^.Current:=Current;
   UndoSample^.Restored:=Restored;
   inc(result);
  end;
  First:=Last+1;
 end;

end;

// The first aCount keys of aKeys sorted, each once; the number of them. Raises for a count beyond aKeys.
class function TpvScene3DPlanetVolumeData.SortUniqueKeys(const aKeys:TPageKeys;const aCount:TpvSizeInt;out aSorted:TPageKeys):TpvSizeInt;
var Index,Other,Gap:TpvSizeInt;
    Key:TpvUInt32;
begin
 if (aCount<0) or (aCount>length(aKeys)) then begin
  raise EpvScene3DPlanetVolume.Create('Planet volume page keys counted beyond their list');
 end;
 aSorted:=nil;
 SetLength(aSorted,aCount);
 for Index:=0 to aCount-1 do begin
  aSorted[Index]:=aKeys[Index];
 end;
 if aCount>1 then begin
  Gap:=1;
  while Gap<(aCount div 3) do begin
   Gap:=(Gap*3)+1;
  end;
  while Gap>=1 do begin
   for Index:=Gap to aCount-1 do begin
    Key:=aSorted[Index];
    Other:=Index;
    while (Other>=Gap) and (aSorted[Other-Gap]>Key) do begin
     aSorted[Other]:=aSorted[Other-Gap];
     dec(Other,Gap);
    end;
    aSorted[Other]:=Key;
   end;
   Gap:=Gap div 3;
  end;
 end;
 result:=0;
 for Index:=0 to aCount-1 do begin
  if (result=0) or (aSorted[result-1]<>aSorted[Index]) then begin
   aSorted[result]:=aSorted[Index];
   inc(result);
  end;
 end;
end;

// The pages the pool can still hand out
function TpvScene3DPlanetVolumeData.FreePageSlots:TpvSizeInt;
begin
 result:=Max(0,fPagePool.MaximumSlots-fPagePool.CountUsed);
end;

// The number of pages of the first aCount keys of aKeys (doubles allowed) that are not stored yet, each once; -1 where
// a key lies outside of the grid. Raises for a count beyond aKeys.
function TpvScene3DPlanetVolumeData.CountMissingPages(const aKeys:TPageKeys;const aCount:TpvSizeInt):TpvSizeInt;
var Keys:TPageKeys;
    CountKeys,Index:TpvSizeInt;
    PageX,PageY,PageZ:TpvInt32;
begin
 CountKeys:=SortUniqueKeys(aKeys,aCount,Keys);
 result:=0;
 for Index:=0 to CountKeys-1 do begin
  KeyToPage(Keys[Index],PageX,PageY,PageZ);
  if (PageX>=fPagesPerAxis) or (PageY>=fPagesPerAxis) or (PageZ>=fPageLayers) then begin
   result:=-1;
   exit;
  end;
  if not assigned(FindPage(PageX,PageY,PageZ)) then begin
   inc(result);
  end;
 end;
end;

// The completion of a change of the pages of the first aCount keys of aKeys (doubles allowed), the same as the GPU side
// gives a batch (TpvScene3DPlanet.TVolumeUpdate.PrepareBatch and FinishReadback): every stored page among them and
// their 26 neighbors (across the folds of the map) gathered once, the normals of each renewed once, then each given
// up where it says nothing a uniform entry would not (CompactPage), so that what comes after sees the same pages
// whichever side made the change
procedure TpvScene3DPlanetVolumeData.CompletePages(const aKeys:TPageKeys;const aCount:TpvSizeInt);
var Around:TPageKeys;
    CountAround,Index:TpvSizeInt;
    PageX,PageY,PageZ:TpvInt32;
begin
 CountAround:=PagesAround(aKeys,aCount,Around);
 for Index:=0 to CountAround-1 do begin
  KeyToPage(Around[Index],PageX,PageY,PageZ);
  UpdatePageNormals(PageX,PageY,PageZ);
 end;
 CompactPages(Around,CountAround);
end;

// The stored pages among the first aCount keys of aKeys (doubles allowed) and their 26 neighbors (across the folds of
// the map), sorted, each once: the pages whose normals a change of those pages renews and that the GPU side reads
// back after it (TpvScene3DPlanet.TVolumeUpdate.PrepareBatch); their number
function TpvScene3DPlanetVolumeData.PagesAround(const aKeys:TPageKeys;const aCount:TpvSizeInt;out aAround:TPageKeys):TpvSizeInt;
var Keys,Around:TPageKeys;
    CountKeys,CountAround,Index:TpvSizeInt;
    PageX,PageY,PageZ,OffsetX,OffsetY,OffsetZ,ColumnX,ColumnY:TpvInt32;
begin
 CountKeys:=SortUniqueKeys(aKeys,aCount,Keys);
 Around:=nil;
 SetLength(Around,CountKeys*27);
 CountAround:=0;
 for Index:=0 to CountKeys-1 do begin
  KeyToPage(Keys[Index],PageX,PageY,PageZ);
  for OffsetZ:=-1 to 1 do begin
   for OffsetY:=-1 to 1 do begin
    for OffsetX:=-1 to 1 do begin
     WrapColumn((PageX+OffsetX) shl PageShift,(PageY+OffsetY) shl PageShift,fColumnResolution,ColumnX,ColumnY);
     if assigned(FindPage(ColumnX shr PageShift,ColumnY shr PageShift,PageZ+OffsetZ)) then begin
      Around[CountAround]:=PageKey(ColumnX shr PageShift,ColumnY shr PageShift,PageZ+OffsetZ);
      inc(CountAround);
     end;
    end;
   end;
  end;
 end;
 result:=SortUniqueKeys(Around,CountAround,aAround);
end;

// Makes the room giving up aCount pages takes (marks for the GPU, slots given back), so that CompactPage cannot fail
// for want of memory for that many afterwards; may be called within a transaction, to be sure of it before the commit
procedure TpvScene3DPlanetVolumeData.ReserveCompaction(const aCount:TpvSizeInt);
begin
 if length(fDirtyKeys)<(fCountDirtyKeys+aCount) then begin
  SetLength(fDirtyKeys,((fCountDirtyKeys+aCount)*2)+16);
 end;
 fPagePool.ReserveReleases(aCount);
 fColorPagePool.ReserveReleases(aCount);
end;

// Gives up the pages of the first aCount keys of aKeys that say nothing a uniform entry would not (CompactPage), the
// room for it made first, so that this cannot fail halfway for want of memory; not within a transaction
procedure TpvScene3DPlanetVolumeData.CompactPages(const aKeys:TPageKeys;const aCount:TpvSizeInt);
var Index:TpvSizeInt;
    PageX,PageY,PageZ:TpvInt32;
begin
{if length(fDirtyKeys)<(fCountDirtyKeys+aCount) then begin
  SetLength(fDirtyKeys,((fCountDirtyKeys+aCount)*2)+16);
 end;
 fPagePool.ReserveReleases(aCount);
 fColorPagePool.ReserveReleases(aCount);}
 ReserveCompaction(aCount);
 for Index:=0 to aCount-1 do begin
  KeyToPage(aKeys[Index],PageX,PageY,PageZ);
  CompactPage(PageX,PageY,PageZ);
 end;
end;

// Opens a transaction: from here on everything this volume changes in its pages, entries, tables, marks for the GPU,
// initializations for the GPU and journals is noted, so that RollbackTransaction puts it back as it was, as if nothing
// had been done; CommitTransaction keeps it. Giving pages up (SetUniform, CompactPage) is not allowed meanwhile. A
// transaction cannot be nested.
procedure TpvScene3DPlanetVolumeData.BeginTransaction;
begin
 if fTransactionActive then begin
  raise EpvScene3DPlanetVolume.Create('Planet volume transaction begun twice');
 end;
 fCountTransactionEntries:=0;
 fCountTransactionPages:=0;
 fCountTransactionMade:=0;
 fCountTransactionTables:=0;
 fCountTransactionJournals:=0;
 fTransactionSlotBits:=nil;
 fTransactionCountJournals:=fCountJournals;
 fTransactionCountDirtyKeys:=fCountDirtyKeys;
 fTransactionCountDirtyTiles:=fCountDirtyTiles;
 fTransactionCountGPUInitializations:=fCountGPUInitializations;
 fTransactionCountPages:=fCountPages;
 fTransactionActive:=true;
end;

// Keeps what the transaction did and closes it
procedure TpvScene3DPlanetVolumeData.CommitTransaction;
var Index:TpvSizeInt;
    PageX,PageY,PageZ:TpvInt32;
begin
 FinishBases;
 for Index:=0 to fCountTransactionMade-1 do begin
  KeyToPage(fTransactionMade[Index].Key,PageX,PageY,PageZ);
  ColumnBlock(PageX,PageY)^.Detached:=nil;
 end;
 fTransactionActive:=false;
 fTransactionGPUInitializations:=nil;
 fTransactionPages:=nil;
 fTransactionDetached:=nil;
 fCountTransactionPages:=0;
 fCountTransactionEntries:=0;
 fCountTransactionMade:=0;
 fCountTransactionTables:=0;
 fCountTransactionJournals:=0;
 fTransactionSlotBits:=nil;
end;

// Puts everything the transaction changed back as it was and closes it: the journals to their counts, the stored pages
// to their copies, the pages it made given up again, the entries to their first noted values, the tables it made
// freed, the lists for the GPU to their counts. Needs no memory of its own (the room was made while noting), so that
// it also works where the transaction failed for want of memory.
procedure TpvScene3DPlanetVolumeData.RollbackTransaction;
var Index:TpvSizeInt;
    PageX,PageY,PageZ:TpvInt32;
    Entry:PpvUInt32;
    Table:PTileTable;
begin
 if not fTransactionActive then begin
  exit;
 end;
 DropPendingBases;
 fTransactionActive:=false;

 for Index:=length(fTransactionDetached)-1 downto 0 do begin
  fTransactionDetached[Index].Block^.Detached:=fTransactionDetached[Index].Bases;
 end;
 fTransactionDetached:=nil;

 // The journals
 for Index:=fCountTransactionJournals-1 downto 0 do begin
  fJournals[fTransactionJournals[Index].Index].CountEntries:=fTransactionJournals[Index].CountEntries;
 end;
 for Index:=fCountJournals-1 downto fTransactionCountJournals do begin
  fJournals[Index].Entries:=nil;
  fJournals[Index].CountEntries:=0;
 end;
 fCountJournals:=fTransactionCountJournals;

 // The stored pages as they were
 for Index:=fCountTransactionPages-1 downto 0 do begin
  GetSlotPage(fTransactionPages[Index].Slot)^:=fTransactionPages[Index].Page;
 end;

 // The pages made given up
 for Index:=fCountTransactionMade-1 downto 0 do begin
  KeyToPage(fTransactionMade[Index].Key,PageX,PageY,PageZ);
  Table:=GetTileTable(PageX,PageY,false);
  if assigned(Table) then begin
   dec(Table^.CountPages);
  end;
  fPagePool.Release(fTransactionMade[Index].Slot);
 end;
 fCountPages:=fTransactionCountPages;

 // The entries as first noted
 for Index:=fCountTransactionEntries-1 downto 0 do begin
  KeyToPage(fTransactionEntries[Index].Key,PageX,PageY,PageZ);
  Entry:=GetEntryPointer(PageX,PageY,PageZ,false);
  if assigned(Entry) then begin
   Entry^:=fTransactionEntries[Index].Value;
  end;
 end;

 // Restore the cached coordinates after all the original entries are back.
 for Index:=0 to fCountTransactionMade-1 do begin
  KeyToPage(fTransactionMade[Index].Key,PageX,PageY,PageZ);
  ReindexColumn(PageX,PageY);
 end;

 // The tables made
 for Index:=fCountTransactionTables-1 downto 0 do begin
  Table:=fTileTables[fTransactionTables[Index]];
  if assigned(Table) then begin
   fTileTables[fTransactionTables[Index]]:=nil;
   System.Finalize(Table^);
   FreeMem(Table);
  end;
 end;

 // The lists for the GPU
 fCountDirtyKeys:=fTransactionCountDirtyKeys;
 fCountDirtyTiles:=fTransactionCountDirtyTiles;
 if assigned(fTransactionGPUInitializations) then begin
  // The list was taken. Drop its replacements and restore the original prefix, including its counts.
  for Index:=0 to fCountGPUInitializations-1 do begin
   ForgetGPUInitializationSlot(fGPUInitializations[Index].Slot);
  end;
  fGPUInitializations:=fTransactionGPUInitializations;
  fTransactionGPUInitializations:=nil;
  for Index:=0 to fTransactionCountGPUInitializations-1 do begin
   NoteGPUInitializationSlot(fGPUInitializations[Index].Slot);
  end;
 end else begin
  for Index:=fTransactionCountGPUInitializations to fCountGPUInitializations-1 do begin
   ForgetGPUInitializationSlot(fGPUInitializations[Index].Slot);
  end;
 end;
 fCountGPUInitializations:=fTransactionCountGPUInitializations;

 fTransactionPages:=nil;
 fCountTransactionPages:=0;
 fCountTransactionEntries:=0;
 fCountTransactionMade:=0;
 fCountTransactionTables:=0;
 fCountTransactionJournals:=0;
 fTransactionSlotBits:=nil;
end;

// Notes an entry as it is, before it is changed in an open transaction
procedure TpvScene3DPlanetVolumeData.NoteEntry(const aKey,aValue:TpvUInt32);
begin
 if length(fTransactionEntries)<=fCountTransactionEntries then begin
  SetLength(fTransactionEntries,(fCountTransactionEntries*2)+64);
 end;
 fTransactionEntries[fCountTransactionEntries].Key:=aKey;
 fTransactionEntries[fCountTransactionEntries].Value:=aValue;
 inc(fCountTransactionEntries);
end;

// Notes a stored page as it is, before it is changed in an open transaction, once (a page made in it needs no copy)
procedure TpvScene3DPlanetVolumeData.NotePage(const aPageX,aPageY,aPageZ:TpvInt32);
var Value,Slot:TpvUInt32;
    Bit:TpvSizeInt;
begin
 Value:=GetEntry(aPageX,aPageY,aPageZ) and EntryPageMask;
 if Value<EntryFirstPage then begin
  exit;
 end;
 Slot:=Value-EntryFirstPage;
 Bit:=Slot shr 5;
 if length(fTransactionSlotBits)<=Bit then begin
  SetLength(fTransactionSlotBits,Bit+1024);
 end;
 if (fTransactionSlotBits[Bit] and (TpvUInt32(1) shl (Slot and 31)))<>0 then begin
  exit;
 end;
 if length(fTransactionPages)<=fCountTransactionPages then begin
  SetLength(fTransactionPages,(fCountTransactionPages*2)+16);
 end;
 fTransactionPages[fCountTransactionPages].Slot:=Slot;
 fTransactionPages[fCountTransactionPages].Page:=GetSlotPage(Slot)^;
 inc(fCountTransactionPages);
 fTransactionSlotBits[Bit]:=fTransactionSlotBits[Bit] or (TpvUInt32(1) shl (Slot and 31));
end;

// Notes a page made in an open transaction, so that it is given up again on a rollback and never copied; the room for
// it was made before (ReserveMaking)
procedure TpvScene3DPlanetVolumeData.NoteMade(const aKey,aSlot:TpvUInt32);
var Bit:TpvSizeInt;
begin
 fTransactionMade[fCountTransactionMade].Key:=aKey;
 fTransactionMade[fCountTransactionMade].Slot:=aSlot;
 inc(fCountTransactionMade);
 Bit:=aSlot shr 5;
 if Bit<length(fTransactionSlotBits) then begin
  fTransactionSlotBits[Bit]:=fTransactionSlotBits[Bit] or (TpvUInt32(1) shl (aSlot and 31));
 end;
end;

// Notes a table made in an open transaction
procedure TpvScene3DPlanetVolumeData.NoteTable(const aTileIndex:TpvSizeInt);
begin
 if length(fTransactionTables)<=fCountTransactionTables then begin
  SetLength(fTransactionTables,(fCountTransactionTables*2)+16);
 end;
 fTransactionTables[fCountTransactionTables]:=aTileIndex;
 inc(fCountTransactionTables);
end;

// Notes how many entries a journal has, before an open transaction adds to it
procedure TpvScene3DPlanetVolumeData.NoteJournal(const aIndex:TpvSizeInt);
begin
 if length(fTransactionJournals)<=fCountTransactionJournals then begin
  SetLength(fTransactionJournals,(fCountTransactionJournals*2)+16);
 end;
 fTransactionJournals[fCountTransactionJournals].Index:=aIndex;
 fTransactionJournals[fCountTransactionJournals].CountEntries:=fJournals[aIndex].CountEntries;
 inc(fCountTransactionJournals);
end;

// Makes room in the counts of the pages still to be made by the GPU for a slot, before anything of its page changes
procedure TpvScene3DPlanetVolumeData.EnsureGPUInitializationSlot(const aSlot:TpvUInt32);
var OldLength,Index:TpvSizeInt;
begin
 OldLength:=length(fGPUInitializationSlotCounts);
 if OldLength<=TpvSizeInt(aSlot) then begin
  SetLength(fGPUInitializationSlotCounts,(TpvSizeInt(aSlot)*2)+256);
  for Index:=OldLength to length(fGPUInitializationSlotCounts)-1 do begin
   fGPUInitializationSlotCounts[Index]:=0;
  end;
 end;
end;

// Counts a page still to be made by the GPU in its slot (the room made by EnsureGPUInitializationSlot)
procedure TpvScene3DPlanetVolumeData.NoteGPUInitializationSlot(const aSlot:TpvUInt32);
begin
 if TpvSizeInt(aSlot)<length(fGPUInitializationSlotCounts) then begin
  inc(fGPUInitializationSlotCounts[aSlot]);
 end;
end;

// Takes a page still to be made by the GPU out of the count of its slot again
procedure TpvScene3DPlanetVolumeData.ForgetGPUInitializationSlot(const aSlot:TpvUInt32);
begin
 if (TpvSizeInt(aSlot)<length(fGPUInitializationSlotCounts)) and (fGPUInitializationSlotCounts[aSlot]>0) then begin
  dec(fGPUInitializationSlotCounts[aSlot]);
 end;
end;

// Makes the room making aCount pages takes in the lists (marks and initializations for the GPU, slots given back,
// what an open transaction notes for them), so that nothing fails for want of memory once the first is changed
procedure TpvScene3DPlanetVolumeData.ReserveMaking(const aCount:TpvSizeInt;const aForGPU:Boolean);
var Bit:TpvSizeInt;
begin
 if length(fDirtyKeys)<(fCountDirtyKeys+aCount) then begin
  SetLength(fDirtyKeys,((fCountDirtyKeys+aCount)*2)+16);
 end;
 if aForGPU and (length(fGPUInitializations)<(fCountGPUInitializations+aCount)) then begin
  SetLength(fGPUInitializations,((fCountGPUInitializations+aCount)*2)+16);
 end;
 if length(fDirtyTiles)<(fCountDirtyTiles+aCount) then begin
  SetLength(fDirtyTiles,((fCountDirtyTiles+aCount)*2)+16);
 end;
//fPagePool.ReserveReleases(aCount);
 // Room for giving back every slot an open transaction made so far as well, as its rollback gives them all back
 if fTransactionActive then begin
  fPagePool.ReserveReleases(fCountTransactionMade+aCount);
 end else begin
  fPagePool.ReserveReleases(aCount);
 end;
 if fTransactionActive then begin
  if length(fTransactionEntries)<(fCountTransactionEntries+(aCount*2)) then begin
   SetLength(fTransactionEntries,((fCountTransactionEntries+(aCount*2))*2)+64);
  end;
  if length(fTransactionMade)<(fCountTransactionMade+aCount) then begin
   SetLength(fTransactionMade,((fCountTransactionMade+aCount)*2)+16);
  end;
  if length(fTransactionTables)<(fCountTransactionTables+aCount) then begin
   SetLength(fTransactionTables,((fCountTransactionTables+aCount)*2)+16);
  end;
  Bit:=(fPagePool.fCountSlots+aCount) shr 5;
  if length(fTransactionSlotBits)<=Bit then begin
   SetLength(fTransactionSlotBits,Bit+1024);
  end;
 end;
end;

// Notes a page as changed for the GPU as this side holds it, its data with it where it is stored, so that the GPU takes
// it over again (as after a change there that was not confirmed); nothing for a page outside of the grid or of a tile
// without table
procedure TpvScene3DPlanetVolumeData.MarkPageForGPU(const aKey:TpvUInt32);
var PageX,PageY,PageZ:TpvInt32;
    Entry:PpvUInt32;
begin
 KeyToPage(aKey,PageX,PageY,PageZ);
 Entry:=GetEntryPointer(PageX,PageY,PageZ,false);
 if assigned(Entry) then begin
  MarkDirty(Entry,aKey,(Entry^ and EntryPageMask)>=EntryFirstPage);
 end;
end;

// Notes the table of a tile as new for the GPU again (as after a batch that took it and never ran); nothing for a tile
// without table
procedure TpvScene3DPlanetVolumeData.MarkTileForGPU(const aTileIndex:TpvSizeInt);
var Index:TpvSizeInt;
begin
 if (aTileIndex>=0) and (aTileIndex<length(fTileTables)) and assigned(fTileTables[aTileIndex]) then begin
  // Once only, however often it is noted again (each listing uploads the whole table)
  for Index:=0 to fCountDirtyTiles-1 do begin
   if fDirtyTiles[Index]=aTileIndex then begin
    exit;
   end;
  end;
  if length(fDirtyTiles)<=fCountDirtyTiles then begin
   SetLength(fDirtyTiles,(fCountDirtyTiles*2)+16);
  end;
  fDirtyTiles[fCountDirtyTiles]:=aTileIndex;
  inc(fCountDirtyTiles);
 end;
end;

// Notes every page this side holds as changed for the GPU, its data with it where it is stored (for a GPU side made
// anew, whose page slots hold nothing yet)
procedure TpvScene3DPlanetVolumeData.MarkAllPagesForGPU;
var TileIndex,EntryIndex:TpvSizeInt;
    Table:PTileTable;
    TileX,TileY,LocalX,LocalY,PageZ:TpvInt32;
begin
 for TileIndex:=0 to (fTileMapResolution*fTileMapResolution)-1 do begin
  Table:=GetTileTableByIndex(TileIndex);
  if not assigned(Table) then begin
   continue;
  end;
  TileX:=TileIndex mod fTileMapResolution;
  TileY:=TileIndex div fTileMapResolution;
  for EntryIndex:=0 to fEntriesPerTile-1 do begin
   if (Table^.Entries[EntryIndex] and EntryPageMask)=EntryUntouched then begin
    continue;
   end;
   LocalX:=EntryIndex mod fPagesPerTileAxis;
   LocalY:=(EntryIndex div fPagesPerTileAxis) mod fPagesPerTileAxis;
   PageZ:=EntryIndex div (fPagesPerTileAxis*fPagesPerTileAxis);
   MarkPageForGPU(PageKey((TileX*fPagesPerTileAxis)+LocalX,(TileY*fPagesPerTileAxis)+LocalY,PageZ));
  end;
 end;
end;

// Makes sure the pages of the first aCount keys of aKeys (doubles allowed) are stored, before anything is changed: all
// of them or none. A missing page is made as AcquirePage makes it, or with aForGPU as AcquirePageForGPU does. False,
// with nothing made, where a key lies outside of the grid or the pool cannot hold all of the missing pages. Where
// making a page raises (no memory, the height or material callback), the pages made so far are given up again, with
// their entries, tables, marks for the GPU and initializations, before the exception goes on.
function TpvScene3DPlanetVolumeData.ReservePages(const aKeys:TPageKeys;const aCount:TpvSizeInt;const aForGPU:Boolean):Boolean;
var Keys:TPageKeys;
    CountKeys,Index,Missing:TpvSizeInt;
    PageX,PageY,PageZ:TpvInt32;
    Page:PPage;
    Own:Boolean;
begin
 result:=false;

 // The missing pages, all within the grid, and room for them
 CountKeys:=SortUniqueKeys(aKeys,aCount,Keys);
 Missing:=CountMissingPages(Keys,CountKeys);
 if Missing<0 then begin
  exit;
 end;
 if Missing=0 then begin
  result:=true;
  exit;
 end;
 if Missing>FreePageSlots then begin
  exit;
 end;

 // Made in a transaction of their own (or the one open already, which then gives them up where it is rolled back), the
 // room in the lists made first
 Own:=not fTransactionActive;
 if Own then begin
  BeginTransaction;
 end;
 try
  ReserveMaking(Missing,aForGPU);
  for Index:=0 to CountKeys-1 do begin
   KeyToPage(Keys[Index],PageX,PageY,PageZ);
   if not assigned(FindPage(PageX,PageY,PageZ)) then begin
    if aForGPU then begin
     Page:=AcquirePageForGPU(PageX,PageY,PageZ);
    end else begin
     Page:=AcquirePage(PageX,PageY,PageZ,false);
    end;
    if not assigned(Page) then begin
     raise EpvScene3DPlanetVolume.Create('Planet volume page reserved but not made');
    end;
   end;
  end;
  if Own then begin
   CommitTransaction;
  end;
 except
  if Own then begin
   RollbackTransaction;
  end;
  raise;
 end;

 result:=true;
end;

// Takes back what the strokes of aID did, each of the three fields of a sample only where it still holds what they
// made of it, so that what somebody else changed since stays (see CollectUndoSamples); the journal is gone afterwards.
// A page given up as uniform since still holds its values as its entry stands for them and is made anew where a
// sample of it changes. The pages changed get new normals. The number of samples restored (zero for a journal that
// takes nothing back any more, or for no journal of aID); -1 where a page to be made anew cannot be had, in which case
// nothing is changed and the journal stays, so that the undo can be tried again. The change is a transaction: where
// anything raises halfway (a callback while a page is made or the normals are worked out), the volume is as before and
// the journal stays. Only then are the pages given up that say nothing more, and the journal dropped.
function TpvScene3DPlanetVolumeData.UndoJournal(const aID:TpvUInt64):TpvSizeInt;
var Samples:TUndoSamples;
    Keys,Around:TPageKeys;
    Count,CountKeys,CountAround,Index,Missing:TpvSizeInt;
    UndoSample:PUndoSample;
    PageX,PageY,PageZ,ColumnX,ColumnY,Level:TpvInt32;
begin
 result:=0;
 if not assigned(FindJournal(aID)) then begin
  exit;
 end;
 Count:=CollectUndoSamples(aID,Samples);

 // The pages first, all or none, each once (the samples come by page)
 Keys:=nil;
 SetLength(Keys,Count);
 CountKeys:=0;
 for Index:=0 to Count-1 do begin
  if (Index=0) or (Samples[Index].Key<>Samples[Index-1].Key) then begin
   Keys[CountKeys]:=Samples[Index].Key;
   inc(CountKeys);
  end;
 end;
 Missing:=CountMissingPages(Keys,CountKeys);
 if (Missing<0) or ((Missing>0) and (Missing>FreePageSlots)) then begin
  result:=-1;
  exit;
 end;

 Around:=nil;
 CountAround:=0;
 BeginTransaction;
 try

  // The pages, the samples
  if not ReservePages(Keys,CountKeys,false) then begin
   raise EpvScene3DPlanetVolume.Create('Planet volume pages of an undo not made');
  end;
  for Index:=0 to Count-1 do begin
   UndoSample:=@Samples[Index];
   KeyToPage(UndoSample^.Key,PageX,PageY,PageZ);
   ColumnX:=(PageX shl PageShift)+(UndoSample^.SampleIndex and PageMask);
   ColumnY:=(PageY shl PageShift)+((UndoSample^.SampleIndex shr PageShift) and PageMask);
   Level:=(PageZ shl PageShift)+(UndoSample^.SampleIndex shr (PageShift*2));
   if not TrySetSample(ColumnX,ColumnY,Level,UndoSample^.Restored) then begin
    raise EpvScene3DPlanetVolume.Create('Planet volume sample of a reserved page not written');
   end;
  end;

  // The normals of the pages changed and of their neighbors, whose border values changed with them, each once, as the
  // GPU side completes an undo (see CompletePages)
  CountAround:=PagesAround(Keys,CountKeys,Around);
  for Index:=0 to CountAround-1 do begin
   KeyToPage(Around[Index],PageX,PageY,PageZ);
   UpdatePageNormals(PageX,PageY,PageZ);
  end;

  // The room for giving the pages up afterwards, before the commit, so that nothing after it can fail for want of
  // memory
  ReserveCompaction(CountAround);

  CommitTransaction;
 except
  RollbackTransaction;
  raise;
 end;

 // The pages given up where they say nothing more, and the journal dropped
 CompactPages(Around,CountAround);
 ForgetJournal(aID);
 result:=Count;
end;

// Writes samples as given (each to its Restored value, in order, so that a sample given twice ends at the last one), as
// a transaction like UndoJournal: the pages first, all or none (-1 where they cannot be had, nothing changed), then the
// samples and the normals of the pages changed and their neighbors; only then are the pages given up that say nothing
// more. The pages changed are marked for the GPU. The number of samples written.
// (aCompact false: no page given up, so that the pages keep the heights they were made with while more is written to
// them, see TpvScene3DPlanet.ExecuteVolumeUndo)
function TpvScene3DPlanetVolumeData.WriteSamples(const aSamples:TUndoSamples;const aCount:TpvSizeInt;const aCompact:Boolean;
                                                 const aExceptions:TColumnBases):TpvSizeInt;
begin
 result:=DoWriteSamples(aSamples,aCount,aCompact,false,nil,aExceptions);
end;

// Keep all pages for replay and compute each affected normal once, after
// restoring both the samples and the ground they were composed with.
function TpvScene3DPlanetVolumeData.WriteSamplesWithBases(const aSamples:TUndoSamples;const aCount:TpvSizeInt;
                                                          const aBases,aExceptions:TColumnBases):TpvSizeInt;
begin
 result:=DoWriteSamples(aSamples,aCount,false,true,aBases,aExceptions);
end;

function TpvScene3DPlanetVolumeData.DoWriteSamples(const aSamples:TUndoSamples;const aCount:TpvSizeInt;const aCompact,aRestore:Boolean;
                                                   const aBases,aExceptions:TColumnBases):TpvSizeInt;
var Keys,Around,Changed:TPageKeys;
    CountKeys,CountAround,CountChanged,Index,Missing:TpvSizeInt;
    UndoSample:PUndoSample;
    PageX,PageY,PageZ,ColumnX,ColumnY,Level:TpvInt32;
begin
 result:=0;
 //if aCount<=0 then begin
 if (aCount<0) or ((aCount=0) and (length(aExceptions)=0) and (length(aBases)=0)) then begin
  exit;
 end;

 // The pages, each once
 Around:=nil;
 SetLength(Around,aCount);
 for Index:=0 to aCount-1 do begin
  Around[Index]:=aSamples[Index].Key;
 end;
 CountKeys:=SortUniqueKeys(Around,aCount,Keys);
 IncludeExceptionPages(aExceptions,Keys,CountKeys);
 Missing:=CountMissingPages(Keys,CountKeys);
 if (Missing<0) or ((Missing>0) and (Missing>FreePageSlots)) then begin
  result:=-1;
  exit;
 end;

 Around:=nil;
 CountAround:=0;
 BeginTransaction;
 try
  if not ReservePages(Keys,CountKeys,false) then begin
   raise EpvScene3DPlanetVolume.Create('Planet volume pages of written samples not made');
  end;
  for Index:=0 to aCount-1 do begin
   UndoSample:=@aSamples[Index];
   KeyToPage(UndoSample^.Key,PageX,PageY,PageZ);
   ColumnX:=(PageX shl PageShift)+(UndoSample^.SampleIndex and PageMask);
   ColumnY:=(PageY shl PageShift)+((UndoSample^.SampleIndex shr PageShift) and PageMask);
   Level:=(PageZ shl PageShift)+(UndoSample^.SampleIndex shr (PageShift*2));
   if not TrySetSample(ColumnX,ColumnY,Level,UndoSample^.Restored) then begin
    raise EpvScene3DPlanetVolume.Create('Planet volume sample of a reserved page not written');
   end;
  end;
  ResolvePendingBases(Changed,CountChanged);
  if aRestore then begin
   ApplyColumnBases(aBases,aExceptions,Changed,CountChanged);
  end;
  CountAround:=PagesAround(Keys,CountKeys,Around);
  {for Index:=0 to CountAround-1 do begin
   KeyToPage(Around[Index],PageX,PageY,PageZ);
   UpdatePageNormals(PageX,PageY,PageZ);
  end;}
  RefreshColumnNormals(Changed,CountChanged,Around,CountAround);
  ReserveCompaction(CountAround);
  CommitTransaction;
 except
  RollbackTransaction;
  raise;
 end;
 // Never drop a page reserved for a pending restore.
 //if aCompact then begin
 if aCompact and (length(aExceptions)=0) then begin
  CompactPages(Around,CountAround);
 end;
 result:=aCount;
end;

{
// Takes back what the strokes of aID did, each of the three fields of a sample only where it still holds what they
// made of it, so that what somebody else changed since stays; the journal is gone afterwards. A page given up as
// uniform since still holds its values as its entry stands for them. The pages changed get new normals. The number
// of samples restored.
function TpvScene3DPlanetVolumeData.UndoJournal(const aID:TpvUInt64):TpvSizeInt;
type TChangedKeys=array of TpvUInt32;
var Journal:PJournal;
    Index,PageX,PageY,PageZ,ColumnX,ColumnY,Level,KeyIndex:TpvInt32;
    OffsetX,OffsetY,OffsetZ,X,Y,Z:TpvInt32;
    PageEntry:TpvUInt32;
    Updated:array of Boolean;
    Entry:PJournalEntry;
    Current,Restored:TSample;
    ChangedKeys:TChangedKeys;
    CountChangedKeys:TpvSizeInt;
    Known:Boolean;
begin
 result:=0;
 Journal:=FindJournal(aID);
 if not assigned(Journal) then begin
  exit;
 end;

 // Backwards, so that a sample the journal changed twice ends where it began
 ChangedKeys:=nil;
 CountChangedKeys:=0;
 for Index:=Journal^.CountEntries-1 downto 0 do begin
  Entry:=@Journal^.Entries[Index];
  KeyToPage(Entry^.Key,PageX,PageY,PageZ);
  ColumnX:=(PageX shl PageShift)+(Entry^.SampleIndex and PageMask);
  ColumnY:=(PageY shl PageShift)+((Entry^.SampleIndex shr PageShift) and PageMask);
  Level:=(PageZ shl PageShift)+(Entry^.SampleIndex shr (PageShift*2));
  GetSample(ColumnX,ColumnY,Level,Current);
  Restored:=Current;
  if Current.Carve=Entry^.After.Carve then begin
   Restored.Carve:=Entry^.Before.Carve;
  end;
  if Current.Fill=Entry^.After.Fill then begin
   Restored.Fill:=Entry^.Before.Fill;
  end;
  if Current.Delta=Entry^.After.Delta then begin
   Restored.Delta:=Entry^.Before.Delta;
  end;
  if (Restored.Carve<>Current.Carve) or (Restored.Fill<>Current.Fill) or (Restored.Delta<>Current.Delta) then begin
   SetSample(ColumnX,ColumnY,Level,Restored);
   inc(result);
   Known:=false;
   for KeyIndex:=0 to CountChangedKeys-1 do begin
    if ChangedKeys[KeyIndex]=Entry^.Key then begin
     Known:=true;
     break;
    end;
   end;
   if not Known then begin
    if length(ChangedKeys)<=CountChangedKeys then begin
     SetLength(ChangedKeys,(CountChangedKeys*2)+16);
    end;
    ChangedKeys[CountChangedKeys]:=Entry^.Key;
    inc(CountChangedKeys);
   end;
  end;
 end;

 // The normals of the pages changed, and of their neighbors, whose border values changed with them
 // All sample writes precede this pass. A page reads only values, so its
 // first visit already computes the final normals. Deduplicate after
 // wrapping to retain the first-visit order of the dirty page list.
 if CountChangedKeys>0 then begin
  SetLength(Updated,fPagePool.fCountSlots);
 end;
 for KeyIndex:=0 to CountChangedKeys-1 do begin
  KeyToPage(ChangedKeys[KeyIndex],PageX,PageY,PageZ);
  //UpdatePageNormalsAround(PageX,PageY,PageZ);
  for OffsetZ:=-1 to 1 do begin
   Z:=PageZ+OffsetZ;
   for OffsetY:=-1 to 1 do begin
    for OffsetX:=-1 to 1 do begin
     WrapColumn((PageX+OffsetX) shl PageShift,(PageY+OffsetY) shl PageShift,fColumnResolution,ColumnX,ColumnY);
     X:=ColumnX shr PageShift;
     Y:=ColumnY shr PageShift;
     PageEntry:=GetEntry(X,Y,Z) and EntryPageMask;
     if (PageEntry>=EntryFirstPage) and not Updated[PageEntry-EntryFirstPage] then begin
      Updated[PageEntry-EntryFirstPage]:=true;
      UpdatePageNormals(X,Y,Z);
     end;
    end;
   end;
  end;
 end;

 ForgetJournal(aID);
end;
}

// Drops the journal of aID without taking anything back
procedure TpvScene3DPlanetVolumeData.ForgetJournal(const aID:TpvUInt64);
var Journal:PJournal;
    JournalIndex:TpvSizeInt;
begin
 Journal:=FindJournal(aID);
 if not assigned(Journal) then begin
  exit;
 end;
 JournalIndex:=(TpvPtrUInt(Journal)-TpvPtrUInt(@fJournals[0])) div SizeOf(TJournal);
 dec(fCountJournals);
 // The journals after it move up, so that the journals stay in the order they were begun in (see ConvertFrom)
 while JournalIndex<fCountJournals do begin
  fJournals[JournalIndex]:=fJournals[JournalIndex+1];
  inc(JournalIndex);
 end;
 fJournals[fCountJournals].Entries:=nil;
end;

// Hands out the keys of the pages changed since the last call, and clears their marks
function TpvScene3DPlanetVolumeData.TakeDirtyKeys(out aKeys:TPageKeys):TpvSizeInt;
var Pages:TDirtyPages;
    Index:TpvSizeInt;
begin
 result:=TakeDirtyPages(Pages);
 aKeys:=nil;
 SetLength(aKeys,result);
 for Index:=0 to result-1 do begin
  aKeys[Index]:=Pages[Index].Key;
 end;
end;

// Hands out the pages changed since the last call with their entries, and whether the GPU needs the data of each,
// and clears their marks
function TpvScene3DPlanetVolumeData.TakeDirtyPages(out aPages:TDirtyPages):TpvSizeInt;
var Index,PageX,PageY,PageZ:TpvInt32;
    Entry:PpvUInt32;
    DirtyPage:PDirtyPage;
begin
 result:=fCountDirtyKeys;
 aPages:=nil;
 SetLength(aPages,fCountDirtyKeys);
 for Index:=0 to fCountDirtyKeys-1 do begin
  DirtyPage:=@aPages[Index];
  DirtyPage^.Key:=fDirtyKeys[Index];
  KeyToPage(fDirtyKeys[Index],PageX,PageY,PageZ);
  Entry:=GetEntryPointer(PageX,PageY,PageZ,false);
  if assigned(Entry) then begin
   DirtyPage^.Entry:=Entry^ and not EntryFlagsMask;
   DirtyPage^.WithData:=((Entry^ and EntryFlagDataDirty)<>0) and ((Entry^ and EntryPageMask)>=EntryFirstPage);
   Entry^:=Entry^ and not EntryFlagsMask;
  end else begin
   DirtyPage^.Entry:=EntryUntouched;
   DirtyPage^.WithData:=false;
  end;
 end;
 fCountDirtyKeys:=0;
end;

// A stored page at these coordinates whose data the GPU makes itself, for a stroke the GPU runs: an existing page
// is returned as it is; a new one gets its slot and entry, is noted for the GPU without its data and with the entry
// it replaces, so that the GPU initializes it from that, from the height map and from the blend map. The copy here
// starts the same way from what the planet tells, until the data of the GPU comes back. Nil outside of the volume and
// where the pool is at its limit.
function TpvScene3DPlanetVolumeData.AcquirePageForGPU(const aPageX,aPageY,aPageZ:TpvInt32):PPage;
var Entry:PpvUInt32;
    Slot,Previous,Source:TpvUInt32;
    Table:PTileTable;
    Block:PColumnBlock;
    GPUInitialization:PGPUInitialization;
begin

 // Nothing outside of the grid
 if (aPageX<0) or (aPageY<0) or (aPageZ<0) or
    (aPageX>=fPagesPerAxis) or (aPageY>=fPagesPerAxis) or (aPageZ>=fPageLayers) then begin
  result:=nil;
  exit;
 end;

 // A page stored already
 Entry:=GetEntryPointer(aPageX,aPageY,aPageZ,false);
 if assigned(Entry) and ((Entry^ and EntryPageMask)>=EntryFirstPage) then begin
  result:=GetSlotPage((Entry^ and EntryPageMask)-EntryFirstPage);
  exit;
 end;

 // A detached base has no GPU slot to copy yet. Upload the first page with its data.
 Block:=ColumnBlock(aPageX,aPageY);
 if assigned(Block) and (not assigned(Block^.First)) and (length(Block^.Detached)>0) then begin
  result:=AcquirePage(aPageX,aPageY,aPageZ,true);
  exit;
 end;

 // A new page, initialized by the GPU; the room in the lists first, and the slot given back where the copy here raises
 // (no memory, the height or material callback), with the entry as it was
 ReserveMaking(1,true);
 if not fPagePool.Allocate(Slot) then begin
  result:=nil;
  exit;
 end;
 try
  EnsureGPUInitializationSlot(Slot);
  Entry:=GetEntryPointer(aPageX,aPageY,aPageZ,true);
  Previous:=Entry^ and EntryPageMask;
  result:=GetSlotPage(Slot);
  InitializePage(result,aPageX,aPageY,aPageZ,Previous);
  // The same source the copy here took, for the GPU
  ColumnSourcePage(aPageX,aPageY,Source);
 except
  fPagePool.Release(Slot);
  raise;
 end;
 if fTransactionActive then begin
  NoteEntry(PageKey(aPageX,aPageY,aPageZ),Entry^);
  NoteMade(PageKey(aPageX,aPageY,aPageZ),Slot);
 end;
 Entry^:=(Entry^ and EntryFlagsMask) or (Slot+EntryFirstPage);
 Table:=GetTileTable(aPageX,aPageY,false);
 inc(Table^.CountPages);
 inc(fCountPages);
 RegisterPage(aPageX,aPageY,aPageZ,result);
 MarkDirty(Entry,PageKey(aPageX,aPageY,aPageZ),false);
 GPUInitialization:=@fGPUInitializations[fCountGPUInitializations];
 GPUInitialization^.Key:=PageKey(aPageX,aPageY,aPageZ);
 GPUInitialization^.Slot:=Slot;
 GPUInitialization^.Previous:=Previous;
 GPUInitialization^.Source:=Source;
 inc(fCountGPUInitializations);
 NoteGPUInitializationSlot(Slot);

end;

// Hands out the pages the GPU is to initialize since the last call
function TpvScene3DPlanetVolumeData.TakeGPUInitializations(out aInitializations:TGPUInitializations):TpvSizeInt;
var Index:TpvSizeInt;
begin
 result:=fCountGPUInitializations;
 aInitializations:=Copy(fGPUInitializations,0,fCountGPUInitializations);
 for Index:=0 to fCountGPUInitializations-1 do begin
  ForgetGPUInitializationSlot(fGPUInitializations[Index].Slot);
 end;
 // Keep the original array on the first take only. New pages must not overwrite the prefix needed on rollback.
 if fTransactionActive and (fTransactionCountGPUInitializations>0) and (not assigned(fTransactionGPUInitializations)) then begin
  fTransactionGPUInitializations:=fGPUInitializations;
  fGPUInitializations:=nil;
 end;
 fCountGPUInitializations:=0;
end;

// Takes the data of a stored page as the GPU has it, without noting it as changed; the color page stays the one of
// this side. False where there is no stored page at these coordinates (given up since).
function TpvScene3DPlanetVolumeData.ReplacePageData(const aPageX,aPageY,aPageZ:TpvInt32;const aPage:TPage):Boolean;
var Page:PPage;
    ColorPage:TpvUInt32;
begin
 Page:=FindPage(aPageX,aPageY,aPageZ);
 result:=assigned(Page);
 if result then begin
  // As it was, for a rollback of an open transaction
  if fTransactionActive then begin
   NotePage(aPageX,aPageY,aPageZ);
  end;
  ColorPage:=Page^.ColorPage;
  Page^:=aPage;
  Page^.ColorPage:=ColorPage;
  NoteSyncKey(PageKey(aPageX,aPageY,aPageZ));
 end;
end;

// Hands out the tiles whose table was created since the last call
function TpvScene3DPlanetVolumeData.TakeDirtyTiles(out aTiles:TTileIndices):TpvSizeInt;
begin
 result:=fCountDirtyTiles;
 aTiles:=Copy(fDirtyTiles,0,fCountDirtyTiles);
 fCountDirtyTiles:=0;
end;

// The next frame, for the slots waiting to be handed out again
procedure TpvScene3DPlanetVolumeData.AdvanceFrame;
begin
 fPagePool.AdvanceFrame;
 fColorPagePool.AdvanceFrame;
end;

// Whether there is anything at all: a page, a uniform entry or a journal
function TpvScene3DPlanetVolumeData.HasContent:Boolean;
begin
 result:=(fCountJournals>0) or HasGeometry;
end;

// Whether there is any ground of its own, which is meshed: a page or a uniform entry (a journal alone is none, its
// changes were all taken back)
function TpvScene3DPlanetVolumeData.HasGeometry:Boolean;
var TileIndex,EntryIndex:TpvSizeInt;
    Table:PTileTable;
begin
 result:=fCountPages>0;
 if not result then begin
  for TileIndex:=0 to length(fTileTables)-1 do begin
   Table:=fTileTables[TileIndex];
   if assigned(Table) then begin
    for EntryIndex:=0 to fEntriesPerTile-1 do begin
     if (Table^.Entries[EntryIndex] and EntryPageMask)<>EntryUntouched then begin
      result:=true;
      exit;
     end;
    end;
   end;
  end;
 end;
end;

// Forgets all volume: tables, pages, color pages, journals
procedure TpvScene3DPlanetVolumeData.Clear;
var Index:TpvSizeInt;
begin
 fPendingBases:=nil;
 fCountPendingBases:=0;
 fPendingExceptions:=nil;
 fCountPendingExceptions:=0;
 fNeedsColumnBases:=false;
 fLoadingPages:=false;
 for Index:=0 to length(fTileTables)-1 do begin
  if assigned(fTileTables[Index]) then begin
   System.Finalize(fTileTables[Index]^);
   FreeMem(fTileTables[Index]);
   fTileTables[Index]:=nil;
  end;
 end;
 if assigned(fPagePool) then begin
  fPagePool.Clear;
 end;
 if assigned(fColorPagePool) then begin
  fColorPagePool.Clear;
 end;
 fCountPages:=0;
 fDirtyKeys:=nil;
 fCountDirtyKeys:=0;
 fDirtyTiles:=nil;
 fCountDirtyTiles:=0;
 fGPUInitializations:=nil;
 fCountGPUInitializations:=0;
 fGPUInitializationSlotCounts:=nil;
 for Index:=0 to fCountJournals-1 do begin
  fJournals[Index].Entries:=nil;
 end;
 fJournals:=nil;
 fCountJournals:=0;
 inc(fClearCount);
 // Everything may differ from what was compared before
 fSyncKeys:=nil;
 fCountSyncKeys:=0;
 fSyncAll:=true;
end;

// The same header as SaveToStream for a grid with no entries or journals. An empty network snapshot
// still needs the ordinary header even if the planet never made a volume.
class procedure TpvScene3DPlanetVolumeData.SaveEmptyToStream(const aStream:TStream;const aVersion:TpvUInt32;const aColumnResolution,aCountLevels:TpvInt32;
                                                           const aBottomRadius,aTopRadius:TpvDouble);
var Header:TVolumeStreamHeader;
begin
 FillChar(Header,SizeOf(Header),#0);
 Header.Signature:=StreamSignature;
 Header.Reserved:=StreamColumnBases;
 Header.Version:=aVersion;
 Header.ColumnResolution:=aColumnResolution;
 Header.CountLevels:=aCountLevels;
 Header.PageSize:=PageSize;
 Header.LevelHeight:=(aTopRadius-aBottomRadius)/(aCountLevels-1);
 Header.BottomRadius:=aBottomRadius;
 Header.TopRadius:=aTopRadius;
 aStream.WriteBuffer(Header,SizeOf(Header));
end;

procedure ReadVolumeStreamHeader(const aStream:TStream;out aHeader:TVolumeStreamHeader);
var Position:TpvInt64;
begin
 Position:=aStream.Position;
 try
  aStream.Position:=0;
  aStream.ReadBuffer(aHeader,SizeOf(aHeader));
 finally
  aStream.Position:=Position;
 end;
end;

// An empty grid. The owner must also check the history where the header announces one.
class function TpvScene3DPlanetVolumeData.IsEmptyGrid(const aStream:TStream;const aTileMapResolution:TpvInt32;out aHistoryOffset:TpvSizeInt):Boolean;
var Header:TVolumeStreamHeader;
begin
 aHistoryOffset:=0;
 result:=aStream.Size>=SizeOf(Header);
 if result then begin
  ReadVolumeStreamHeader(aStream,Header);
  result:=CompareMem(@Header.Signature,@StreamSignature,SizeOf(TVolumeStreamSignature)) and
          (Header.Version<=StreamVersion) and (Header.PageSize=PageSize) and
          ((Header.Reserved=StreamColumnBases) or (Header.Reserved=0)) and (Header.Reserved2=0) and
          (Header.CountEntries=0) and (Header.CountJournals=0) and (Header.CountPieces=0) and
          (Header.ColumnResolution>=PageSize) and ((Header.ColumnResolution and PageMask)=0) and
          (aTileMapResolution>0) and (((Header.ColumnResolution shr PageShift) mod aTileMapResolution)=0) and
          (Header.CountLevels>=2) and (Header.TopRadius>Header.BottomRadius);
  if result then begin
   if Header.Version=StreamVersionWithHistory then begin
    aHistoryOffset:=SizeOf(Header);
   end else begin
    result:=aStream.Size=SizeOf(Header);
   end;
  end;
 end;
end;

// The grid of the volume saved alongside the water, which may differ from the runtime grid.
class procedure TpvScene3DPlanetVolumeData.ReadStreamGrid(const aStream:TStream;out aColumnResolution,aCountLevels:TpvUInt32;out aLevelHeight:TpvDouble);
var Header:TVolumeStreamHeader;
begin
 ReadVolumeStreamHeader(aStream,Header);
 aColumnResolution:=Header.ColumnResolution;
 aCountLevels:=Header.CountLevels;
 aLevelHeight:=(Header.TopRadius-Header.BottomRadius)/(aCountLevels-1);
end;

// Writes the volume: a head with the grid, then each table entry that is not untouched, tile by tile, with its page
// and color page where it has them, then the journals. The order follows the grid, not the slots, so that the same
// volume always writes the same bytes. Pieces in flight have their place in the head; there are none yet.
procedure TpvScene3DPlanetVolumeData.SaveToStream(const aStream:TStream;const aVersion:TpvUInt32);
var Header:TVolumeStreamHeader;
    StreamEntry:TVolumeStreamEntry;
    TileIndex,EntryIndex,LocalX,LocalY,LocalZ:TpvSizeInt;
    Table:PTileTable;
    Value:TpvUInt32;
    JournalIndex:TpvSizeInt;
    Journal:PJournal;
    CountEntries:TpvUInt32;
    ID:TpvUInt64;
    Page:TPage;
    ColorPage:PColorPage;
    Written,Piece:TpvSizeInt;
begin

 // An old uniform block cannot be saved as current until its original maps are available.
 if fNeedsColumnBases then begin
  raise EpvScene3DPlanetVolume.Create('Planet volume ground maps are not yet available');
 end;

 // The number of entries to write
 CountEntries:=0;
 FillChar(Header,SizeOf(TVolumeStreamHeader),#0);
 for TileIndex:=0 to length(fTileTables)-1 do begin
  Table:=fTileTables[TileIndex];
  if assigned(Table) then begin
   for EntryIndex:=0 to length(Table^.Columns)-1 do begin
    if not assigned(Table^.Columns[EntryIndex].First) and (length(Table^.Columns[EntryIndex].Detached)>0) then begin
     inc(Header.Reserved2);
    end;
   end;
   for EntryIndex:=0 to fEntriesPerTile-1 do begin
    if (Table^.Entries[EntryIndex] and EntryPageMask)<>EntryUntouched then begin
     inc(CountEntries);
    end;
   end;
  end;
 end;

 // The head
 //FillChar(Header,SizeOf(TVolumeStreamHeader),#0);
 Header.Signature:=StreamSignature;
 Header.Reserved:=StreamColumnBases;
//Header.Version:=StreamVersion;
 Header.Version:=aVersion;
 Header.ColumnResolution:=fColumnResolution;
 Header.CountLevels:=fCountLevels;
 Header.PageSize:=PageSize;
 Header.LevelHeight:=fLevelHeight;
 Header.BottomRadius:=fBottomRadius;
 Header.TopRadius:=fTopRadius;
 Header.CountEntries:=CountEntries;
 if TpvUInt64(fCountJournals)>TpvUInt64(High(TpvUInt32)) then begin
  raise EpvScene3DPlanetVolume.Create('Planet volume with too many journals to be saved');
 end;
 Header.CountJournals:=fCountJournals;
 Header.CountPieces:=0;
 aStream.WriteBuffer(Header,SizeOf(TVolumeStreamHeader));

 // The entries, each stored page right behind its entry and its color page behind it; the color page field of the
 // page is written as zero, as slots mean nothing outside of this volume
 for TileIndex:=0 to length(fTileTables)-1 do begin
  Table:=fTileTables[TileIndex];
  if assigned(Table) then begin
   for EntryIndex:=0 to fEntriesPerTile-1 do begin
    Value:=Table^.Entries[EntryIndex] and EntryPageMask;
    if Value<>EntryUntouched then begin
     LocalX:=EntryIndex mod fPagesPerTileAxis;
     LocalY:=(EntryIndex div fPagesPerTileAxis) mod fPagesPerTileAxis;
     LocalZ:=EntryIndex div (fPagesPerTileAxis*fPagesPerTileAxis);
     StreamEntry.PageX:=((TileIndex mod fTileMapResolution)*fPagesPerTileAxis)+LocalX;
     StreamEntry.PageY:=((TileIndex div fTileMapResolution)*fPagesPerTileAxis)+LocalY;
     StreamEntry.PageZ:=LocalZ;
     if Value>=EntryFirstPage then begin
      Page:=GetSlotPage(Value-EntryFirstPage)^;
      ColorPage:=FindColorPage(@Page);
      if assigned(ColorPage) then begin
       StreamEntry.Kind:=StreamKindPageWithColor;
      end else begin
       StreamEntry.Kind:=StreamKindPage;
      end;
      Page.ColorPage:=0;
      aStream.WriteBuffer(StreamEntry,SizeOf(TVolumeStreamEntry));
      aStream.WriteBuffer(Page,SizeOf(TPage));
      if assigned(ColorPage) then begin
       aStream.WriteBuffer(ColorPage^,SizeOf(TColorPage));
      end;
     end else begin
      StreamEntry.Kind:=Value;
      aStream.WriteBuffer(StreamEntry,SizeOf(TVolumeStreamEntry));
     end;
    end;
   end;
  end;
 end;

 // The journals, each count checked before it is narrowed to 32 bits, the entries written in pieces
 for JournalIndex:=0 to fCountJournals-1 do begin
  Journal:=@fJournals[JournalIndex];
  ID:=Journal^.ID;
  if TpvUInt64(Journal^.CountEntries)>TpvUInt64(High(TpvUInt32)) then begin
   raise EpvScene3DPlanetVolume.Create('Planet volume journal too large to be saved');
  end;
  CountEntries:=Journal^.CountEntries;
  aStream.WriteBuffer(ID,SizeOf(TpvUInt64));
  aStream.WriteBuffer(CountEntries,SizeOf(TpvUInt32));
  Written:=0;
  while Written<Journal^.CountEntries do begin
   Piece:=Min(Journal^.CountEntries-Written,65536);
   aStream.WriteBuffer(Journal^.Entries[Written],Piece*SizeOf(TJournalEntry));
   inc(Written,Piece);
  end;
 end;

 // Directly written uniform entries can have a base without an allocated page.
 if Header.Reserved2>0 then begin
  for TileIndex:=0 to length(fTileTables)-1 do begin
   Table:=fTileTables[TileIndex];
   if assigned(Table) then begin
    for EntryIndex:=0 to length(Table^.Columns)-1 do begin
     if not assigned(Table^.Columns[EntryIndex].First) and (length(Table^.Columns[EntryIndex].Detached)>0) then begin
      aStream.WriteBuffer(Table^.Columns[EntryIndex].Detached[0],SizeOf(TColumnBasis));
     end;
    end;
   end;
  end;
 end;

end;

// Reads the entries and the journals of saved data made for this very grid, behind its head
procedure TpvScene3DPlanetVolumeData.LoadNative(const aStream:TStream;const aCountEntries,aCountJournals:TpvUInt32);
var StreamEntry:TVolumeStreamEntry;
    Index:TpvUInt32;
    Page:PPage;
    ColorPage:PColorPage;
    JournalIndex:TpvUInt32;
    Journal:PJournal;
    ID:TpvUInt64;
    CountEntries:TpvUInt32;
    EntryIndex,Piece:TpvSizeInt;
begin

 // The entries and their pages
 fLoadingPages:=true;
 for Index:=1 to aCountEntries do begin
  aStream.ReadBuffer(StreamEntry,SizeOf(TVolumeStreamEntry));
  case StreamEntry.Kind of
   StreamKindPage,StreamKindPageWithColor:begin
    Page:=AcquirePage(StreamEntry.PageX,StreamEntry.PageY,StreamEntry.PageZ,true);
    if not assigned(Page) then begin
     raise EpvScene3DPlanetVolume.Create('Planet volume page outside of the grid or beyond the page limit');
    end;
    aStream.ReadBuffer(Page^,SizeOf(TPage));
    Page^.ColorPage:=ColorPageNone;
    if StreamEntry.Kind=StreamKindPageWithColor then begin
     ColorPage:=AcquireColorPage(StreamEntry.PageX,StreamEntry.PageY,StreamEntry.PageZ);
     if not assigned(ColorPage) then begin
      raise EpvScene3DPlanetVolume.Create('Planet volume color page beyond the page limit');
     end;
     aStream.ReadBuffer(ColorPage^,SizeOf(TColorPage));
    end;
   end;
   EntryAir,EntryEarth:begin
    //SetUniform(StreamEntry.PageX,StreamEntry.PageY,StreamEntry.PageZ,StreamEntry.Kind);
    SetUniformEntry(StreamEntry.PageX,StreamEntry.PageY,StreamEntry.PageZ,StreamEntry.Kind);
   end;
   else begin
    raise EpvScene3DPlanetVolume.Create('Planet volume entry of an unknown kind');
   end;
  end;
 end;

 // The journals
 fLoadingPages:=false;
 for JournalIndex:=1 to aCountJournals do begin
  aStream.ReadBuffer(ID,SizeOf(TpvUInt64));
  aStream.ReadBuffer(CountEntries,SizeOf(TpvUInt32));
  // No more entries than the rest of the data can hold, before anything is allocated for them
  if (TpvInt64(CountEntries)*SizeOf(TJournalEntry))>(aStream.Size-aStream.Position) then begin
   raise EpvScene3DPlanetVolume.Create('Planet volume journal longer than its data');
  end;
  // And no more than an array can hold on this platform (32 bit too), in count and in bytes
  if (TpvUInt64(CountEntries)>TpvUInt64(High(TpvSizeInt))) or
     ((TpvUInt64(CountEntries)*SizeOf(TJournalEntry))>TpvUInt64(High(TpvSizeInt))) then begin
   raise EpvScene3DPlanetVolume.Create('Planet volume journal too large for this platform');
  end;
  if length(fJournals)<=fCountJournals then begin
   SetLength(fJournals,(fCountJournals*2)+16);
  end;
  Journal:=@fJournals[fCountJournals];
  inc(fCountJournals);
  Journal^.ID:=ID;
  Journal^.Entries:=nil;
  SetLength(Journal^.Entries,CountEntries);
  Journal^.CountEntries:=CountEntries;
  // Read in pieces, so that no single read is larger than a stream takes at once on any platform
  EntryIndex:=0;
  while EntryIndex<TpvSizeInt(CountEntries) do begin
   Piece:=Min(TpvSizeInt(CountEntries)-EntryIndex,65536);
   aStream.ReadBuffer(Journal^.Entries[EntryIndex],Piece*SizeOf(TJournalEntry));
   inc(EntryIndex,Piece);
  end;
  // Every entry names a sample of this grid, so that an undo of it never reaches beyond the grid or a page
  for EntryIndex:=0 to TpvSizeInt(CountEntries)-1 do begin
   if not ValidJournalPlace(Journal^.Entries[EntryIndex].Key,Journal^.Entries[EntryIndex].SampleIndex) then begin
    raise EpvScene3DPlanetVolume.Create('Planet volume journal entry outside of the grid');
   end;
  end;
 end;

end;

// Takes the content of another volume of any grid into this one, converted onto this grid (see ConvertFrom), as
// volumes of other sources are brought in; everything held before is gone, and every page counts as changed for the
// GPU, as after LoadFromStream. aSourceLastColumnInset says where the last column and row of the source lie (half a
// column inwards in a grid of this unit, none for grids that put every column at its index). aKeepSourceHeights keeps
// the ground heights of the source in the pages (for a source whose ground is not the one of this planet, as a
// reference brought in), otherwise the pages take the own ground of this grid. Where the conversion fails this volume
// is left empty, not half filled.
procedure TpvScene3DPlanetVolumeData.LoadFrom(const aSource:TpvScene3DPlanetVolumeData;const aSourceLastColumnInset:TpvDouble;
                                              const aKeepSourceHeights:Boolean);
begin
 if not assigned(aSource) then begin
  raise EpvScene3DPlanetVolume.Create('No planet volume to take');
 end;
 if aSource=self then begin
  raise EpvScene3DPlanetVolume.Create('A planet volume cannot take itself');
 end;
 Clear;
 try
  ConvertFrom(aSource,aSourceLastColumnInset,aKeepSourceHeights);
 except
  Clear;
  raise;
 end;
end;

// Locate the history without allocating a second grid or needing either of the ground maps.
class function TpvScene3DPlanetVolumeData.SeekHistory(const aStream:TStream):Boolean;
var Header:TVolumeStreamHeader;
    Entry:TVolumeStreamEntry;
    Index,Count:TpvUInt32;
    Size:TpvInt64;

 procedure Skip(const aBytes:TpvInt64);
 begin
  if aBytes>(Size-aStream.Position) then begin
   raise EpvScene3DPlanetVolume.Create('Truncated planet volume before its history');
  end;
  aStream.Seek(aBytes,soCurrent);
 end;

begin
 Size:=aStream.Size;
 aStream.ReadBuffer(Header,SizeOf(TVolumeStreamHeader));
 if (not CompareMem(@Header.Signature,@StreamSignature,SizeOf(TVolumeStreamSignature))) or
    (Header.Version>StreamVersion) or (Header.PageSize<>PageSize) or (Header.CountPieces<>0) or
    ((Header.Reserved<>StreamColumnBases) and ((Header.Reserved<>0) or (Header.Reserved2<>0))) then begin
  raise EpvScene3DPlanetVolume.Create('Invalid or unsupported planet volume header');
 end;
 for Index:=1 to Header.CountEntries do begin
  aStream.ReadBuffer(Entry,SizeOf(TVolumeStreamEntry));
  case Entry.Kind of
   StreamKindPage:begin
    Skip(SizeOf(TPage));
   end;
   StreamKindPageWithColor:begin
    Skip(SizeOf(TPage)+SizeOf(TColorPage));
   end;
   EntryAir,EntryEarth:begin
    // Uniform entries have no page payload.
   end;
   else begin
    raise EpvScene3DPlanetVolume.Create('Planet volume entry of an unknown kind');
   end;
  end;
 end;
 for Index:=1 to Header.CountJournals do begin
  Skip(SizeOf(TpvUInt64));
  aStream.ReadBuffer(Count,SizeOf(TpvUInt32));
  Skip(TpvInt64(Count)*SizeOf(TJournalEntry));
 end;
 Skip(TpvInt64(Header.Reserved2)*SizeOf(TColumnBasis));
 result:=Header.Version>=StreamVersionWithHistory;
end;

// Whether a saved volume at the position of aStream is of another grid than this one, so that LoadFromStream would
// convert it; the position stays. False where it is no saved volume this version can read (LoadFromStream tells
// why, right away).
function TpvScene3DPlanetVolumeData.StreamNeedsConversion(const aStream:TStream):Boolean;
var Header:TVolumeStreamHeader;
    Position:TpvInt64;
begin
 result:=false;
 Position:=aStream.Position;
 try
  if (aStream.Size-Position)<SizeOf(TVolumeStreamHeader) then begin
   exit;
  end;
  aStream.ReadBuffer(Header,SizeOf(TVolumeStreamHeader));
  if CompareMem(@Header.Signature,@StreamSignature,SizeOf(TVolumeStreamSignature)) and
     (Header.Version<=StreamVersion) and
     (Header.PageSize=PageSize) and
     (Header.CountPieces=0) then begin
   result:=(TpvInt32(Header.ColumnResolution)<>fColumnResolution) or
           (TpvInt32(Header.CountLevels)<>fCountLevels) or
           (Header.BottomRadius<>fBottomRadius) or
           (Header.TopRadius<>fTopRadius);
  end;
 finally
  aStream.Position:=Position;
 end;
end;

// Reads a volume written by SaveToStream into this one; everything held before is gone, and every page counts as
// changed for the GPU. Saved data of another grid (another column resolution, other levels or other radii) is
// converted onto this grid, see ConvertFrom.
procedure TpvScene3DPlanetVolumeData.LoadFromStream(const aStream:TStream;const aDeferBases:Boolean);
var Header:TVolumeStreamHeader;
    Source:TpvScene3DPlanetVolumeData;

 procedure LoadBases(const aData:TpvScene3DPlanetVolumeData;const aDefer:Boolean);
 var Index:TpvUInt32;
     PageX,PageY,PageZ:TpvInt32;
     Basis:TColumnBasis;
     Block:PColumnBlock;
 begin
  if Header.Reserved=StreamColumnBases then begin
   for Index:=1 to Header.Reserved2 do begin
    aStream.ReadBuffer(Basis,SizeOf(TColumnBasis));
    aData.KeyToPage(Basis.Key,PageX,PageY,PageZ);
    if (PageX>=aData.fPagesPerAxis) or (PageY>=aData.fPagesPerAxis) or
       (PageZ<>0) or (Basis.Valid<>High(TpvUInt64)) then begin
     raise EpvScene3DPlanetVolume.Create('Invalid uniform planet volume ground block');
    end;
    Block:=aData.ColumnBlock(PageX,PageY);
    if (not assigned(Block)) or assigned(Block^.First) or (length(Block^.Detached)>0) or
       (aData.ColumnCoverage(PageX,PageY)<>Basis.Valid) then begin
     raise EpvScene3DPlanetVolume.Create('Unexpected uniform planet volume ground block');
    end;
    aData.SetBasis(PageX,PageY,Basis,true);
   end;
  end;
  aData.InitializeBases(Header.Reserved=StreamColumnBases);
  if (Header.Reserved<>StreamColumnBases) and not aDefer then begin
   aData.KeepColumnBases;
  end;
 end;

begin

 // The head
 aStream.ReadBuffer(Header,SizeOf(TVolumeStreamHeader));
 if not CompareMem(@Header.Signature,@StreamSignature,SizeOf(TVolumeStreamSignature)) then begin
  raise EpvScene3DPlanetVolume.Create('Not a planet volume');
 end;
 if Header.Version>StreamVersion then begin
  raise EpvScene3DPlanetVolume.Create('Planet volume of a newer version');
 end;
 if Header.PageSize<>PageSize then begin
  raise EpvScene3DPlanetVolume.Create('Planet volume of another page size');
 end;
 if Header.CountPieces<>0 then begin
  raise EpvScene3DPlanetVolume.Create('Planet volume with pieces in flight, which this version cannot read');
 end;
 if (Header.Reserved<>StreamColumnBases) and ((Header.Reserved<>0) or (Header.Reserved2<>0)) then begin
  raise EpvScene3DPlanetVolume.Create('Unknown planet volume ground format');
 end;

 Clear;
 fLoadedStreamVersion:=Header.Version;

 // The same grid as it is, another one converted; where that fails this volume is left empty, not half filled
 try
  if (TpvInt32(Header.ColumnResolution)=fColumnResolution) and
     (TpvInt32(Header.CountLevels)=fCountLevels) and
     (Header.BottomRadius=fBottomRadius) and
     (Header.TopRadius=fTopRadius) then begin
   LoadNative(aStream,Header.CountEntries,Header.CountJournals);
   LoadBases(self,aDeferBases);
  end else begin
   Source:=TpvScene3DPlanetVolumeData.Create(Header.ColumnResolution,
                                             Header.CountLevels,
                                             fTileMapResolution,
                                             Header.BottomRadius,
                                             Header.TopRadius);
   try
    Source.MaximumPages:=High(TpvInt32);
    Source.OnColumnHeight:=fOnColumnHeight;
    Source.OnColumnMaterial:=fOnColumnMaterial;
    Source.LoadNative(aStream,Header.CountEntries,Header.CountJournals);
    LoadBases(Source,false);
    ConvertFrom(Source,LastColumnInset,false);
   finally
    FreeAndNil(Source);
   end;
  end;
  // The format flag is independent of whether the outer stream includes history.
  {if Header.Version<StreamVersion then begin
   KeepColumnBases;
  end;}
 except
  Clear;
  raise;
 end;

end;

function TpvScene3DPlanetVolumeData.NeedsColumnBases:Boolean;
begin
 result:=fNeedsColumnBases;
end;

// A column of pages of an older state with uniform entries only (no stored page, so no ground heights and materials of
// its own, which compaction gave up then) gets one stored page at its lowest such entry, with the heights and the
// materials of the maps loaded with it, so that later changes of the maps no longer move it (see ColumnKeepsPage)
procedure TpvScene3DPlanetVolumeData.KeepColumnBases;
var TileIndex,LocalX,LocalY,PageZ,FirstUniform:TpvInt32;
    Table:PTileTable;
    Entry:TpvUInt32;
    HasPage:Boolean;
begin
 for TileIndex:=0 to length(fTileTables)-1 do begin
  Table:=fTileTables[TileIndex];
  if not assigned(Table) then begin
   continue;
  end;
  for LocalY:=0 to fPagesPerTileAxis-1 do begin
   for LocalX:=0 to fPagesPerTileAxis-1 do begin
    HasPage:=false;
    FirstUniform:=-1;
    for PageZ:=0 to fPageLayers-1 do begin
     Entry:=Table^.Entries[(((PageZ*fPagesPerTileAxis)+LocalY)*fPagesPerTileAxis)+LocalX] and EntryPageMask;
     if Entry>=EntryFirstPage then begin
      HasPage:=true;
      break;
     end else if (Entry<>EntryUntouched) and (FirstUniform<0) then begin
      FirstUniform:=PageZ;
     end;
    end;
    if (not HasPage) and (FirstUniform>=0) then begin
     if not assigned(AcquirePage(((TileIndex mod fTileMapResolution)*fPagesPerTileAxis)+LocalX,
                                 ((TileIndex div fTileMapResolution)*fPagesPerTileAxis)+LocalY,
                                 FirstUniform,
                                 false)) then begin
      raise EpvScene3DPlanetVolume.Create('Planet volume ground block beyond the page limit');
     end;
    end;
   end;
  end;
 end;
 fNeedsColumnBases:=false;
end;

// Fills this empty volume from one of another grid. The samples of both grids are put by where they lie, not by their
// indices: the last column and row of a grid lie aSourceLastColumnInset (of this grid always half) of a column inwards
// of the place their index gives, and beyond them the lookup goes on over the fold to the mirrored column. The
// distance fields are resampled trilinearly, which on a finer grid gives smooth surfaces rather than steps, and on a
// coarser grid takes every other sample. A Carve or Fill value never written counts as the band outside of the
// surface while interpolated, and stays never written where all of its corners are; Carve and Fill are clamped to the
// band of this grid. The correction is then taken anew, so that each sample composes the value of the field of the
// parts of the source there (see MixParts; at a sample of the source its value, whatever the bands), where that value
// or the composition without the correction lies within the band of this grid or both differ in sign. The ground
// heights of the pages are the own ones of this grid (as a page made anew later takes them), or with
// aKeepSourceHeights interpolated from those the corners were composed with; the materials and colors are taken from
// the nearest sample. The journals are converted with them: a sample of this grid enters a journal where any of its
// corners is in it, with the after value converted the same way from the state of the source with the journals after
// it taken back and the before value from that with this journal taken back too (as UndoJournal takes it back,
// backwards over its entries, a field only where it still holds what the entry made of it). For the last journal the
// after values are those of this grid, so that taking it back still finds where nobody changed anything since; taking
// the journals back from the last to the first gives what taking them back in the source and converting then gives.
// In another order a sample whose lookup two journals reach keeps the fields the later one still holds.
procedure TpvScene3DPlanetVolumeData.ConvertFrom(const aSource:TpvScene3DPlanetVolumeData;const aSourceLastColumnInset:TpvDouble;
                                                 const aKeepSourceHeights:Boolean);
type // The global sample numbers of a journal of the source and the index of each in the journal, sorted by number
     TJournalSampleNumbers=array of TpvUInt64;
     TJournalSampleIndices=array of TpvSizeInt;
     // The samples of a journal of the source taken back, by their place in its sorted sample numbers without
     // repeats, and that place for each entry of the journal
     TJournalUndoneSamples=array of TSample;
     TJournalUniqueIndices=array of TpvSizeInt;
     // The samples one journal of the source takes back, its sample numbers sorted without repeats
     TJournalUndoneLayer=record
      Numbers:TJournalSampleNumbers;
      Samples:TJournalUndoneSamples;
      Count:TpvSizeInt;
     end;
     PJournalUndoneLayer=^TJournalUndoneLayer;
     TJournalUndoneLayers=array of TJournalUndoneLayer;
     // Bits per page of this grid
     TPageBits=array of TpvUInt32;
     // The eight corners of a trilinear lookup
     TCornerSamples=array[0..7] of TSample;
     TCornerWeights=array[0..7] of TpvDouble;
     TCornerValues=array[0..7] of TpvInt16;
var Visited:TPageBits;
    TileIndex,EntryIndex,LocalX,LocalY,LocalZ:TpvSizeInt;
    Table:PTileTable;
    SourcePageX,SourcePageY,SourcePageZ,PageX,PageY,PageZ:TpvInt32;
    ColumnScale,SourceColumnX,SourceColumnY,SourceLevel:TpvDouble;
    CornerFractionX,CornerFractionY,CornerFractionZ:TpvDouble; // of the last lookup, see Corners
    LastSourceColumn,EdgeIndex,EdgeSide,MirrorX,MirrorY:TpvInt32;
    JournalIndex:TpvSizeInt;
    Journal:PJournal;
    Numbers:TJournalSampleNumbers;
    Indices:TJournalSampleIndices;
    KeptKeys:TPageKeys;
    CountKept:TpvSizeInt;
    PasMPInstance:TPasMP;
    UndoneLayers:TJournalUndoneLayers;
    CountUndoneLayers:TpvSizeInt;

 // The level of the source at the radius of a level of this grid
 function SourceLevelOf(const aLevel:TpvInt32):TpvDouble;
 begin
  result:=(LevelRadius(aLevel)-aSource.fBottomRadius)/aSource.fLevelHeight;
 end;

 // The level of this grid at the radius of a level of the source
 function LevelOfSource(const aSourceLevel:TpvDouble):TpvDouble;
 begin
  result:=((aSource.fBottomRadius+(aSourceLevel*aSource.fLevelHeight))-fBottomRadius)/fLevelHeight;
 end;

 // The global number of a sample of the source
 function SampleNumber(const aColumnX,aColumnY,aLevel:TpvInt32):TpvUInt64;
 var ColumnX,ColumnY:TpvInt32;
 begin
  WrapColumn(aColumnX,aColumnY,aSource.fColumnResolution,ColumnX,ColumnY);
  result:=(((TpvUInt64(Min(Max(aLevel,0),aSource.fCountLevels-1))*TpvUInt64(aSource.fColumnResolution))+
            TpvUInt64(ColumnY))*TpvUInt64(aSource.fColumnResolution))+TpvUInt64(ColumnX);
 end;

 // Sorts the sample numbers of a journal with their indices (heap sort, as journals may be large)
 procedure SortNumbers(const aCount:TpvSizeInt);
  procedure SiftDown(aRoot:TpvSizeInt;const aEnd:TpvSizeInt);
  var Child:TpvSizeInt;
      Number:TpvUInt64;
      Index:TpvSizeInt;
  begin
   while ((aRoot*2)+1)<aEnd do begin
    Child:=(aRoot*2)+1;
    if ((Child+1)<aEnd) and (Numbers[Child]<Numbers[Child+1]) then begin
     inc(Child);
    end;
    if Numbers[aRoot]<Numbers[Child] then begin
     Number:=Numbers[aRoot];
     Numbers[aRoot]:=Numbers[Child];
     Numbers[Child]:=Number;
     Index:=Indices[aRoot];
     Indices[aRoot]:=Indices[Child];
     Indices[Child]:=Index;
     aRoot:=Child;
    end else begin
     break;
    end;
   end;
  end;
 var Start,EndIndex:TpvSizeInt;
     Number:TpvUInt64;
     Index:TpvSizeInt;
 begin
  if aCount<2 then begin
   exit;
  end;
  for Start:=(aCount div 2)-1 downto 0 do begin
   SiftDown(Start,aCount);
  end;
  for EndIndex:=aCount-1 downto 1 do begin
   Number:=Numbers[0];
   Numbers[0]:=Numbers[EndIndex];
   Numbers[EndIndex]:=Number;
   Index:=Indices[0];
   Indices[0]:=Indices[EndIndex];
   Indices[EndIndex]:=Index;
   SiftDown(0,EndIndex);
  end;
 end;

 // The place of a sample number in sorted sample numbers without repeats, -1 where they do not hold it
 function FindUnique(const aNumbers:TJournalSampleNumbers;const aCount:TpvSizeInt;const aNumber:TpvUInt64):TpvSizeInt;
 var Lower,Upper,Middle:TpvSizeInt;
 begin
  result:=-1;
  Lower:=0;
  Upper:=aCount-1;
  while Lower<=Upper do begin
   Middle:=(Lower+Upper) shr 1;
   if aNumbers[Middle]<aNumber then begin
    Lower:=Middle+1;
   end else if aNumbers[Middle]>aNumber then begin
    Upper:=Middle-1;
   end else begin
    result:=Middle;
    exit;
   end;
  end;
 end;

 // The column of the source, fractional, at the place of a column of this grid: interior columns lie at their index
 // in both grids, the last one inwards by its inset; between the last two columns of the source and beyond its last
 // one (towards its mirrored copy over the fold, as far beyond the fold as the last column lies before it) the
 // fraction follows the places
 function SourceColumnOf(const aColumn:TpvInt32):TpvDouble;
 var Place,LastPlace:TpvDouble;
     LastIndex:TpvInt32;
 begin
  if aColumn=(fColumnResolution-1) then begin
   Place:=(aColumn-LastColumnInset)*ColumnScale;
  end else begin
   Place:=aColumn*ColumnScale;
  end;
  LastIndex:=aSource.fColumnResolution-1;
  LastPlace:=LastIndex-aSourceLastColumnInset;
  if Place<=(LastIndex-1) then begin
   result:=Place;
  end else if Place<=LastPlace then begin
   result:=(LastIndex-1)+((Place-(LastIndex-1))/(LastPlace-(LastIndex-1)));
  end else begin
   result:=LastIndex+((Place-LastPlace)/(2.0*(aSource.fColumnResolution-LastPlace)));
  end;
 end;

 // The corners and weights of the trilinear lookup of the source at a sample of this grid
 procedure Corners(const aColumnX,aColumnY,aLevel:TpvInt32;
                   out aCornerX,aCornerY,aCornerZ:TpvInt32;
                   out aWeights:TCornerWeights);
 var FractionX,FractionY,FractionZ:TpvDouble;
     CornerIndex:TpvInt32;
 begin
  SourceColumnX:=SourceColumnOf(aColumnX);
  SourceColumnY:=SourceColumnOf(aColumnY);
  SourceLevel:=SourceLevelOf(aLevel);
  aCornerX:=Floor(SourceColumnX);
  aCornerY:=Floor(SourceColumnY);
  aCornerZ:=Floor(SourceLevel);
  FractionX:=SourceColumnX-aCornerX;
  FractionY:=SourceColumnY-aCornerY;
  FractionZ:=SourceLevel-aCornerZ;
  CornerFractionX:=FractionX;
  CornerFractionY:=FractionY;
  CornerFractionZ:=FractionZ;
  for CornerIndex:=0 to 7 do begin
   if (CornerIndex and 1)<>0 then begin
    aWeights[CornerIndex]:=FractionX;
   end else begin
    aWeights[CornerIndex]:=1.0-FractionX;
   end;
   if (CornerIndex and 2)<>0 then begin
    aWeights[CornerIndex]:=aWeights[CornerIndex]*FractionY;
   end else begin
    aWeights[CornerIndex]:=aWeights[CornerIndex]*(1.0-FractionY);
   end;
   if (CornerIndex and 4)<>0 then begin
    aWeights[CornerIndex]:=aWeights[CornerIndex]*FractionZ;
   end else begin
    aWeights[CornerIndex]:=aWeights[CornerIndex]*(1.0-FractionZ);
   end;
  end;
 end;

 // One field interpolated, never written values as the band outside, never written where all corners that take part
 // are; within the band of this grid
 function InterpolateField(const aValues:TCornerValues;const aWeights:TCornerWeights;const aClamp:Boolean):TpvInt16;
 var CornerIndex:TpvInt32;
     Sum:TpvDouble;
     AllNever:Boolean;
 begin
  Sum:=0.0;
  AllNever:=true;
  for CornerIndex:=0 to 7 do begin
   if aWeights[CornerIndex]>0.0 then begin
    if aValues[CornerIndex]=SampleNever then begin
     Sum:=Sum-(aSource.fBand*aWeights[CornerIndex]);
    end else begin
     Sum:=Sum+(DecodeSample(aValues[CornerIndex])*aWeights[CornerIndex]);
     AllNever:=false;
    end;
   end;
  end;
  if AllNever then begin
   result:=SampleNever;
  end else begin
   if aClamp then begin
    Sum:=Min(Max(Sum,-fBand),fBand);
   end;
   result:=EncodeSample(Sum);
  end;
 end;

 // A sample of this grid at aLevel with the ground at aHeight from corner samples of the source (the corners of the
 // last lookup, see Corners): Carve and Fill interpolated within the band of this grid, the correction taken anew for
 // the value of the field of the parts of the source there (see ConvertFrom); a sample with all of its corners
 // untouched stays untouched
 procedure InterpolateSample(const aCorners:TCornerSamples;const aWeights:TCornerWeights;const aCornerX,aCornerY,aCornerZ,aLevel:TpvInt32;
                             const aHeight:TpvDouble;out aSample:TSample);
 var Values:TCornerValues;
     CornerIndex,CornerZ:TpvInt32;
     Parts:TCellParts;
     Untouched:Boolean;
     Wanted,Composed:TpvDouble;
 begin
  for CornerIndex:=0 to 7 do begin
   Values[CornerIndex]:=aCorners[CornerIndex].Carve;
  end;
  aSample.Carve:=InterpolateField(Values,aWeights,true);
  for CornerIndex:=0 to 7 do begin
   Values[CornerIndex]:=aCorners[CornerIndex].Fill;
  end;
  aSample.Fill:=InterpolateField(Values,aWeights,true);
  aSample.Delta:=0;

  // Untouched where all corners that take part are (a corner of no weight counts as little here as for the journals)
  Untouched:=true;
  for CornerIndex:=0 to 7 do begin
   if (aWeights[CornerIndex]>0.0) and
      ((aCorners[CornerIndex].Carve<>SampleNever) or
       (aCorners[CornerIndex].Fill<>SampleNever) or
       ((aCorners[CornerIndex].Delta<>0) and (aCorners[CornerIndex].Delta<>SampleNever))) then begin
    Untouched:=false;
    break;
   end;
  end;
  if Untouched then begin
   exit;
  end;

  // The value wanted: the field of the parts of the corners at the place of the sample
  for CornerIndex:=0 to 7 do begin
   CornerZ:=aCornerZ+((CornerIndex shr 2) and 1);
   aSource.PartsOfSample(aCorners[CornerIndex],
                         CornerZ,
                         aSource.GetComposeHeight(aCornerX+(CornerIndex and 1),aCornerY+((CornerIndex shr 1) and 1),CornerZ),
                         Parts[CornerIndex]);
   if aCorners[CornerIndex].Delta=SampleNever then begin
    Parts[CornerIndex].Delta:=0.0;
    if not Parts[CornerIndex].Fixed then begin
     Parts[CornerIndex].Value:=aSource.ComposeParts(Parts[CornerIndex]);
    end;
   end;
  end;
  Wanted:=aSource.MixParts(Parts,CornerFractionX,CornerFractionY,CornerFractionZ);

  // The correction for it, where it matters: where the value or the composition without it lies within the band of
  // this grid (beyond it a value only says earth or air) or both differ in sign
  Composed:=ComposeValue(LevelRadius(aLevel),aHeight,aSample);
  if (abs(Wanted)<fBand) or (abs(Composed)<fBand) or ((Wanted<0.0)<>(Composed<0.0)) then begin
   CorrectSample(LevelRadius(aLevel),aHeight,Wanted,aSample);
  end;
 end;

 // Fills a page of this grid from the source
 procedure FillPage(const aPageX,aPageY,aPageZ:TpvInt32);
 var Target:PPage;
     TargetColor:PColorPage;
     SourcePage:PPage;
     SourceColor:PColorPage;
     LocalX,LocalY,LocalZ,ColumnX,ColumnY,Level,CornerX,CornerY,CornerZ,CornerIndex,Index:TpvInt32;
     NearestX,NearestY,NearestZ,WrappedX,WrappedY:TpvInt32;
     Weights:TCornerWeights;
     CornerSamples:TCornerSamples;
     Height:TpvDouble;
     Sample:TSample;
     HasColor:Boolean;
 begin
  Target:=AcquirePage(aPageX,aPageY,aPageZ,true);
  if not assigned(Target) then begin
   raise EpvScene3DPlanetVolume.Create('Planet volume beyond the page limit while converted');
  end;

  // Whether any nearest source sample has a color page, so that this page gets one
  HasColor:=false;

  for LocalZ:=0 to PageMask do begin
   Level:=(aPageZ shl PageShift)+LocalZ;
   for LocalY:=0 to PageMask do begin
    ColumnY:=(aPageY shl PageShift)+LocalY;
    for LocalX:=0 to PageMask do begin
     ColumnX:=(aPageX shl PageShift)+LocalX;
     Index:=SampleIndex(LocalX,LocalY,LocalZ);

     // The fields, trilinear
     Corners(ColumnX,ColumnY,Level,CornerX,CornerY,CornerZ,Weights);
     Height:=0.0;
     for CornerIndex:=0 to 7 do begin
      aSource.GetSample(CornerX+(CornerIndex and 1),
                        CornerY+((CornerIndex shr 1) and 1),
                        CornerZ+((CornerIndex shr 2) and 1),
                        CornerSamples[CornerIndex]);
      // The ground height only where the page keeps it, on its lowest level
      if LocalZ=0 then begin
       Height:=Height+(aSource.GetComposeHeight(CornerX+(CornerIndex and 1),
                                                CornerY+((CornerIndex shr 1) and 1),
                                                CornerZ+((CornerIndex shr 2) and 1))*Weights[CornerIndex]);
      end;
     end;
     // The ground height on the lowest level of the page, which the levels above it take (the levels go upwards):
     // that of the sources where asked for, otherwise the own one of this grid, as a page made anew later (after an
     // undo, say) takes it, so that a page has the same ground whenever it is made
     if LocalZ=0 then begin
      if aKeepSourceHeights then begin
       Target^.Heights[(LocalY shl PageShift)+LocalX]:=Height;
      end else begin
       Target^.Heights[(LocalY shl PageShift)+LocalX]:=ColumnHeight(ColumnX,ColumnY);
      end;
     end;
     InterpolateSample(CornerSamples,Weights,CornerX,CornerY,CornerZ,Level,Target^.Heights[(LocalY shl PageShift)+LocalX],Sample);
     Target^.Carve[Index]:=Sample.Carve;
     Target^.Fill[Index]:=Sample.Fill;
     Target^.Delta[Index]:=Sample.Delta;

     // The nearest source sample for the material and the color
     NearestX:=Round(SourceColumnX);
     NearestY:=Round(SourceColumnY);
     NearestZ:=Min(Max(Round(SourceLevel),0),aSource.fCountLevels-1);
     WrapColumn(NearestX,NearestY,aSource.fColumnResolution,WrappedX,WrappedY);
     SourcePage:=aSource.FindPage(WrappedX shr PageShift,WrappedY shr PageShift,NearestZ shr PageShift);
     if LocalZ=0 then begin
      {if assigned(SourcePage) then begin
       Target^.Materials[(LocalY shl PageShift)+LocalX]:=SourcePage^.Materials[((WrappedY and PageMask) shl PageShift)+(WrappedX and PageMask)];
      end else begin
       aSource.ColumnMaterial(WrappedX,WrappedY,Target^.Materials[(LocalY shl PageShift)+LocalX]);
      end;}
      aSource.GetComposeMaterial(WrappedX,WrappedY,NearestZ,Target^.Materials[(LocalY shl PageShift)+LocalX]);
     end;
     SourceColor:=aSource.FindColorPage(SourcePage);
     if assigned(SourceColor) then begin
      HasColor:=true;
     end;

    end;
   end;
  end;

  // The colors from the nearest samples, where any of them has some
  if HasColor then begin
   TargetColor:=AcquireColorPage(aPageX,aPageY,aPageZ);
   if not assigned(TargetColor) then begin
    raise EpvScene3DPlanetVolume.Create('Planet volume beyond the page limit while converted');
   end;
   for LocalZ:=0 to PageMask do begin
    Level:=(aPageZ shl PageShift)+LocalZ;
    for LocalY:=0 to PageMask do begin
     ColumnY:=(aPageY shl PageShift)+LocalY;
     for LocalX:=0 to PageMask do begin
      ColumnX:=(aPageX shl PageShift)+LocalX;
      Index:=SampleIndex(LocalX,LocalY,LocalZ);
      Corners(ColumnX,ColumnY,Level,CornerX,CornerY,CornerZ,Weights);
      NearestX:=Round(SourceColumnX);
      NearestY:=Round(SourceColumnY);
      NearestZ:=Min(Max(Round(SourceLevel),0),aSource.fCountLevels-1);
      WrapColumn(NearestX,NearestY,aSource.fColumnResolution,WrappedX,WrappedY);
      SourceColor:=aSource.FindColorPage(aSource.FindPage(WrappedX shr PageShift,
                                                          WrappedY shr PageShift,
                                                          NearestZ shr PageShift));
      if assigned(SourceColor) then begin
       TargetColor^.Weights[Index]:=SourceColor^.Weights[SampleIndex(WrappedX and PageMask,
                                                                     WrappedY and PageMask,
                                                                     NearestZ and PageMask)];
       TargetColor^.Grass[Index]:=SourceColor^.Grass[SampleIndex(WrappedX and PageMask,
                                                                 WrappedY and PageMask,
                                                                 NearestZ and PageMask)];
      end;
     end;
    end;
   end;
  end;

 end;

 // Fills the pages of this grid whose samples look up columns of the source from aFromX to aToX and from aFromY to aToY
 // (any of them, with a margin of two for the places of the last columns) in a page layer of the source, each once;
 // the ranges are clamped to the grid before they are turned into pages
 procedure VisitSourceColumns(const aFromX,aToX,aFromY,aToY,aSourcePageZ:TpvInt32);
 var FromColumnX,ToColumnX,FromColumnY,ToColumnY,FromLevel,ToLevel,VisitX,VisitY,VisitZ:TpvInt32;
     VisitBit:TpvSizeInt;
 begin
  FromColumnX:=Min(Max(Floor((aFromX-2)/ColumnScale)-2,0),fColumnResolution-1);
  ToColumnX:=Min(Max(Ceil((aToX+2)/ColumnScale)+2,0),fColumnResolution-1);
  FromColumnY:=Min(Max(Floor((aFromY-2)/ColumnScale)-2,0),fColumnResolution-1);
  ToColumnY:=Min(Max(Ceil((aToY+2)/ColumnScale)+2,0),fColumnResolution-1);
  FromLevel:=Min(Max(Floor(LevelOfSource((aSourcePageZ shl PageShift)-1))-1,0),fCountLevels-1);
  ToLevel:=Min(Max(Ceil(LevelOfSource(((aSourcePageZ+1) shl PageShift)+1))+1,0),fCountLevels-1);
  for VisitZ:=FromLevel shr PageShift to ToLevel shr PageShift do begin
   for VisitY:=FromColumnY shr PageShift to ToColumnY shr PageShift do begin
    for VisitX:=FromColumnX shr PageShift to ToColumnX shr PageShift do begin
     VisitBit:=(((TpvSizeInt(VisitZ)*fPagesPerAxis)+VisitY)*fPagesPerAxis)+VisitX;
     if (Visited[VisitBit shr 5] and (TpvUInt32(1) shl (VisitBit and 31)))=0 then begin
      Visited[VisitBit shr 5]:=Visited[VisitBit shr 5] or (TpvUInt32(1) shl (VisitBit and 31));
      FillPage(VisitX,VisitY,VisitZ);
     end;
    end;
   end;
  end;
 end;

 // A sample of the source in the state with the journals converted so far taken back (the latest of them that holds
 // it), otherwise as it is
 procedure UndoneSourceSample(const aNumber:TpvUInt64;out aSample:TSample);
 var LayerIndex,Found:TpvSizeInt;
 begin
  for LayerIndex:=CountUndoneLayers-1 downto 0 do begin
   Found:=FindUnique(UndoneLayers[LayerIndex].Numbers,UndoneLayers[LayerIndex].Count,aNumber);
   if Found>=0 then begin
    aSample:=UndoneLayers[LayerIndex].Samples[Found];
    exit;
   end;
  end;
  aSource.GetSample(TpvInt32(aNumber mod TpvUInt64(aSource.fColumnResolution)),
                    TpvInt32((aNumber div TpvUInt64(aSource.fColumnResolution)) mod TpvUInt64(aSource.fColumnResolution)),
                    TpvInt32(aNumber div (TpvUInt64(aSource.fColumnResolution)*TpvUInt64(aSource.fColumnResolution))),
                    aSample);
 end;

 // Converts the journal of one id: the samples of this grid whose lookup reaches a sample of it get as their state
 // after the journal the conversion of the source with the journals converted before taken back (see ConvertFrom),
 // and as their state before it the conversion of that with this journal taken back too, as UndoJournal takes it
 // back (backwards over its entries, each field only where it still holds what the entry made of it)
 procedure ConvertJournal(const aJournal:PJournal);
 var CountNumbers,EntryIndex,Found,CountUnique,UniqueIndex,SortedIndex:TpvSizeInt;
     Entry:PJournalEntry;
     PageX,PageY,PageZ,ColumnX,ColumnY,Level,CornerX,CornerY,CornerZ,CornerIndex,LocalIndex:TpvInt32;
     Weights:TCornerWeights;
     BeforeCorners,AfterCorners:TCornerSamples;
     Before,After,Current:TSample;
     AnyIn:Boolean;
     ConvertedID:TpvUInt64;
     TargetSamples:TJournalSampleNumbers;
     CountTargets,TargetIndex:TpvSizeInt;
     TargetNumber,LastNumber,CornerNumber:TpvUInt64;
     LastSourceIndex:TpvInt32;
     UniqueNumbers:TJournalSampleNumbers;
     Undone:TJournalUndoneSamples;
     EntryUnique:TJournalUniqueIndices;
     Layer:PJournalUndoneLayer;

  // Sorts the target sample numbers (heap sort)
  procedure SortTargets(const aCount:TpvSizeInt);
   procedure SiftDown(aRoot:TpvSizeInt;const aEnd:TpvSizeInt);
   var Child:TpvSizeInt;
       Number:TpvUInt64;
   begin
    while ((aRoot*2)+1)<aEnd do begin
     Child:=(aRoot*2)+1;
     if ((Child+1)<aEnd) and (TargetSamples[Child]<TargetSamples[Child+1]) then begin
      inc(Child);
     end;
     if TargetSamples[aRoot]<TargetSamples[Child] then begin
      Number:=TargetSamples[aRoot];
      TargetSamples[aRoot]:=TargetSamples[Child];
      TargetSamples[Child]:=Number;
      aRoot:=Child;
     end else begin
      break;
     end;
    end;
   end;
  var Start,EndIndex:TpvSizeInt;
      Number:TpvUInt64;
  begin
   if aCount<2 then begin
    exit;
   end;
   for Start:=(aCount div 2)-1 downto 0 do begin
    SiftDown(Start,aCount);
   end;
   for EndIndex:=aCount-1 downto 1 do begin
    Number:=TargetSamples[0];
    TargetSamples[0]:=TargetSamples[EndIndex];
    TargetSamples[EndIndex]:=Number;
    SiftDown(0,EndIndex);
   end;
  end;

  // Adds the samples of this grid around the place of a sample of the source (or of a place beyond its last column
  // or row): those whose place in the source lies within one sample of it, and a few more, all within the grid; the
  // lower bounds reach as far again as the last column lies inwards, as the last column of the source and the place
  // beyond it do
  procedure AddTargetsAround(const aSourceX,aSourceY,aSourceLevel:TpvInt32);
  var TargetX,TargetY,TargetZ,FromTX,ToTX,FromTY,ToTY,FromTZ,ToTZ:TpvInt32;
  begin
   FromTX:=Max(Floor((aSourceX-1-aSourceLastColumnInset)/ColumnScale)-3,0);
   ToTX:=Min(Ceil((aSourceX+1)/ColumnScale)+3,fColumnResolution-1);
   FromTY:=Max(Floor((aSourceY-1-aSourceLastColumnInset)/ColumnScale)-3,0);
   ToTY:=Min(Ceil((aSourceY+1)/ColumnScale)+3,fColumnResolution-1);
   FromTZ:=Max(Floor(LevelOfSource(aSourceLevel-1))-1,0);
   ToTZ:=Min(Ceil(LevelOfSource(aSourceLevel+1))+1,fCountLevels-1);
   for TargetZ:=FromTZ to ToTZ do begin
    for TargetY:=FromTY to ToTY do begin
     for TargetX:=FromTX to ToTX do begin
      if length(TargetSamples)<=CountTargets then begin
       SetLength(TargetSamples,(CountTargets*2)+16);
      end;
      TargetSamples[CountTargets]:=(((TpvUInt64(TargetZ)*TpvUInt64(fColumnResolution))+TpvUInt64(TargetY))*
                                    TpvUInt64(fColumnResolution))+TpvUInt64(TargetX);
      inc(CountTargets);
     end;
    end;
   end;
  end;

 begin

  // The sample numbers of the journal, sorted
  CountNumbers:=aJournal^.CountEntries;
  Numbers:=nil;
  Indices:=nil;
  SetLength(Numbers,CountNumbers);
  SetLength(Indices,CountNumbers);
  for EntryIndex:=0 to CountNumbers-1 do begin
   Entry:=@aJournal^.Entries[EntryIndex];
   aSource.KeyToPage(Entry^.Key,PageX,PageY,PageZ);
   Numbers[EntryIndex]:=SampleNumber((PageX shl PageShift)+(Entry^.SampleIndex and PageMask),
                                     (PageY shl PageShift)+((Entry^.SampleIndex shr PageShift) and PageMask),
                                     (PageZ shl PageShift)+(Entry^.SampleIndex shr (PageShift*2)));
   Indices[EntryIndex]:=EntryIndex;
  end;
  SortNumbers(CountNumbers);

  // Each sample of the journal once, with the entries for it
  UniqueNumbers:=nil;
  EntryUnique:=nil;
  SetLength(UniqueNumbers,CountNumbers);
  SetLength(EntryUnique,CountNumbers);
  CountUnique:=0;
  for SortedIndex:=0 to CountNumbers-1 do begin
   if (CountUnique=0) or (UniqueNumbers[CountUnique-1]<>Numbers[SortedIndex]) then begin
    UniqueNumbers[CountUnique]:=Numbers[SortedIndex];
    inc(CountUnique);
   end;
   EntryUnique[Indices[SortedIndex]]:=CountUnique-1;
  end;

  // The samples of the journal taken back from the state after it, backwards over its entries as UndoJournal does
  Undone:=nil;
  SetLength(Undone,CountUnique);
  for UniqueIndex:=0 to CountUnique-1 do begin
   UndoneSourceSample(UniqueNumbers[UniqueIndex],Undone[UniqueIndex]);
  end;
  for EntryIndex:=CountNumbers-1 downto 0 do begin
   Entry:=@aJournal^.Entries[EntryIndex];
   UniqueIndex:=EntryUnique[EntryIndex];
   Current:=Undone[UniqueIndex];
   if Current.Carve=Entry^.After.Carve then begin
    Undone[UniqueIndex].Carve:=Entry^.Before.Carve;
   end;
   if Current.Fill=Entry^.After.Fill then begin
    Undone[UniqueIndex].Fill:=Entry^.Before.Fill;
   end;
   if Current.Delta=Entry^.After.Delta then begin
    Undone[UniqueIndex].Delta:=Entry^.Before.Delta;
   end;
  end;

  // The samples of this grid whose lookup may touch a sample of the journal (the lookup itself tells for sure, see
  // below): around each sample of the journal, and around each place beyond the last column or row of the source a
  // lookup reaches it at as the corner over the fold (the corner beyond the last column at row y is the last column at
  // row R-1-y, the corner beyond the last row at column x the last row at column R-1-x, the corner beyond both the
  // first column and row)
  TargetSamples:=nil;
  CountTargets:=0;
  LastSourceIndex:=aSource.fColumnResolution-1;
  for UniqueIndex:=0 to CountUnique-1 do begin
   ColumnX:=TpvInt32(UniqueNumbers[UniqueIndex] mod TpvUInt64(aSource.fColumnResolution));
   ColumnY:=TpvInt32((UniqueNumbers[UniqueIndex] div TpvUInt64(aSource.fColumnResolution)) mod TpvUInt64(aSource.fColumnResolution));
   Level:=TpvInt32(UniqueNumbers[UniqueIndex] div (TpvUInt64(aSource.fColumnResolution)*TpvUInt64(aSource.fColumnResolution)));
   AddTargetsAround(ColumnX,ColumnY,Level);
   if ColumnX=LastSourceIndex then begin
    AddTargetsAround(LastSourceIndex+1,LastSourceIndex-ColumnY,Level);
   end;
   if ColumnY=LastSourceIndex then begin
    AddTargetsAround(LastSourceIndex-ColumnX,LastSourceIndex+1,Level);
   end;
   if (ColumnX=0) and (ColumnY=0) then begin
    AddTargetsAround(LastSourceIndex+1,LastSourceIndex+1,Level);
   end;
  end;
  SortTargets(CountTargets);

  // Each of them once: after from the state with the journals converted before taken back, before from that with this
  // journal taken back too
  ConvertedID:=aJournal^.ID;
  LastNumber:=High(TpvUInt64);
  for TargetIndex:=0 to CountTargets-1 do begin
   TargetNumber:=TargetSamples[TargetIndex];
   if TargetNumber=LastNumber then begin
    continue;
   end;
   LastNumber:=TargetNumber;
   ColumnX:=TargetNumber mod TpvUInt64(fColumnResolution);
   ColumnY:=(TargetNumber div TpvUInt64(fColumnResolution)) mod TpvUInt64(fColumnResolution);
   Level:=TargetNumber div (TpvUInt64(fColumnResolution)*TpvUInt64(fColumnResolution));
   Corners(ColumnX,ColumnY,Level,CornerX,CornerY,CornerZ,Weights);
   AnyIn:=false;
   for CornerIndex:=0 to 7 do begin
    CornerNumber:=SampleNumber(CornerX+(CornerIndex and 1),
                               CornerY+((CornerIndex shr 1) and 1),
                               CornerZ+((CornerIndex shr 2) and 1));
    UndoneSourceSample(CornerNumber,AfterCorners[CornerIndex]);
    Found:=FindUnique(UniqueNumbers,CountUnique,CornerNumber);
    if (Found>=0) and (Weights[CornerIndex]>0.0) then begin
     AnyIn:=true;
     BeforeCorners[CornerIndex]:=Undone[Found];
    end else begin
     BeforeCorners[CornerIndex]:=AfterCorners[CornerIndex];
    end;
   end;
   if AnyIn then begin
    InterpolateSample(BeforeCorners,Weights,CornerX,CornerY,CornerZ,Level,GetComposeHeight(ColumnX,ColumnY,Level),Before);
    InterpolateSample(AfterCorners,Weights,CornerX,CornerY,CornerZ,Level,GetComposeHeight(ColumnX,ColumnY,Level),After);
    if (Before.Carve<>After.Carve) or (Before.Fill<>After.Fill) or (Before.Delta<>After.Delta) then begin
     LocalIndex:=SampleIndex(ColumnX and PageMask,ColumnY and PageMask,Level and PageMask);
     AddJournalEntry(ConvertedID,PageKey(ColumnX shr PageShift,ColumnY shr PageShift,Level shr PageShift),
                     LocalIndex,Before,After);
    end;
   end;
  end;

  // The state with this journal taken back for the journals converted after it
  if length(UndoneLayers)<=CountUndoneLayers then begin
   SetLength(UndoneLayers,(CountUndoneLayers*2)+16);
  end;
  Layer:=@UndoneLayers[CountUndoneLayers];
  Layer^.Numbers:=UniqueNumbers;
  Layer^.Samples:=Undone;
  Layer^.Count:=CountUnique;
  inc(CountUndoneLayers);

 end;

begin

 ColumnScale:=aSource.fColumnResolution/fColumnResolution;

 // The pages of this grid that any entry of the source reaches, with the samples around it a lookup reads
 Visited:=nil;
 SetLength(Visited,((TpvSizeInt(fPagesPerAxis)*fPagesPerAxis*fPageLayers)+31) shr 5);
 if length(Visited)>0 then begin
  FillChar(Visited[0],length(Visited)*SizeOf(TpvUInt32),#0);
 end;
 for TileIndex:=0 to length(aSource.fTileTables)-1 do begin
  Table:=aSource.fTileTables[TileIndex];
  if assigned(Table) then begin
   for EntryIndex:=0 to aSource.fEntriesPerTile-1 do begin
    if (Table^.Entries[EntryIndex] and EntryPageMask)<>EntryUntouched then begin
     LocalX:=EntryIndex mod aSource.fPagesPerTileAxis;
     LocalY:=(EntryIndex div aSource.fPagesPerTileAxis) mod aSource.fPagesPerTileAxis;
     LocalZ:=EntryIndex div (aSource.fPagesPerTileAxis*aSource.fPagesPerTileAxis);
     SourcePageX:=((TileIndex mod aSource.fTileMapResolution)*aSource.fPagesPerTileAxis)+LocalX;
     SourcePageY:=((TileIndex div aSource.fTileMapResolution)*aSource.fPagesPerTileAxis)+LocalY;
     SourcePageZ:=LocalZ;
     VisitSourceColumns(SourcePageX shl PageShift,((SourcePageX+1) shl PageShift)-1,
                        SourcePageY shl PageShift,((SourcePageY+1) shl PageShift)-1,
                        SourcePageZ);
    end;
   end;
  end;
 end;

 // The pages of this grid along its last column and row, whose lookups go on beyond the last column or row of the
 // source over the fold to the mirrored columns: those where any of these mirrored columns is in a page the source
 // has entries for
 LastSourceColumn:=aSource.fColumnResolution-1;
 for EdgeIndex:=0 to aSource.fColumnResolution do begin
  for EdgeSide:=0 to 1 do begin
   if EdgeSide=0 then begin
    WrapColumn(aSource.fColumnResolution,EdgeIndex,aSource.fColumnResolution,MirrorX,MirrorY);
   end else begin
    WrapColumn(EdgeIndex,aSource.fColumnResolution,aSource.fColumnResolution,MirrorX,MirrorY);
   end;
   for SourcePageZ:=0 to aSource.fPageLayers-1 do begin
    if (aSource.GetEntry(MirrorX shr PageShift,MirrorY shr PageShift,SourcePageZ) and EntryPageMask)<>EntryUntouched then begin
     if EdgeSide=0 then begin
      VisitSourceColumns(LastSourceColumn,LastSourceColumn+1,EdgeIndex-1,EdgeIndex+1,SourcePageZ);
     end else begin
      VisitSourceColumns(EdgeIndex-1,EdgeIndex+1,LastSourceColumn,LastSourceColumn+1,SourcePageZ);
     end;
    end;
   end;
  end;
 end;

 // Converted pages are written directly. Make their validity available before composing any journal samples.
 InitializeBases(false);

 // The journals, each in the order of the source and kept also where it is empty; converted from the last one to the
 // first, each against the state with those after it taken back, so that taking them back in the reverse order gives
 // in this grid what taking them back in the source and converting then gives
 for JournalIndex:=0 to aSource.fCountJournals-1 do begin
  if length(fJournals)<=fCountJournals then begin
   SetLength(fJournals,(fCountJournals*2)+16);
  end;
  Journal:=@fJournals[fCountJournals];
  Journal^.ID:=aSource.fJournals[JournalIndex].ID;
  Journal^.Entries:=nil;
  Journal^.CountEntries:=0;
  inc(fCountJournals);
 end;
 UndoneLayers:=nil;
 CountUndoneLayers:=0;
 for JournalIndex:=aSource.fCountJournals-1 downto 0 do begin
  Journal:=@aSource.fJournals[JournalIndex];
  ConvertJournal(Journal);
 end;
 UndoneLayers:=nil;
 Numbers:=nil;
 Indices:=nil;

 // The pages that say nothing a uniform entry would not given up, the others kept, each counting as changed
 KeptKeys:=nil;
 CountKept:=0;
 for TileIndex:=0 to length(fTileTables)-1 do begin
  Table:=fTileTables[TileIndex];
  if assigned(Table) then begin
   for EntryIndex:=0 to fEntriesPerTile-1 do begin
    if (Table^.Entries[EntryIndex] and EntryPageMask)>=EntryFirstPage then begin
     LocalX:=EntryIndex mod fPagesPerTileAxis;
     LocalY:=(EntryIndex div fPagesPerTileAxis) mod fPagesPerTileAxis;
     LocalZ:=EntryIndex div (fPagesPerTileAxis*fPagesPerTileAxis);
     PageX:=((TileIndex mod fTileMapResolution)*fPagesPerTileAxis)+LocalX;
     PageY:=((TileIndex div fTileMapResolution)*fPagesPerTileAxis)+LocalY;
     PageZ:=LocalZ;
     if not CompactPage(PageX,PageY,PageZ) then begin
      MarkDirty(GetEntryPointer(PageX,PageY,PageZ,false),PageKey(PageX,PageY,PageZ),true);
      if length(KeptKeys)<=CountKept then begin
       SetLength(KeptKeys,(CountKept*2)+1024);
      end;
      KeptKeys[CountKept]:=PageKey(PageX,PageY,PageZ);
      inc(CountKept);
     end;
    end;
   end;
  end;
 end;

 // The pages kept moved together, so that the pools (and the GPU, which takes as many blocks) hold no more blocks
 // than they need; none of them went to the GPU yet, this volume was empty (the keys of KeptKeys stay as they are)
 CompactSlots;

 // The normals of the pages kept, side by side on the workers (each page writes its own normals only; the ground
 // heights the planet gives are asked for from several threads at once)
 if CountKept>0 then begin
  PasMPInstance:=TPasMP.GetGlobalInstance;
  PasMPInstance.Invoke(PasMPInstance.ParallelFor(pointer(KeptKeys),0,CountKept-1,ComputePageNormalsParallelForJob,16));
 end;
 KeptKeys:=nil;

end;

// Notes a page whose content may have changed for TakeSyncKeys: once in a row; a full list is sorted and made unique,
// and where that does not free half of it everything counts as changed
procedure TpvScene3DPlanetVolumeData.NoteSyncKey(const aKey:TpvUInt32);
const MaximumSyncKeys=1 shl 20;
var Sorted:TPageKeys;
begin
 if fSyncAll or ((fCountSyncKeys>0) and (fSyncKeys[fCountSyncKeys-1]=aKey)) then begin
  exit;
 end;
 if fCountSyncKeys>=MaximumSyncKeys then begin
  fCountSyncKeys:=SortUniqueKeys(fSyncKeys,fCountSyncKeys,Sorted);
  fSyncKeys:=Sorted;
  if fCountSyncKeys>=(MaximumSyncKeys shr 1) then begin
   fSyncKeys:=nil;
   fCountSyncKeys:=0;
   fSyncAll:=true;
   exit;
  end;
 end;
 if length(fSyncKeys)<=fCountSyncKeys then begin
  SetLength(fSyncKeys,(fCountSyncKeys*2)+256);
 end;
 fSyncKeys[fCountSyncKeys]:=aKey;
 inc(fCountSyncKeys);
end;

// The page at these coordinates as SyncPageHash reads it; false where it is untouched in that sense
function TpvScene3DPlanetVolumeData.CaptureSyncPage(const aPageX,aPageY,aPageZ:TpvInt32;out aSync:TSyncPage):Boolean;
var Page,First:PPage;
    ColorPage:PColorPage;
    Block:PColumnBlock;
    Sample:TSample;
    Index,Count,Column:TpvInt32;
    Bit:TpvUInt64;
begin
 FillChar(aSync,SizeOf(TSyncPage),#0);
 Count:=Min(PageSize,fCountLevels-(aPageZ shl PageShift))*PageColumns;

 // The fields as they compose, stored or uniform, the levels above the grid as untouched
 Page:=FindPage(aPageX,aPageY,aPageZ);
 if assigned(Page) then begin
  for Index:=0 to Count-1 do begin
   aSync.Carve[Index]:=Page^.Carve[Index];
   aSync.Fill[Index]:=Page^.Fill[Index];
   aSync.Delta[Index]:=Page^.Delta[Index];
  end;
 end else begin
  UniformSample(GetEntry(aPageX,aPageY,aPageZ) and EntryPageMask,Sample);
  for Index:=0 to Count-1 do begin
   aSync.Carve[Index]:=Sample.Carve;
   aSync.Fill[Index]:=Sample.Fill;
   aSync.Delta[Index]:=Sample.Delta;
  end;
 end;
 for Index:=Count to PageSamples-1 do begin
  aSync.Carve[Index]:=SampleNever;
  aSync.Fill[Index]:=SampleNever;
  aSync.Delta[Index]:=0;
 end;

 // The color page, its levels above the grid zeroed
 ColorPage:=FindColorPage(Page);
 if assigned(ColorPage) then begin
  aSync.HasColor:=true;
  Move(ColorPage^.Weights[0],aSync.Color.Weights[0],Count*SizeOf(TMaterial));
  Move(ColorPage^.Grass[0],aSync.Color.Grass[0],Count*SizeOf(TpvUInt8));
 end;

 // The ground of the valid columns as the lowest stored page of the block holds it (or the base of a block of uniform
 // entries only), and where the stored page of this layer holds another one
 Block:=ColumnBlock(aPageX,aPageY);
 First:=nil;
 if assigned(Block) then begin
  if assigned(Block^.First) then begin
   First:=Block^.First;
   aSync.Valid:=PageMaskBits(First);
  end else if length(Block^.Detached)>0 then begin
   aSync.Valid:=Block^.Detached[0].Valid;
  end;
 end;
 for Column:=0 to PageColumns-1 do begin
  Bit:=TpvUInt64(1) shl Column;
  if (aSync.Valid and Bit)<>0 then begin
   if assigned(First) then begin
    aSync.BaseHeights[Column]:=First^.Heights[Column];
    aSync.BaseMaterials[Column]:=First^.Materials[Column];
   end else begin
    aSync.BaseHeights[Column]:=Block^.Detached[0].Heights[Column];
    aSync.BaseMaterials[Column]:=Block^.Detached[0].Materials[Column];
   end;
   if assigned(Page) and
      ((PpvUInt32(@Page^.Heights[Column])^<>PpvUInt32(@aSync.BaseHeights[Column])^) or
       not CompareMem(@Page^.Materials[Column],@aSync.BaseMaterials[Column],SizeOf(TMaterial))) then begin
    aSync.Exceptions:=aSync.Exceptions or Bit;
    aSync.Heights[Column]:=Page^.Heights[Column];
    aSync.Materials[Column]:=Page^.Materials[Column];
   end;
  end;
 end;

 // Untouched: untouched fields, no color page and no ground of its own
 result:=aSync.HasColor or (aSync.Exceptions<>0);
 if not result then begin
  for Index:=0 to Count-1 do begin
   if (aSync.Carve[Index]<>SampleNever) or (aSync.Fill[Index]<>SampleNever) or (aSync.Delta[Index]<>0) then begin
    result:=true;
    break;
   end;
  end;
 end;
end;

// The bytes of a page (nil for an untouched one) as the hash reads them and as SaveSyncPage writes them, in the byte
// order of the machine (little endian on every target): the head with the grid and the key, then the kind, the fields
// (aCompact: untouched, all air or all earth by a byte alone, else always written out), the color page, the ground of
// the valid columns and the ground of this layer apart from it, the levels above the grid left out
procedure TpvScene3DPlanetVolumeData.EncodeSyncPage(const aKey:TpvUInt32;const aSync:PSyncPage;const aCompact:Boolean;
                                                    out aBytes:TSyncBytes;out aCount:TpvSizeInt);
var Bytes:TSyncBytes;
    Position:TpvSizeInt;
    Count,Column:TpvInt32;
    Kind,Mode,Flag:TpvUInt8;
    Value32:TpvUInt32;
    ValueInt32:TpvInt32;
    ValueInt64:TpvInt64;
    Air,Earth:TSample;

 procedure Put(const aData;const aSize:TpvSizeInt);
 begin
  if length(Bytes)<(Position+aSize) then begin
   SetLength(Bytes,((Position+aSize)*2)+256);
  end;
  if aSize>0 then begin
   Move(aData,Bytes[Position],aSize);
  end;
  inc(Position,aSize);
 end;

 function AllSamples(const aSample:TSample):Boolean;
 var SampleIndex:TpvInt32;
 begin
  result:=true;
  for SampleIndex:=0 to Count-1 do begin
   if (aSync^.Carve[SampleIndex]<>aSample.Carve) or (aSync^.Fill[SampleIndex]<>aSample.Fill) or
      (aSync^.Delta[SampleIndex]<>aSample.Delta) then begin
    result:=false;
    break;
   end;
  end;
 end;

begin
 Bytes:=nil;
 Position:=0;
 SetLength(Bytes,1024);
 Count:=Min(PageSize,fCountLevels-(TpvInt32(aKey shr KeyShiftZ) shl PageShift))*PageColumns;

 // The head
 Put(SyncPageSignature,SizeOf(TVolumeStreamSignature));
 Value32:=SyncPageVersion;
 Put(Value32,SizeOf(TpvUInt32));
 Value32:=SyncPageContract;
 Put(Value32,SizeOf(TpvUInt32));
 Value32:=SyncPageFieldFormat;
 Put(Value32,SizeOf(TpvUInt32));
 ValueInt32:=fColumnResolution;
 Put(ValueInt32,SizeOf(TpvInt32));
 ValueInt32:=fCountLevels;
 Put(ValueInt32,SizeOf(TpvInt32));
 ValueInt64:=fBottomMicrometers;
 Put(ValueInt64,SizeOf(TpvInt64));
 ValueInt64:=fSpanMicrometers;
 Put(ValueInt64,SizeOf(TpvInt64));
 Value32:=aKey;
 Put(Value32,SizeOf(TpvUInt32));

 // The kind
 if assigned(aSync) then begin
  Kind:=1;
 end else begin
  Kind:=0;
 end;
 Put(Kind,SizeOf(TpvUInt8));

 if assigned(aSync) then begin

  // The fields
  Mode:=3;
  if aCompact then begin
   UniformSample(EntryUntouched,Air);
   if AllSamples(Air) then begin
    Mode:=0;
   end else begin
    UniformSample(EntryAir,Air);
    UniformSample(EntryEarth,Earth);
    if AllSamples(Air) then begin
     Mode:=1;
    end else if AllSamples(Earth) then begin
     Mode:=2;
    end;
   end;
  end;
  Put(Mode,SizeOf(TpvUInt8));
  if Mode=3 then begin
   Put(aSync^.Carve[0],Count*SizeOf(TpvInt16));
   Put(aSync^.Fill[0],Count*SizeOf(TpvInt16));
   Put(aSync^.Delta[0],Count*SizeOf(TpvInt16));
  end;

  // The color page
  if aSync^.HasColor then begin
   Flag:=1;
  end else begin
   Flag:=0;
  end;
  Put(Flag,SizeOf(TpvUInt8));
  if aSync^.HasColor then begin
   Put(aSync^.Color.Weights[0],Count*SizeOf(TMaterial));
   Put(aSync^.Color.Grass[0],Count*SizeOf(TpvUInt8));
  end;

  // The ground of the valid columns, then that of this layer apart from it
  Put(aSync^.Valid,SizeOf(TpvUInt64));
  for Column:=0 to PageColumns-1 do begin
   if (aSync^.Valid and (TpvUInt64(1) shl Column))<>0 then begin
    Put(aSync^.BaseHeights[Column],SizeOf(TpvFloat));
    Put(aSync^.BaseMaterials[Column],SizeOf(TMaterial));
   end;
  end;
  Put(aSync^.Exceptions,SizeOf(TpvUInt64));
  for Column:=0 to PageColumns-1 do begin
   if (aSync^.Exceptions and (TpvUInt64(1) shl Column))<>0 then begin
    Put(aSync^.Heights[Column],SizeOf(TpvFloat));
    Put(aSync^.Materials[Column],SizeOf(TMaterial));
   end;
  end;

 end;

 aBytes:=Bytes;
 aCount:=Position;
end;

// A page from the bytes EncodeSyncPage wrote; false for bytes of another grid, contract, format or key, for a key outside
// of the grid, for values that cannot be (a ground of this layer apart from that of a valid column, or on the lowest
// layer, which holds that of the block; a height that is no number) and for bytes too few or too many
function TpvScene3DPlanetVolumeData.DecodeSyncPage(const aKey:TpvUInt32;const aBytes:TSyncBytes;const aCount:TpvSizeInt;
                                                   out aSync:TSyncPage):Boolean;
var Position:TpvSizeInt;
    Signature:TVolumeStreamSignature;
    Value32:TpvUInt32;
    ValueInt32:TpvInt32;
    ValueInt64:TpvInt64;
    Kind,Mode,Flag:TpvUInt8;
    PageX,PageY,PageZ,Count,Index,Column:TpvInt32;
    Sample:TSample;

 function Get(out aData;const aSize:TpvSizeInt):Boolean;
 begin
  result:=(aSize>=0) and ((Position+aSize)<=aCount);
  if result and (aSize>0) then begin
   Move(aBytes[Position],aData,aSize);
   inc(Position,aSize);
  end;
 end;

 function ValidHeight(const aHeight:TpvFloat):Boolean;
 begin
  result:=(PpvUInt32(@aHeight)^ and $7f800000)<>$7f800000;
 end;

begin
 result:=false;
 FillChar(aSync,SizeOf(TSyncPage),#0);
 for Index:=0 to PageSamples-1 do begin
  aSync.Carve[Index]:=SampleNever;
  aSync.Fill[Index]:=SampleNever;
  aSync.Delta[Index]:=0;
 end;
 Position:=0;

 // The head
 if (not Get(Signature,SizeOf(TVolumeStreamSignature))) or
    (Signature[0]<>SyncPageSignature[0]) or (Signature[1]<>SyncPageSignature[1]) or
    (Signature[2]<>SyncPageSignature[2]) or (Signature[3]<>SyncPageSignature[3]) then begin
  exit;
 end;
 if (not Get(Value32,SizeOf(TpvUInt32))) or (Value32<>SyncPageVersion) then begin
  exit;
 end;
 if (not Get(Value32,SizeOf(TpvUInt32))) or (Value32<>SyncPageContract) then begin
  exit;
 end;
 if (not Get(Value32,SizeOf(TpvUInt32))) or (Value32<>SyncPageFieldFormat) then begin
  exit;
 end;
 if (not Get(ValueInt32,SizeOf(TpvInt32))) or (ValueInt32<>fColumnResolution) then begin
  exit;
 end;
 if (not Get(ValueInt32,SizeOf(TpvInt32))) or (ValueInt32<>fCountLevels) then begin
  exit;
 end;
 if (not Get(ValueInt64,SizeOf(TpvInt64))) or (ValueInt64<>fBottomMicrometers) then begin
  exit;
 end;
 if (not Get(ValueInt64,SizeOf(TpvInt64))) or (ValueInt64<>fSpanMicrometers) then begin
  exit;
 end;
 if (not Get(Value32,SizeOf(TpvUInt32))) or (Value32<>aKey) then begin
  exit;
 end;
 KeyToPage(aKey,PageX,PageY,PageZ);
 if (PageX>=fPagesPerAxis) or (PageY>=fPagesPerAxis) or (PageZ>=fPageLayers) then begin
  exit;
 end;
 Count:=Min(PageSize,fCountLevels-(PageZ shl PageShift))*PageColumns;

 // The kind: untouched, or a page
 if not Get(Kind,SizeOf(TpvUInt8)) then begin
  exit;
 end;
 if Kind=0 then begin
  result:=Position=aCount;
  exit;
 end else if Kind<>1 then begin
  exit;
 end;

 // The fields
 if not Get(Mode,SizeOf(TpvUInt8)) then begin
  exit;
 end;
 case Mode of
  0:begin
  end;
  1,2:begin
   if Mode=1 then begin
    UniformSample(EntryAir,Sample);
   end else begin
    UniformSample(EntryEarth,Sample);
   end;
   for Index:=0 to Count-1 do begin
    aSync.Carve[Index]:=Sample.Carve;
    aSync.Fill[Index]:=Sample.Fill;
    aSync.Delta[Index]:=Sample.Delta;
   end;
  end;
  3:begin
   if (not Get(aSync.Carve[0],Count*SizeOf(TpvInt16))) or
      (not Get(aSync.Fill[0],Count*SizeOf(TpvInt16))) or
      (not Get(aSync.Delta[0],Count*SizeOf(TpvInt16))) then begin
    exit;
   end;
  end;
  else begin
   exit;
  end;
 end;

 // The color page
 if (not Get(Flag,SizeOf(TpvUInt8))) or (Flag>1) then begin
  exit;
 end;
 if Flag=1 then begin
  aSync.HasColor:=true;
  if (not Get(aSync.Color.Weights[0],Count*SizeOf(TMaterial))) or
     (not Get(aSync.Color.Grass[0],Count*SizeOf(TpvUInt8))) then begin
   exit;
  end;
 end;

 // The ground of the valid columns, then that of this layer apart from it
 if not Get(aSync.Valid,SizeOf(TpvUInt64)) then begin
  exit;
 end;
 for Column:=0 to PageColumns-1 do begin
  if (aSync.Valid and (TpvUInt64(1) shl Column))<>0 then begin
   if (not Get(aSync.BaseHeights[Column],SizeOf(TpvFloat))) or
      (not Get(aSync.BaseMaterials[Column],SizeOf(TMaterial))) or
      (not ValidHeight(aSync.BaseHeights[Column])) then begin
    exit;
   end;
  end;
 end;
 if (not Get(aSync.Exceptions,SizeOf(TpvUInt64))) or
    ((aSync.Exceptions and not aSync.Valid)<>0) or
    ((aSync.Exceptions<>0) and (PageZ=0)) then begin
  exit;
 end;
 for Column:=0 to PageColumns-1 do begin
  if (aSync.Exceptions and (TpvUInt64(1) shl Column))<>0 then begin
   if (not Get(aSync.Heights[Column],SizeOf(TpvFloat))) or
      (not Get(aSync.Materials[Column],SizeOf(TMaterial))) or
      (not ValidHeight(aSync.Heights[Column])) then begin
    exit;
   end;
  end;
 end;

 result:=Position=aCount;
end;

// Puts a page in place of the one at these coordinates, see LoadSyncPage: the pages it needs made first (the one of
// this layer, and below it one of layer zero that holds the ground of the block where this layer has a ground of its
// own and nothing is stored below it) and its color page, then the fields, the color page, the valid columns of the
// block anew from the fields of all its layers with their ground (from the data where it names it, else as it was,
// else from the maps), each other layer keeping a ground of its own, then the normals and the compaction
function TpvScene3DPlanetVolumeData.ApplySyncPage(const aPageX,aPageY,aPageZ:TpvInt32;const aSync:TSyncPage):Boolean;
var Block:PColumnBlock;
    Page,Other:PPage;
    OldValid,NewValid,Bit:TpvUInt64;
    OldHeights,NewHeights:THeights;
    OldMaterials,NewMaterials:TMaterials;
    Index,Count,PageZ,Column,OtherX,OtherY,OtherZ:TpvInt32;
    Slot:TpvUInt32;
    Untouched,MakeLower,BaseChanged:Boolean;
    Keys,Around:TPageKeys;
    CountAround,Missing:TpvSizeInt;
begin
 result:=false;
 if fTransactionActive or (fCountPendingBases>0) or (fCountPendingExceptions>0) then begin
  exit;
 end;
 Count:=Min(PageSize,fCountLevels-(aPageZ shl PageShift))*PageColumns;

 // An untouched page in place of an untouched entry changes nothing
 Untouched:=(not aSync.HasColor) and (aSync.Exceptions=0);
 if Untouched then begin
  for Index:=0 to Count-1 do begin
   if (aSync.Carve[Index]<>SampleNever) or (aSync.Fill[Index]<>SampleNever) or (aSync.Delta[Index]<>0) then begin
    Untouched:=false;
    break;
   end;
  end;
 end;
 if Untouched and ((GetEntry(aPageX,aPageY,aPageZ) and EntryPageMask)=EntryUntouched) then begin
  result:=true;
  exit;
 end;

 // The ground of the block as it is
 OldValid:=0;
 FillChar(OldHeights,SizeOf(THeights),#0);
 FillChar(OldMaterials,SizeOf(TMaterials),#0);
 Block:=ColumnBlock(aPageX,aPageY);
 if assigned(Block) then begin
  if assigned(Block^.First) then begin
   OldValid:=PageMaskBits(Block^.First);
   OldHeights:=Block^.First^.Heights;
   OldMaterials:=Block^.First^.Materials;
  end else if length(Block^.Detached)>0 then begin
   OldValid:=Block^.Detached[0].Valid;
   OldHeights:=Block^.Detached[0].Heights;
   OldMaterials:=Block^.Detached[0].Materials;
  end;
 end;

 // The pages and the color page it needs, all of them or none
 MakeLower:=false;
 if aSync.Exceptions<>0 then begin
  MakeLower:=true;
  for PageZ:=0 to aPageZ-1 do begin
   if assigned(FindPage(aPageX,aPageY,PageZ)) then begin
    MakeLower:=false;
    break;
   end;
  end;
 end;
 Missing:=0;
 if MakeLower then begin
  inc(Missing);
 end;
 if not assigned(FindPage(aPageX,aPageY,aPageZ)) then begin
  inc(Missing);
 end;
 if Missing>FreePageSlots then begin
  exit;
 end;
 if aSync.HasColor and
    ((not assigned(FindPage(aPageX,aPageY,aPageZ))) or (FindPage(aPageX,aPageY,aPageZ)^.ColorPage=ColorPageNone)) and
    (fColorPagePool.CountUsed>=fColorPagePool.MaximumSlots) then begin
  exit;
 end;
 if MakeLower and not assigned(AcquirePage(aPageX,aPageY,0,true)) then begin
  exit;
 end;
 Page:=AcquirePage(aPageX,aPageY,aPageZ,true);
 if not assigned(Page) then begin
  exit;
 end;
 Block:=ColumnBlock(aPageX,aPageY);

 // The color page
 if aSync.HasColor then begin
  if Page^.ColorPage=ColorPageNone then begin
   if not fColorPagePool.Allocate(Slot) then begin
    exit;
   end;
   Page^.ColorPage:=Slot+1;
  end;
  GetSlotColorPage(Page^.ColorPage-1)^:=aSync.Color;
 end else if Page^.ColorPage<>ColorPageNone then begin
  fColorPagePool.Release(Page^.ColorPage-1);
  Page^.ColorPage:=ColorPageNone;
 end;

 // The fields
 Page^.Carve:=aSync.Carve;
 Page^.Fill:=aSync.Fill;
 Page^.Delta:=aSync.Delta;

 // The valid columns from the fields of all layers, and their ground: from the data where it names it, else as it was,
 // else from the maps
 NewValid:=ColumnCoverage(aPageX,aPageY);
 BaseChanged:=NewValid<>OldValid;
 NewHeights:=OldHeights;
 NewMaterials:=OldMaterials;
 for Column:=0 to PageColumns-1 do begin
  Bit:=TpvUInt64(1) shl Column;
  if (NewValid and Bit)<>0 then begin
   if (aSync.Valid and Bit)<>0 then begin
    NewHeights[Column]:=aSync.BaseHeights[Column];
    NewMaterials[Column]:=aSync.BaseMaterials[Column];
   end else if (OldValid and Bit)=0 then begin
    NewHeights[Column]:=ColumnHeight((aPageX shl PageShift)+(Column and PageMask),(aPageY shl PageShift)+(Column shr PageShift));
    ColumnMaterial((aPageX shl PageShift)+(Column and PageMask),(aPageY shl PageShift)+(Column shr PageShift),NewMaterials[Column]);
   end;
   if ((OldValid and Bit)<>0) and
      ((PpvUInt32(@NewHeights[Column])^<>PpvUInt32(@OldHeights[Column])^) or
       not CompareMem(@NewMaterials[Column],@OldMaterials[Column],SizeOf(TMaterial))) then begin
    BaseChanged:=true;
   end;
  end;
 end;

 // Every stored page of the block with them: this layer with its own ground where the data names one, each other
 // layer keeping a ground of its own, each marked for the GPU with its data
 for PageZ:=0 to fPageLayers-1 do begin
  Other:=FindPage(aPageX,aPageY,PageZ);
  if not assigned(Other) then begin
   continue;
  end;
  for Column:=0 to PageColumns-1 do begin
   Bit:=TpvUInt64(1) shl Column;
   if (NewValid and Bit)<>0 then begin
    if Other=Page then begin
     if (aSync.Exceptions and Bit)<>0 then begin
      Other^.Heights[Column]:=aSync.Heights[Column];
      Other^.Materials[Column]:=aSync.Materials[Column];
     end else begin
      Other^.Heights[Column]:=NewHeights[Column];
      Other^.Materials[Column]:=NewMaterials[Column];
     end;
    end else if ((OldValid and Bit)=0) or
                ((PpvUInt32(@Other^.Heights[Column])^=PpvUInt32(@OldHeights[Column])^) and
                 CompareMem(@Other^.Materials[Column],@OldMaterials[Column],SizeOf(TMaterial))) then begin
     Other^.Heights[Column]:=NewHeights[Column];
     Other^.Materials[Column]:=NewMaterials[Column];
    end;
   end;
  end;
  SetPageMaskBits(Other,NewValid);
  MarkDirty(GetEntryPointer(aPageX,aPageY,PageZ,false),PageKey(aPageX,aPageY,PageZ),true);
 end;
 if assigned(Block) then begin
  Block^.Detached:=nil;
 end;

 // The normals of the page and of its neighbors, whose border values changed with it, and with another ground of the
 // block those of the whole ring of columns of pages around it
 Keys:=nil;
 SetLength(Keys,1);
 Keys[0]:=PageKey(aPageX,aPageY,aPageZ);
 CountAround:=PagesAround(Keys,1,Around);
 if BaseChanged then begin
  Keys[0]:=PageKey(aPageX,aPageY,0);
  RefreshColumnNormals(Keys,1,Around,CountAround);
 end else begin
  for Index:=0 to CountAround-1 do begin
   KeyToPage(Around[Index],OtherX,OtherY,OtherZ);
   UpdatePageNormals(OtherX,OtherY,OtherZ);
  end;
 end;

 // Given up where it says nothing a uniform entry would not (never where the ground of the block would be lost)
 ReserveCompaction(1);
 CompactPage(aPageX,aPageY,aPageZ);

 result:=true;
end;

// The hash of a page, see the declaration
function TpvScene3DPlanetVolumeData.SyncPageHash(const aKey:TpvUInt32):TpvUInt64;
var Sync:TSyncPage;
    Bytes:TSyncBytes;
    Count:TpvSizeInt;
    PageX,PageY,PageZ:TpvInt32;
begin
 result:=0;
 KeyToPage(aKey,PageX,PageY,PageZ);
 if (PageX>=fPagesPerAxis) or (PageY>=fPagesPerAxis) or (PageZ>=fPageLayers) then begin
  exit;
 end;
 if CaptureSyncPage(PageX,PageY,PageZ,Sync) then begin
  EncodeSyncPage(aKey,@Sync,false,Bytes,Count);
  result:=TpvHashXXHash64.Process(@Bytes[0],Count,0);
  // Zero stands for untouched alone
  if result=0 then begin
   result:=1;
  end;
 end;
end;

// Whether a page is untouched as SyncPageHash sees it, without copying it
function TpvScene3DPlanetVolumeData.SyncPageUntouched(const aKey:TpvUInt32):Boolean;
var PageX,PageY,PageZ,Index,Count,Column:TpvInt32;
    Entry:TpvUInt32;
    Page,First:PPage;
    Bit:TpvUInt64;
begin
 result:=true;
 KeyToPage(aKey,PageX,PageY,PageZ);
 if (PageX>=fPagesPerAxis) or (PageY>=fPagesPerAxis) or (PageZ>=fPageLayers) then begin
  exit;
 end;
 Entry:=GetEntry(PageX,PageY,PageZ) and EntryPageMask;
 if Entry=EntryUntouched then begin
  exit;
 end;
 if Entry<EntryFirstPage then begin
  // All air or all earth
  result:=false;
  exit;
 end;
 Page:=GetSlotPage(Entry-EntryFirstPage);
 if Page^.ColorPage<>ColorPageNone then begin
  result:=false;
  exit;
 end;
 Count:=Min(PageSize,fCountLevels-(PageZ shl PageShift))*PageColumns;
 for Index:=0 to Count-1 do begin
  if (Page^.Carve[Index]<>SampleNever) or (Page^.Fill[Index]<>SampleNever) or (Page^.Delta[Index]<>0) then begin
   result:=false;
   exit;
  end;
 end;
 First:=ColumnBlock(PageX,PageY)^.First;
 if assigned(First) and (First<>Page) then begin
  for Column:=0 to PageColumns-1 do begin
   Bit:=TpvUInt64(1) shl Column;
   if ((PageMaskBits(First) and Bit)<>0) and
      ((PpvUInt32(@Page^.Heights[Column])^<>PpvUInt32(@First^.Heights[Column])^) or
       not CompareMem(@Page^.Materials[Column],@First^.Materials[Column],SizeOf(TMaterial))) then begin
    result:=false;
    exit;
   end;
  end;
 end;
end;

// The keys of the pages that are not untouched from aCursor on, see the declaration: row by row of pages in the order of
// the keys (layer, then y, then x), rows of tiles without any table and tiles without table skipped whole
function TpvScene3DPlanetVolumeData.NextSyncPageKeys(var aCursor:TpvUInt64;const aMaximum:TpvSizeInt;var aKeys:TpvUInt32DynamicArray):TpvSizeInt;
var Rows:array of Boolean;
    EndCursor:TpvUInt64;
    PageX,PageY,PageZ,TileX,TileY:TpvInt32;
    Table:PTileTable;
    Key,Entry:TpvUInt32;
begin
 result:=0;
 EndCursor:=TpvUInt64(fPageLayers) shl KeyShiftZ;
 if (aMaximum<=0) or (aCursor>=EndCursor) then begin
  aCursor:=Max(aCursor,EndCursor);
  SetLength(aKeys,0);
  exit;
 end;

 // The rows of tiles with any table
 Rows:=nil;
 SetLength(Rows,fTileMapResolution);
 for TileY:=0 to fTileMapResolution-1 do begin
  Rows[TileY]:=false;
  for TileX:=0 to fTileMapResolution-1 do begin
   if assigned(fTileTables[(TileY*fTileMapResolution)+TileX]) then begin
    Rows[TileY]:=true;
    break;
   end;
  end;
 end;

 // From the cursor on, a place beyond the end of a row or of a layer taken as the beginning of the next one
 PageX:=aCursor and KeyMask;
 PageY:=(aCursor shr KeyShiftY) and KeyMask;
 PageZ:=aCursor shr KeyShiftZ;
 if PageX>=fPagesPerAxis then begin
  PageX:=0;
  inc(PageY);
 end;
 if PageY>=fPagesPerAxis then begin
  PageY:=0;
  inc(PageZ);
 end;
 while PageZ<fPageLayers do begin
  while PageY<fPagesPerAxis do begin
   TileY:=PageY div fPagesPerTileAxis;
   if not Rows[TileY] then begin
    PageY:=(TileY+1)*fPagesPerTileAxis;
    PageX:=0;
    continue;
   end;
   while PageX<fPagesPerAxis do begin
    TileX:=PageX div fPagesPerTileAxis;
    Table:=fTileTables[(TileY*fTileMapResolution)+TileX];
    if not assigned(Table) then begin
     PageX:=(TileX+1)*fPagesPerTileAxis;
     continue;
    end;
    Entry:=Table^.Entries[(((PageZ*fPagesPerTileAxis)+(PageY mod fPagesPerTileAxis))*fPagesPerTileAxis)+(PageX mod fPagesPerTileAxis)] and
           EntryPageMask;
    if Entry<>EntryUntouched then begin
     Key:=PageKey(PageX,PageY,PageZ);
     if not SyncPageUntouched(Key) then begin
      if length(aKeys)<=result then begin
       SetLength(aKeys,Min(aMaximum,(result*2)+256));
      end;
      aKeys[result]:=Key;
      inc(result);
      if result>=aMaximum then begin
       aCursor:=TpvUInt64(Key)+1;
       SetLength(aKeys,result);
       exit;
      end;
     end;
    end;
    inc(PageX);
   end;
   PageX:=0;
   inc(PageY);
  end;
  PageY:=0;
  inc(PageZ);
 end;
 aCursor:=EndCursor;
 SetLength(aKeys,result);
end;

// The keys whose hash may have changed, see the declaration
function TpvScene3DPlanetVolumeData.TakeSyncKeys(var aKeys:TpvUInt32DynamicArray):TpvSizeInt;
var Keys,Blocks,Sorted:TPageKeys;
    Count,CountBlocks,Index:TpvSizeInt;
    PageX,PageY,PageZ,Layer:TpvInt32;

 procedure Add(const aKey:TpvUInt32);
 begin
  if length(Keys)<=Count then begin
   SetLength(Keys,(Count*2)+256);
  end;
  Keys[Count]:=aKey;
  inc(Count);
 end;

begin
 SetLength(aKeys,0);
 if fSyncAll then begin
  fSyncAll:=false;
  fSyncKeys:=nil;
  fCountSyncKeys:=0;
  result:=-1;
  exit;
 end;
 if fCountSyncKeys=0 then begin
  result:=0;
  exit;
 end;

 // The pages noted, and every page of their blocks that is not an untouched entry
 Keys:=nil;
 Count:=0;
 Blocks:=nil;
 SetLength(Blocks,fCountSyncKeys);
 for Index:=0 to fCountSyncKeys-1 do begin
  KeyToPage(fSyncKeys[Index],PageX,PageY,PageZ);
  if (PageX<fPagesPerAxis) and (PageY<fPagesPerAxis) and (PageZ<fPageLayers) then begin
   Add(fSyncKeys[Index]);
  end;
  Blocks[Index]:=fSyncKeys[Index] and ((TpvUInt32(1) shl KeyShiftZ)-1);
 end;
 CountBlocks:=SortUniqueKeys(Blocks,fCountSyncKeys,Sorted);
 for Index:=0 to CountBlocks-1 do begin
  KeyToPage(Sorted[Index],PageX,PageY,PageZ);
  if (PageX<fPagesPerAxis) and (PageY<fPagesPerAxis) and assigned(GetTileTable(PageX,PageY,false)) then begin
   for Layer:=0 to fPageLayers-1 do begin
    if (GetEntry(PageX,PageY,Layer) and EntryPageMask)<>EntryUntouched then begin
     Add(PageKey(PageX,PageY,Layer));
    end;
   end;
  end;
 end;
 fCountSyncKeys:=0;

 // Each once, sorted
 result:=SortUniqueKeys(Keys,Count,Sorted);
 SetLength(aKeys,result);
 for Index:=0 to result-1 do begin
  aKeys[Index]:=Sorted[Index];
 end;
end;

// A page for another copy of the volume: the size of its bytes, its bytes (see EncodeSyncPage) and their xxHash64
function TpvScene3DPlanetVolumeData.SaveSyncPage(const aKey:TpvUInt32;const aStream:TStream):Boolean;
var Sync:TSyncPage;
    Bytes:TSyncBytes;
    Count:TpvSizeInt;
    Size:TpvUInt32;
    Hash:TpvUInt64;
    PageX,PageY,PageZ:TpvInt32;
begin
 result:=false;
 KeyToPage(aKey,PageX,PageY,PageZ);
 if (PageX>=fPagesPerAxis) or (PageY>=fPagesPerAxis) or (PageZ>=fPageLayers) then begin
  exit;
 end;
 if CaptureSyncPage(PageX,PageY,PageZ,Sync) then begin
  EncodeSyncPage(aKey,@Sync,true,Bytes,Count);
 end else begin
  EncodeSyncPage(aKey,nil,true,Bytes,Count);
 end;
 Hash:=TpvHashXXHash64.Process(@Bytes[0],Count,0);
 Size:=Count;
 aStream.WriteBuffer(Size,SizeOf(TpvUInt32));
 aStream.WriteBuffer(Bytes[0],Count);
 aStream.WriteBuffer(Hash,SizeOf(TpvUInt64));
 result:=true;
end;

// A page as SaveSyncPage wrote it, read whole and checked before anything is changed, see the declaration
function TpvScene3DPlanetVolumeData.LoadSyncPage(const aKey:TpvUInt32;const aStream:TStream):Boolean;
var Sync:TSyncPage;
    Bytes:TSyncBytes;
    Size:TpvUInt32;
    Hash:TpvUInt64;
    PageX,PageY,PageZ:TpvInt32;
begin
 result:=false;
 KeyToPage(aKey,PageX,PageY,PageZ);
 if (PageX>=fPagesPerAxis) or (PageY>=fPagesPerAxis) or (PageZ>=fPageLayers) or fTransactionActive then begin
  exit;
 end;
 if (aStream.Read(Size,SizeOf(TpvUInt32))<>SizeOf(TpvUInt32)) or (Size<SizeOf(TVolumeStreamSignature)) or
    (Size>SyncPageMaximumBytes) then begin
  exit;
 end;
 Bytes:=nil;
 SetLength(Bytes,Size);
 if (aStream.Read(Bytes[0],Size)<>TpvInt64(Size)) or
    (aStream.Read(Hash,SizeOf(TpvUInt64))<>SizeOf(TpvUInt64)) or
    (Hash<>TpvHashXXHash64.Process(@Bytes[0],Size,0)) then begin
  exit;
 end;
 if not DecodeSyncPage(aKey,Bytes,Size,Sync) then begin
  exit;
 end;
 result:=ApplySyncPage(PageX,PageY,PageZ,Sync);
end;

end.

