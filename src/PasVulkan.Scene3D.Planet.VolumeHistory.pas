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
unit PasVulkan.Scene3D.Planet.VolumeHistory;
{$i PasVulkan.inc}
{$ifndef fpc}
 {$ifdef conditionalexpressions}
  {$if CompilerVersion>=24.0}
   {$legacyifend on}
  {$ifend}
 {$endif}
{$endif}

// The history of the volume of a planet: what was done to it, in order, by whom, and what of it is still active.
//
// Events. Every change of the volume is an event of the log: a stroke, the undo of a journal, making a journal
// permanent, forgetting the floor levels of a flattening, or the end of a gesture. Events are ordered by
// (epoch, revision, part): a revision is one commit of the world, which can have several parts (a door action is one
// revision with a part for each of its strokes), each with its own operation id (never reused). A stroke carries
// what was asked for in canonical units (micrometers for lengths, millionths for numbers without unit, Q2.30 for
// directions, turns as 32 bit for angles; see TpvScene3DPlanetVolumeCanonicalStroke), so that every machine works on
// the same bits, the key of its gesture (the player and the number of the gesture, independent of any local id of a
// tool), and the journal it belongs to (zero for a permanent change).
//
// Effects. With every stroke the pages it changed and each sample it changed (its value before and after) are kept.
// The current volume is the state after all events; the state before any event follows from it by putting the
// values before back for the events after it, from the last to the first, which is exact whatever the storage of the
// pages. Undoing a journal therefore needs no full snapshot: the pages the journal and everything that depends on it
// touched are put back to the state before the first event of the journal, and the events after it that are not
// undone are run again in their order (see PlanUndo). What the events read besides what they write is a page around
// what they write (the gradient and the reach of the brushes). Heights and materials belong to whole columns. Each
// stroke keeps the map of its own input, also for columns that already had a basis, and the bases it can put back.
//
// Journals. A journal is created active by the first stroke with its id and ends either undone or permanent; both
// are final. New journal ids come from one counter (NextJournalID), which is saved and never goes back, so that an id
// below it without an entry is known as finished. Journals imported from saves of the first format live in a name
// space of their own (Legacy), taken back sample by sample as before.
//
// Folding. Events before a fold point whose journals are final at the status revision of the fold are taken out of
// the log: their effects stay in the volume and their samples are dropped. A fold is refused where a journal still
// active has events before the point.
//
// Requests. What players ask for comes with an identity that stays the same over a new connection (player, series,
// number). Per series the history keeps the highest number answered without gap, the numbers answered above it, the
// answers of a window below it and the requests accepted and not answered yet (reservations, with their whole
// canonical payload), so that a request sent again gets the same answer and is never carried out twice, also after a
// fold and after loading. Every answer gets the next number of the answer sequence, which is separate from the
// revision of the world (a failed request changes no revision).
//
// This unit knows nothing of Vulkan and of the volume data beyond page keys, samples and column bases, so it can be tested on
// its own.

interface

uses SysUtils,
     Classes,
     Math,
     PasVulkan.Types,
     PasVulkan.Math,
     PasVulkan.Math.Double,
     PasVulkan.Scene3D.Planet.Volume;

type // Raised for a history that cannot be read or a rule that was broken
     EpvScene3DPlanetVolumeHistory=class(Exception);

     // A player and the number of one of its gestures (zero for none)
     TpvScene3DPlanetVolumeGestureKey=record
      Player:TpvUInt64;
      Serial:TpvUInt64;
     end;

     // Who asked for a change: a player, its series of requests (lasting per player and world) and the number within it;
     // all zero for a change of the world itself
     TpvScene3DPlanetVolumeRequestID=record
      Player:TpvUInt64;
      Series:TpvUInt64;
      Number:TpvUInt64;
     end;

     // What an event does; the ordinals are saved
     TpvScene3DPlanetVolumeEventKind=
      (
       Stroke=0,
       Undo=1,
       ForgetJournal=2,
       ForgetFlatten=3,
       GestureEnd=4
      );

     // What a request asks for; the ordinals are saved. A transaction is a door action: several parts carried out in
     // one revision or not at all.
     TpvScene3DPlanetVolumeRequestKind=
      (
       Stroke=0,
       Undo=1,
       ForgetFlatten=2,
       ForgetJournal=3,
       Transaction=4,
       GestureEnd=5
      );

     // The state of a journal; the ordinals are saved. Undone and permanent are final; aborted is a journal id handed
     // out for a request that never took effect.
     TpvScene3DPlanetVolumeJournalStatus=
      (
       Active=0,
       Undone=1,
       Permanent=2,
       Aborted=3
      );

     // Why a request was refused or failed; the ordinals are saved and sent
     TpvScene3DPlanetVolumeRefusal=
      (
       None=0,
       AlreadyUndone=1,      // the journal was undone before
       AlreadyPermanent=2,   // the journal was made permanent before
       Finished=3,           // the journal id was handed out and is done (folded, aborted or never used)
       Unknown=4,            // no such journal
       Exhausted=5,          // no journal id left
       TooOld=6,             // the number lies below the window of answers kept
       TooFarAhead=7,        // the number lies more than the window above the highest one answered without gap
       Conflict=8,           // the same number with another content
       NotRecoverable=9,     // a request accepted before a restart whose payload cannot be read any more
       GestureEnded=10,      // a continuation of a gesture that ended
       Busy=11,              // not accepted now (the queue is full), nothing kept: may be sent again
       PagesLimit=12,        // more pages than the volume may have
       Discarded=13,         // given up by whoever asked for it before it was accepted
       Failed=14,            // the batch did not complete or did not come back as expected
       Invalid=15            // a payload that does not describe a valid request
      );

     // The final answer to a request; the ordinals are saved and sent
     TpvScene3DPlanetVolumeAnswerState=
      (
       Done=0,
       Rejected=1,
       Failed=2
      );

     { TpvScene3DPlanetVolumeCanonicalStroke }

     // A stroke in the units every machine works on: lengths and places in micrometers (places planet-local, from the
     // center), numbers without unit in millionths, directions as Q2.30, the rotation of a brush shape in turns (a full
     // turn is 2^32). Packed and of a fixed layout, as it is saved, sent and hashed as it is.
     TpvScene3DPlanetVolumeCanonicalStroke=packed record
      public
       const MaximumWay=8;
             // Micrometers per meter, millionths per one, and the one of a direction
             MicrometersPerMeter=1000000;
             DirectionOne=TpvInt64(1) shl 30;
      public
       Kind:TpvUInt8;
       Form:TpvUInt8;
       Reserved0:TpvUInt16;
       Flags:TpvUInt32;
       CountWay:TpvInt32;
       StrokeID:TpvUInt32;
       Position:array[0..2] of TpvInt64;
       PreviousPosition:array[0..2] of TpvInt64;
       Way:array[0..MaximumWay-1,0..2] of TpvInt64;
       Normal:array[0..2] of TpvInt32;
       MaskBits:TpvUInt32;
       Radius:TpvInt64;
       Inner:TpvInt64;
       Value:TpvInt64;
       Amount:TpvInt64;
       Start:TpvInt64;
       Opposite:TpvInt64;
       Plate:TpvInt64;
       JournalID:TpvUInt64;
       Shape:TpvInt32;
       ShapeSoft:TpvInt32;
       ShapeRotation:TpvUInt32;
       FormSteps:TpvInt32;
       AxisX:array[0..2] of TpvInt32;
       AxisY:array[0..2] of TpvInt32;
       AxisZ:array[0..2] of TpvInt32;
       Reserved1:TpvUInt32;
       FormSize:array[0..2] of TpvInt64;
     end;
     PpvScene3DPlanetVolumeCanonicalStroke=^TpvScene3DPlanetVolumeCanonicalStroke;

     // Additional limits of the planet where a reserved stroke would run.
     TpvScene3DPlanetVolumeValidateStrokeEvent=function(const aStroke:TpvScene3DPlanetVolumeCanonicalStroke):Boolean of object;

     // The key of a page of the volume (see TpvScene3DPlanetVolumeData.PageKey)
     TpvScene3DPlanetVolumePageKeys=array of TpvUInt32;

     // One sample an event changed: the key of its page, its index there, and its three fields before and after
     TpvScene3DPlanetVolumeSampleChange=packed record
      Key:TpvUInt32;
      SampleIndex:TpvUInt16;
      Before:array[0..2] of TpvInt16;
      After:array[0..2] of TpvInt16;
     end;
     PpvScene3DPlanetVolumeSampleChange=^TpvScene3DPlanetVolumeSampleChange;
     TpvScene3DPlanetVolumeSampleChanges=array of TpvScene3DPlanetVolumeSampleChange;

     // One event of the log (see the unit comment): its order, its identities, what it does, and for a stroke the pages
     // it changed and its samples before and after
     TpvScene3DPlanetVolumeEvent=record
      OperationID:TpvUInt64;
      Revision:TpvUInt64;
      Part:TpvUInt32;
      Kind:TpvScene3DPlanetVolumeEventKind;
      Request:TpvScene3DPlanetVolumeRequestID;
      Gesture:TpvScene3DPlanetVolumeGestureKey;
      // The journal of a stroke (zero for a permanent one), the journal an undo or a permanence is about
      JournalID:TpvUInt64;
      Legacy:Boolean;
      // Whether the stroke begins a new press of its gesture (a smoothing with FlagRestart, a flattening after its
      // floor levels were forgotten)
      Stroke:TpvScene3DPlanetVolumeCanonicalStroke;
      Pages:TpvScene3DPlanetVolumePageKeys;
      CountPages:TpvSizeInt;
      Changes:TpvScene3DPlanetVolumeSampleChanges;
      CountChanges:TpvSizeInt;
      // Input map at the time of the stroke, then the bases and per-page exceptions from before the stroke.
      // An undo can change which stroke is the first writer in a column and therefore needs all three.
      Inputs,BeforeBases,BeforeExceptions:TpvScene3DPlanetVolumeData.TColumnBases;
     end;
     PpvScene3DPlanetVolumeEvent=^TpvScene3DPlanetVolumeEvent;
     TpvScene3DPlanetVolumeEvents=array of TpvScene3DPlanetVolumeEvent;

     // The record of a journal: its id and name space, its state, the revision that state was set at, the fold point
     // its events before were folded at (zero for none), and how many events of it the log still holds
     TpvScene3DPlanetVolumeJournalRecord=record
      ID:TpvUInt64;
      Legacy:Boolean;
      Status:TpvScene3DPlanetVolumeJournalStatus;
      StatusRevision:TpvUInt64;
      FoldedAt:TpvUInt64;
      CountEvents:TpvSizeInt;
     end;
     PpvScene3DPlanetVolumeJournalRecord=^TpvScene3DPlanetVolumeJournalRecord;
     TpvScene3DPlanetVolumeJournalRecords=array of TpvScene3DPlanetVolumeJournalRecord;

     // One part of a request: what it asks for and, for a stroke, the stroke, else the journal it is about
     TpvScene3DPlanetVolumeRequestPart=record
      Kind:TpvScene3DPlanetVolumeRequestKind;
      Gesture:TpvScene3DPlanetVolumeGestureKey;
      JournalID:TpvUInt64;
      Stroke:TpvScene3DPlanetVolumeCanonicalStroke;
     end;
     PpvScene3DPlanetVolumeRequestPart=^TpvScene3DPlanetVolumeRequestPart;
     TpvScene3DPlanetVolumeRequestParts=array of TpvScene3DPlanetVolumeRequestPart;

     // A whole request: its identity, its kind (a transaction for a door action, else that of its one part), the id of
     // its transaction (zero for none) and its parts in order
     TpvScene3DPlanetVolumeRequest=record
      ID:TpvScene3DPlanetVolumeRequestID;
      Kind:TpvScene3DPlanetVolumeRequestKind;
      TransactionID:TpvUInt64;
      Parts:TpvScene3DPlanetVolumeRequestParts;
     end;
     PpvScene3DPlanetVolumeRequest=^TpvScene3DPlanetVolumeRequest;
     TpvScene3DPlanetVolumeRequests=array of TpvScene3DPlanetVolumeRequest;

     // The final answer to a request: its state, why where refused or failed, its number in the answer sequence, the
     // revision of the world it took effect in (zero for none), the journal id it was given (zero for none), and the
     // highest number of its series answered without gap at the time where it is about the window
     TpvScene3DPlanetVolumeAnswer=record
      State:TpvScene3DPlanetVolumeAnswerState;
      Refusal:TpvScene3DPlanetVolumeRefusal;
      AnswerNumber:TpvUInt64;
      Revision:TpvUInt64;
      JournalID:TpvUInt64;
      Highest:TpvUInt64;
     end;

     // An answer with the request it answers, as handed to whoever sends the answers on
     TpvScene3DPlanetVolumeAnswerRecord=record
      ID:TpvScene3DPlanetVolumeRequestID;
      Answer:TpvScene3DPlanetVolumeAnswer;
     end;
     PpvScene3DPlanetVolumeAnswerRecord=^TpvScene3DPlanetVolumeAnswerRecord;
     TpvScene3DPlanetVolumeAnswerRecords=array of TpvScene3DPlanetVolumeAnswerRecord;

     // What became of a request offered to the history (see AcceptRequest): accepted as new work (to be carried out),
     // bound to work accepted before with the same number and content (one answer follows), answered before (the old
     // answer), refused at once (an answer of its own, nothing kept), or not accepted now (busy, nothing kept)
     TpvScene3DPlanetVolumeAcceptance=
      (
       Accepted=0,
       Bound=1,
       Answered=2,
       Refused=3,
       Busy=4
      );

     // A request accepted and not answered yet, or answered and kept at its place until all before it are answered: its
     // number of acceptance (without gap), its identity, kind and gesture (kept apart from the payload, so that a damaged
     // payload is still told whose it was), the hash of its content, its canonical payload (empty where it could not be
     // read after a restart), whether it is answered and the answer
     TpvScene3DPlanetVolumeReservation=record
      AcceptNumber:TpvUInt64;
      ID:TpvScene3DPlanetVolumeRequestID;
      Kind:TpvScene3DPlanetVolumeRequestKind;
      Gesture:TpvScene3DPlanetVolumeGestureKey;
      ContentHash:TpvUInt64;
      Payload:TBytes;
      Answered:Boolean;
      Answer:TpvScene3DPlanetVolumeAnswer;
     end;
     PpvScene3DPlanetVolumeReservation=^TpvScene3DPlanetVolumeReservation;
     TpvScene3DPlanetVolumeReservations=array of TpvScene3DPlanetVolumeReservation;

     // A number answered within the window of a series: the number, the hash of its content and its answer
     TpvScene3DPlanetVolumeAnswered=record
      Number:TpvUInt64;
      ContentHash:TpvUInt64;
      Answer:TpvScene3DPlanetVolumeAnswer;
     end;
     PpvScene3DPlanetVolumeAnswered=^TpvScene3DPlanetVolumeAnswered;
     TpvScene3DPlanetVolumeAnsweredList=array of TpvScene3DPlanetVolumeAnswered;

     // What is kept of a series of requests: the player and the series, the highest number answered without gap, and
     // the numbers answered (above that one, and a window below it), sorted by number
     TpvScene3DPlanetVolumeSeries=record
      Player:TpvUInt64;
      Series:TpvUInt64;
      Highest:TpvUInt64;
      Answered:TpvScene3DPlanetVolumeAnsweredList;
      CountAnswered:TpvSizeInt;
     end;
     PpvScene3DPlanetVolumeSeries=^TpvScene3DPlanetVolumeSeries;
     TpvScene3DPlanetVolumeSeriesList=array of TpvScene3DPlanetVolumeSeries;

     // Grows a set of page keys by what is read around it (for each key the keys of the pages a stroke writing it reads
     // as well); the keys are added at the end, doubles are allowed
     TpvScene3DPlanetVolumeReadPagesEvent=procedure(const aKey:TpvUInt32;var aKeys:TpvScene3DPlanetVolumePageKeys;var aCount:TpvSizeInt) of object;

     // What undoing a journal takes (see PlanUndo): the index of the first event put back, the events whose samples are
     // put back (the indices, from the last to the first), the events run again after that (in their order), and the
     // pages concerned (sorted, each once)
     TpvScene3DPlanetVolumeUndoPlan=record
      First:TpvSizeInt;
      Revert:array of TpvSizeInt;
      CountRevert:TpvSizeInt;
      Replay:array of TpvSizeInt;
      CountReplay:TpvSizeInt;
      Pages:TpvScene3DPlanetVolumePageKeys;
      CountPages:TpvSizeInt;
     end;

     { TpvScene3DPlanetVolumeHistory }

     // The history of the volume of a planet, see the unit comment
     TpvScene3DPlanetVolumeHistory=class
      public
       // The version of the saved history
       //const StreamVersion=1;
       const StreamVersion=2;
             // The depth of the queue of the operations of the volume, a constant of the protocol: the window of numbers a
             // series may run ahead of its highest one answered without gap, and the window of answers kept below it
             QueueDepth=256;
       type PRevisionMark=^TRevisionMark;
            TRevisionMark=record
             Revision:TpvUInt64;
             AnswerNumber:TpvUInt64;
            end;
      private
       fEpoch:TpvUInt64;
       fRevision:TpvUInt64;
       fAnswerNumber:TpvUInt64;
       fNextJournalID:TpvUInt64;
       // Journal ids below this one without a record are closed (handed out by a history given up, as on a change of
       // the grid), not unused ones that may still begin; 0 for none
       fClosedJournalIDsBelow:TpvUInt64;
       fNextOperationID:TpvUInt64;
       fNextAcceptNumber:TpvUInt64;
       fFoldPoint:TpvUInt64;
       fFoldStatusRevision:TpvUInt64;
       fFirstUnsentRevision:TpvUInt64; // session only, zero away from a host, unchanged by Clear and TakeLoaded
       fEvents:TpvScene3DPlanetVolumeEvents;
       fCountEvents:TpvSizeInt;
       fJournals:TpvScene3DPlanetVolumeJournalRecords;
       fCountJournals:TpvSizeInt;
       fSeries:TpvScene3DPlanetVolumeSeriesList;
       fCountSeries:TpvSizeInt;
       fReservations:TpvScene3DPlanetVolumeReservations;
       fCountReservations:TpvSizeInt;
       // The answers given by commits (see CommitRevision), not yet taken
       fCommittedAnswers:TpvScene3DPlanetVolumeAnswerRecords;
       fCountCommittedAnswers:TpvSizeInt;
       // The commit being built: the events of its parts and the journals it changes
       fCommitOpen:Boolean;
       fCommitEvents:TpvScene3DPlanetVolumeEvents;
       fCountCommitEvents:TpvSizeInt;
       function CheckJournalPart(const aKind:TpvScene3DPlanetVolumeEventKind;const aJournalID:TpvUInt64;
                                 const aLegacy:Boolean;const aCount:TpvSizeInt):TpvScene3DPlanetVolumeRefusal;
       function FindJournalIndex(const aID:TpvUInt64;const aLegacy:Boolean):TpvSizeInt;
       function AddJournal(const aID:TpvUInt64;const aLegacy:Boolean):PpvScene3DPlanetVolumeJournalRecord;
       function FindSeriesIndex(const aPlayer,aSeries:TpvUInt64):TpvSizeInt;
       function GetSeries(const aPlayer,aSeries:TpvUInt64):PpvScene3DPlanetVolumeSeries;
       function FindAnsweredIndex(const aSeries:PpvScene3DPlanetVolumeSeries;const aNumber:TpvUInt64):TpvSizeInt;
       function FindReservationIndex(const aID:TpvScene3DPlanetVolumeRequestID):TpvSizeInt;
       //procedure NoteAnswered(const aID:TpvScene3DPlanetVolumeRequestID;const aContentHash:TpvUInt64;const aAnswer:TpvScene3DPlanetVolumeAnswer);
       procedure NoteAnswered(const aID:TpvScene3DPlanetVolumeRequestID;const aContentHash:TpvUInt64;var aAnswer:TpvScene3DPlanetVolumeAnswer);
       procedure PublishAnswer(const aIndex:TpvSizeInt;const aState:TpvScene3DPlanetVolumeAnswerState;
                               const aRefusal:TpvScene3DPlanetVolumeRefusal;const aRevision,aJournalID:TpvUInt64);
       procedure DropAnsweredPrefix;
       procedure LoadChecked(const aStream:TStream;const aBounded:Boolean);
       procedure ReadHistory(const aStream:TStream);
       function AcceptEncoded(const aID:TpvScene3DPlanetVolumeRequestID;const aKind:TpvScene3DPlanetVolumeRequestKind;
                              const aGesture:TpvScene3DPlanetVolumeGestureKey;const aPayload:TBytes;
                              const aQueueFull:Boolean;out aAnswer:TpvScene3DPlanetVolumeAnswer):TpvScene3DPlanetVolumeAcceptance;
       function GetEvent(const aIndex:TpvSizeInt):PpvScene3DPlanetVolumeEvent;
       function GetJournal(const aIndex:TpvSizeInt):PpvScene3DPlanetVolumeJournalRecord;
       function GetSeriesByIndex(const aIndex:TpvSizeInt):PpvScene3DPlanetVolumeSeries;
       function GetReservation(const aIndex:TpvSizeInt):PpvScene3DPlanetVolumeReservation;
      public
       constructor Create; reintroduce;
       destructor Destroy; override;
       procedure Clear;
       procedure Assign(const aFrom:TpvScene3DPlanetVolumeHistory);
       // Canonical units
       class function MetersToMicrometers(const aValue:TpvDouble):TpvInt64; static;
       class function MicrometersToMeters(const aValue:TpvInt64):TpvDouble; static;
       class function DirectionToQ30(const aValue:TpvDouble):TpvInt32; static;
       class function Q30ToDirection(const aValue:TpvInt32):TpvDouble; static;
       class function RadiansToTurns(const aValue:TpvDouble):TpvUInt32; static;
       class function TurnsToRadians(const aValue:TpvUInt32):TpvDouble; static;
       // The hash of the canonical payload of a request (see EncodeRequest)
       class function HashBytes(const aBytes:TBytes):TpvUInt64; static;
       // The canonical bytes of a request and back (false where they describe none)
       class function EncodeRequest(const aRequest:TpvScene3DPlanetVolumeRequest):TBytes; static;
       class function DecodeRequest(const aBytes:TBytes;out aRequest:TpvScene3DPlanetVolumeRequest):Boolean; static;
       // The same shape and stroke checks for a new request and one recovered from its reservation.
       // The optional callback may further restrict each stroke to this planet.
       //class function ValidRequest(const aRequest:TpvScene3DPlanetVolumeRequest):Boolean; static;
       class function ValidRequest(const aRequest:TpvScene3DPlanetVolumeRequest;
                                   const aValidateStroke:TpvScene3DPlanetVolumeValidateStrokeEvent=nil):Boolean; static;
       // Identities
       class function SameRequestID(const aA,aB:TpvScene3DPlanetVolumeRequestID):Boolean; static;
       class function SameGesture(const aA,aB:TpvScene3DPlanetVolumeGestureKey):Boolean; static;
       class function NoGesture(const aGesture:TpvScene3DPlanetVolumeGestureKey):Boolean; static;
       class function NoRequest(const aID:TpvScene3DPlanetVolumeRequestID):Boolean; static;
       // Journal ids: a new one (false where none is left), whether an id was handed out, and what a request about a
       // journal would get (Refusal None where it may go on; a stroke may only add to an active journal or begin one
       // handed out and not used yet)
       function AllocateJournalID(out aID:TpvUInt64):Boolean;
       // Takes the ids up to aID as handed out (by another copy of the history that hands them out): the counter at least
       // aID+1; false for the id 0
       function AdoptJournalID(const aID:TpvUInt64):Boolean;
       // Takes the journal ids of a history given up over (as on a change of the grid): the counter at least aNext, in
       // constant time, and every id below it without a record closed
       procedure CloseJournalIDsBelow(const aNext:TpvUInt64);
       function JournalHandedOut(const aID:TpvUInt64):Boolean;
       function FindJournal(const aID:TpvUInt64;const aLegacy:Boolean):PpvScene3DPlanetVolumeJournalRecord;
       function CheckControl(const aKind:TpvScene3DPlanetVolumeEventKind;const aJournalID:TpvUInt64;const aLegacy:Boolean):TpvScene3DPlanetVolumeRefusal;
       function CheckStrokeJournal(const aJournalID:TpvUInt64;const aLegacy:Boolean):TpvScene3DPlanetVolumeRefusal;
       // A legacy journal imported from a save of the first format, active
       procedure AddLegacyJournal(const aID:TpvUInt64);
       // A journal id handed out for a request that never took effect, final (aborted)
       procedure AbortJournal(const aID:TpvUInt64);
       // Commits: BeginCommit, then one AddEvent per part (the event is copied), then CommitRevision (the revision it
       // took) or AbortCommit (nothing changed). A commit without parts takes no revision.
       procedure BeginCommit;
       function AddEvent(const aEvent:TpvScene3DPlanetVolumeEvent):PpvScene3DPlanetVolumeEvent;
       function CommitRevision:TpvUInt64;
       procedure AbortCommit;
       // End the presses still open in the confirmed history, before resuming work without their tool state.
       procedure CloseOpenGestures;
       // The next number of the answer sequence, taken (for every final answer)
       function TakeAnswerNumber:TpvUInt64;
       // The revision and the answer number together, as a snapshot of the world takes them
       function Mark:TRevisionMark;
       // Folding at aPoint with the states as of aStatusRevision (see the unit comment); false and nothing changed where
       // an active journal has events at or before the point. With aShift the point is moved before the first event of
       // any journal still active instead (and the fold takes what is left).
       function Fold(const aPoint,aStatusRevision:TpvUInt64;const aShift:Boolean):Boolean;
       // The bytes the events hold in their pages, samples, inputs and bases (what folding gives back)
       function PayloadBytes:TpvInt64;
       // Take only whole revisions whose events are no longer needed by replay or by the host.
       procedure FoldForBudget;
       // Undo: what undoing an active journal takes, by the pages each event changed and what it reads around them
       // (aOnReadPages, nil for nothing around); false where the journal has no event (nothing to put back or run)
       // With aColumnResolution, include the columns read around every page, even where no page is stored.
       function PlanUndo(const aJournalID:TpvUInt64;const aOnReadPages:TpvScene3DPlanetVolumeReadPagesEvent;
                         out aPlan:TpvScene3DPlanetVolumeUndoPlan;const aColumnResolution:TpvInt32=0):Boolean;
       // After an undo was carried out: the journal undone (at aRevision), the samples of its events dropped, and the
       // samples of each event run again replaced (see SetEventChanges)
       procedure MarkUndone(const aJournalID:TpvUInt64;const aLegacy:Boolean;const aRevision:TpvUInt64);
       procedure MarkPermanent(const aJournalID:TpvUInt64;const aRevision:TpvUInt64);
       procedure SetEventChanges(const aIndex:TpvSizeInt;const aPages:TpvScene3DPlanetVolumePageKeys;const aCountPages:TpvSizeInt;
                                 const aChanges:TpvScene3DPlanetVolumeSampleChanges;const aCountChanges:TpvSizeInt);
       procedure SetEventBases(const aIndex:TpvSizeInt;const aInputs,aBeforeBases,aBeforeExceptions:TpvScene3DPlanetVolumeData.TColumnBases);
       // Whether an event is still in effect (a stroke whose journal is not undone)
       function EventInEffect(const aIndex:TpvSizeInt):Boolean;
       // Requests: offered (its canonical bytes are kept with an accepted one; aAnswer is set where Answered or Refused),
       // given up before acceptance (a number that will never be sent), and answered (the reservation answered and the
       // number noted answered in its series; false where no such reservation)
       function AcceptRequest(const aRequest:TpvScene3DPlanetVolumeRequest;const aQueueFull:Boolean;out aAnswer:TpvScene3DPlanetVolumeAnswer):TpvScene3DPlanetVolumeAcceptance;
       function DiscardRequest(const aID:TpvScene3DPlanetVolumeRequestID):Boolean;
       function AnswerRequest(const aID:TpvScene3DPlanetVolumeRequestID;const aAnswer:TpvScene3DPlanetVolumeAnswer):Boolean;
       // Only the first terminal result of a reservation takes an answer number.
       function FinishRequest(const aID:TpvScene3DPlanetVolumeRequestID;const aState:TpvScene3DPlanetVolumeAnswerState;
                              const aRefusal:TpvScene3DPlanetVolumeRefusal;const aRevision,aJournalID:TpvUInt64):Boolean;
       // The terminal answers of execution, commits and recovery in order since the last call.
       function TakeCommittedAnswers(out aAnswers:TpvScene3DPlanetVolumeAnswerRecords):TpvSizeInt;
       // After loading: the reservations still open in their order of acceptance (to be put at the front of the queue);
       // a reservation whose payload cannot be read is answered failed (NotRecoverable) here, at its place.
       // A readable request with an invalid stroke is rejected (Invalid) as a whole.
       //function TakeOpenReservations(out aRequests:TpvScene3DPlanetVolumeRequests):TpvSizeInt;
       function TakeOpenReservations(out aRequests:TpvScene3DPlanetVolumeRequests;
                                     const aValidateStroke:TpvScene3DPlanetVolumeValidateStrokeEvent=nil):TpvSizeInt;
       function CountOpenReservations:TpvSizeInt;
       // Saving and loading (strict: a history that does not hold together raises)
       procedure SaveToStream(const aStream:TStream);
       procedure LoadFromStream(const aStream:TStream);
       // Takes ownership of a checked history and its pending answers without copying the payloads.
       procedure TakeLoaded(const aLoaded:TpvScene3DPlanetVolumeHistory);
       // The history behind a volume just read from aStream: where the volume says one follows (aExpected, its second
       // version), the whole history is required (a missing or broken one raises, nothing is taken), else none is read
       procedure LoadBehindVolume(const aStream:TStream;const aExpected:Boolean);
       // Whether the history is in its initial state (nothing to save beyond what the first format holds)
       function IsInitial:Boolean;
      public
       property Epoch:TpvUInt64 read fEpoch write fEpoch;
       property Revision:TpvUInt64 read fRevision;
       property AnswerNumber:TpvUInt64 read fAnswerNumber;
       property NextJournalID:TpvUInt64 read fNextJournalID;
       property NextOperationID:TpvUInt64 read fNextOperationID;
       property FirstUnsentRevision:TpvUInt64 read fFirstUnsentRevision write fFirstUnsentRevision;
       property FoldPoint:TpvUInt64 read fFoldPoint;
       property FoldStatusRevision:TpvUInt64 read fFoldStatusRevision;
       property CountEvents:TpvSizeInt read fCountEvents;
       property Events[const aIndex:TpvSizeInt]:PpvScene3DPlanetVolumeEvent read GetEvent;
       property CountJournals:TpvSizeInt read fCountJournals;
       property Journals[const aIndex:TpvSizeInt]:PpvScene3DPlanetVolumeJournalRecord read GetJournal;
       property CountSeries:TpvSizeInt read fCountSeries;
       property Series[const aIndex:TpvSizeInt]:PpvScene3DPlanetVolumeSeries read GetSeriesByIndex;
       property CountReservations:TpvSizeInt read fCountReservations;
       property Reservations[const aIndex:TpvSizeInt]:PpvScene3DPlanetVolumeReservation read GetReservation;
       property CommitOpen:Boolean read fCommitOpen;
     end;

implementation

uses PasVulkan.Collections,
     PasVulkan.Hash.xxHash64,
     PasVulkan.Scene3D.Planet.VolumeStrokes;

type // The signature of a chunk of the saved history
     TVolumeHistoryChunkSignature=array[0..3] of AnsiChar;

const HistorySignature:TVolumeHistoryChunkSignature=('V','H','S','T');
      ChunkHead:TVolumeHistoryChunkSignature=('H','E','A','D');
      ChunkEvents:TVolumeHistoryChunkSignature=('E','V','T','S');
      ChunkColumns:TVolumeHistoryChunkSignature=('C','O','L','H');
      ChunkJournals:TVolumeHistoryChunkSignature=('J','R','N','L');
      ChunkWatermarks:TVolumeHistoryChunkSignature=('W','M','R','K');
      ChunkReservations:TVolumeHistoryChunkSignature=('R','S','R','V');
      ChunkEnd:TVolumeHistoryChunkSignature=('E','N','D','.');

      // The signature of the canonical bytes of a request, and their version
      RequestSignature:TVolumeHistoryChunkSignature=('V','R','Q','1');

type // The head of the saved history
     TVolumeHistoryHead=packed record
      Version:TpvUInt32;
      QueueDepth:TpvUInt32;
      Epoch:TpvUInt64;
      Revision:TpvUInt64;
      AnswerNumber:TpvUInt64;
      NextJournalID:TpvUInt64;
      NextOperationID:TpvUInt64;
      NextAcceptNumber:TpvUInt64;
      FoldPoint:TpvUInt64;
      FoldStatusRevision:TpvUInt64;
      ClosedJournalIDsBelow:TpvUInt64;
     end;

     // An event as saved (its pages and samples follow it)
     TVolumeHistorySavedEvent=packed record
      OperationID:TpvUInt64;
      Revision:TpvUInt64;
      Part:TpvUInt32;
      Kind:TpvUInt8;
      Legacy:TpvUInt8;
      Reserved:TpvUInt16;
      RequestPlayer:TpvUInt64;
      RequestSeries:TpvUInt64;
      RequestNumber:TpvUInt64;
      GesturePlayer:TpvUInt64;
      GestureSerial:TpvUInt64;
      JournalID:TpvUInt64;
      Stroke:TpvScene3DPlanetVolumeCanonicalStroke;
      CountPages:TpvUInt32;
      CountChanges:TpvUInt32;
     end;

     // A journal record as saved
     TVolumeHistorySavedJournal=packed record
      ID:TpvUInt64;
      Legacy:TpvUInt8;
      Status:TpvUInt8;
      Reserved:TpvUInt16;
      Reserved2:TpvUInt32;
      StatusRevision:TpvUInt64;
      FoldedAt:TpvUInt64;
     end;

     // An answer as saved
     TVolumeHistorySavedAnswer=packed record
      State:TpvUInt8;
      Refusal:TpvUInt8;
      Reserved:TpvUInt16;
      Reserved2:TpvUInt32;
      AnswerNumber:TpvUInt64;
      Revision:TpvUInt64;
      JournalID:TpvUInt64;
      Highest:TpvUInt64;
     end;

     // A part of a request as encoded
     TVolumeHistoryEncodedPart=packed record
      Kind:TpvUInt8;
      Reserved:array[0..2] of TpvUInt8;
      Reserved2:TpvUInt32;
      GesturePlayer:TpvUInt64;
      GestureSerial:TpvUInt64;
      JournalID:TpvUInt64;
      Stroke:TpvScene3DPlanetVolumeCanonicalStroke;
     end;

     // The head of the encoded request; its parts follow, then the hash over head and parts
     TVolumeHistoryEncodedRequest=packed record
      Signature:TVolumeHistoryChunkSignature;
      Kind:TpvUInt8;
      Reserved:array[0..2] of TpvUInt8;
      CountParts:TpvUInt32;
      Player:TpvUInt64;
      Series:TpvUInt64;
      Number:TpvUInt64;
      TransactionID:TpvUInt64;
     end;

procedure AnswerToSaved(const aAnswer:TpvScene3DPlanetVolumeAnswer;out aSaved:TVolumeHistorySavedAnswer);
begin
 FillChar(aSaved,SizeOf(TVolumeHistorySavedAnswer),#0);
 aSaved.State:=TpvUInt8(Ord(aAnswer.State));
 aSaved.Refusal:=TpvUInt8(Ord(aAnswer.Refusal));
 aSaved.AnswerNumber:=aAnswer.AnswerNumber;
 aSaved.Revision:=aAnswer.Revision;
 aSaved.JournalID:=aAnswer.JournalID;
 aSaved.Highest:=aAnswer.Highest;
end;

function SavedToAnswer(const aSaved:TVolumeHistorySavedAnswer;out aAnswer:TpvScene3DPlanetVolumeAnswer):Boolean;
begin
 result:=(aSaved.State<=TpvUInt8(Ord(High(TpvScene3DPlanetVolumeAnswerState)))) and
         (aSaved.Refusal<=TpvUInt8(Ord(High(TpvScene3DPlanetVolumeRefusal))));
 if result then begin
  aAnswer.State:=TpvScene3DPlanetVolumeAnswerState(aSaved.State);
  aAnswer.Refusal:=TpvScene3DPlanetVolumeRefusal(aSaved.Refusal);
  aAnswer.AnswerNumber:=aSaved.AnswerNumber;
  aAnswer.Revision:=aSaved.Revision;
  aAnswer.JournalID:=aSaved.JournalID;
  aAnswer.Highest:=aSaved.Highest;
 end else begin
  FillChar(aAnswer,SizeOf(TpvScene3DPlanetVolumeAnswer),#0);
 end;
end;

// Sorts page keys and keeps each once; the count left
function SortUniquePageKeys(var aKeys:TpvScene3DPlanetVolumePageKeys;const aCount:TpvSizeInt):TpvSizeInt;
var Index,Other:TpvSizeInt;
    Key,Temporary:TpvUInt32;
    Gap:TpvSizeInt;
begin
 // Shell sort (no recursion, the same order everywhere)
 Gap:=1;
 while Gap<(aCount div 3) do begin
  Gap:=(Gap*3)+1;
 end;
 while Gap>=1 do begin
  for Index:=Gap to aCount-1 do begin
   Key:=aKeys[Index];
   Other:=Index;
   while (Other>=Gap) and (aKeys[Other-Gap]>Key) do begin
    Temporary:=aKeys[Other-Gap];
    aKeys[Other]:=Temporary;
    dec(Other,Gap);
   end;
   aKeys[Other]:=Key;
  end;
  Gap:=Gap div 3;
 end;
 if aCount=0 then begin
  result:=0;
  exit;
 end;
 result:=1;
 for Index:=1 to aCount-1 do begin
  if aKeys[Index]<>aKeys[result-1] then begin
   aKeys[result]:=aKeys[Index];
   inc(result);
  end;
 end;
end;

// Whether a sorted set of page keys holds a key
function SortedPageKeysContain(const aKeys:TpvScene3DPlanetVolumePageKeys;const aCount:TpvSizeInt;const aKey:TpvUInt32):Boolean;
var Low,High,Middle:TpvSizeInt;
begin
 Low:=0;
 High:=aCount-1;
 while Low<=High do begin
  Middle:=(Low+High) shr 1;
  if aKeys[Middle]<aKey then begin
   Low:=Middle+1;
  end else if aKeys[Middle]>aKey then begin
   High:=Middle-1;
  end else begin
   result:=true;
   exit;
  end;
 end;
 result:=false;
end;

{ TpvScene3DPlanetVolumeHistory }

constructor TpvScene3DPlanetVolumeHistory.Create;
begin
 inherited Create;
 fEvents:=nil;
 fJournals:=nil;
 fSeries:=nil;
 fReservations:=nil;
 fCommitEvents:=nil;
 Clear;
end;

destructor TpvScene3DPlanetVolumeHistory.Destroy;
begin
 Clear;
 inherited Destroy;
end;

// Back to the initial state: no events, no journals, no requests, counters at their start
procedure TpvScene3DPlanetVolumeHistory.Clear;
begin
 fEpoch:=0;
 fRevision:=0;
 fAnswerNumber:=0;
 fNextJournalID:=1;
 fClosedJournalIDsBelow:=0;
 fNextOperationID:=1;
 fNextAcceptNumber:=1;
 fFoldPoint:=0;
 fFoldStatusRevision:=0;
 fEvents:=nil;
 fCountEvents:=0;
 fJournals:=nil;
 fCountJournals:=0;
 fSeries:=nil;
 fCountSeries:=0;
 fReservations:=nil;
 fCountReservations:=0;
 fCommittedAnswers:=nil;
 fCountCommittedAnswers:=0;
 fCommitOpen:=false;
 fCommitEvents:=nil;
 fCountCommitEvents:=0;
end;

// A copy of another history (deep: the arrays of the events are copied, not shared)
procedure TpvScene3DPlanetVolumeHistory.Assign(const aFrom:TpvScene3DPlanetVolumeHistory);
var Stream:TMemoryStream;
begin
 Stream:=TMemoryStream.Create;
 try
  aFrom.SaveToStream(Stream);
  Stream.Seek(0,soBeginning);
  LoadFromStream(Stream);
 finally
  FreeAndNil(Stream);
 end;
end;

// Meters to micrometers, rounded half away from zero, saturated to the range of 63 bits
class function TpvScene3DPlanetVolumeHistory.MetersToMicrometers(const aValue:TpvDouble):TpvInt64;
var Scaled:TpvDouble;
begin
 Scaled:=aValue*TpvScene3DPlanetVolumeCanonicalStroke.MicrometersPerMeter;
 if IsNan(Scaled) then begin
  result:=0;
 end else if Scaled>=9.2e18 then begin
  result:=TpvInt64(9200000000000000000);
 end else if Scaled<=-9.2e18 then begin
  result:=-TpvInt64(9200000000000000000);
 end else if Scaled<0.0 then begin
  result:=-Trunc((-Scaled)+0.5);
 end else begin
  result:=Trunc(Scaled+0.5);
 end;
end;

class function TpvScene3DPlanetVolumeHistory.MicrometersToMeters(const aValue:TpvInt64):TpvDouble;
begin
 result:=aValue/TpvScene3DPlanetVolumeCanonicalStroke.MicrometersPerMeter;
end;

// A component of a direction to Q2.30, rounded half away from zero, saturated to +-(2^31-1)
class function TpvScene3DPlanetVolumeHistory.DirectionToQ30(const aValue:TpvDouble):TpvInt32;
var Scaled:TpvDouble;
    Rounded:TpvInt64;
begin
 Scaled:=aValue*TpvScene3DPlanetVolumeCanonicalStroke.DirectionOne;
 if IsNan(Scaled) then begin
  result:=0;
  exit;
 end;
 if Scaled>=2147483647.0 then begin
  result:=2147483647;
  exit;
 end else if Scaled<=-2147483647.0 then begin
  result:=-2147483647;
  exit;
 end;
 if Scaled<0.0 then begin
  Rounded:=-Trunc((-Scaled)+0.5);
 end else begin
  Rounded:=Trunc(Scaled+0.5);
 end;
 result:=TpvInt32(Rounded);
end;

class function TpvScene3DPlanetVolumeHistory.Q30ToDirection(const aValue:TpvInt32):TpvDouble;
begin
 result:=aValue/TpvScene3DPlanetVolumeCanonicalStroke.DirectionOne;
end;

// An angle in radians to turns (a full turn is 2^32), the reduction the natural wrap of 32 bits
class function TpvScene3DPlanetVolumeHistory.RadiansToTurns(const aValue:TpvDouble):TpvUInt32;
var Turns:TpvDouble;
    Rounded:TpvInt64;
begin
 if IsNan(aValue) or IsInfinite(aValue) then begin
  result:=0;
  exit;
 end;
 Turns:=aValue/(2.0*pi);
 Turns:=Turns-Floor(Turns);
 Rounded:=Trunc((Turns*4294967296.0)+0.5);
 result:=TpvUInt32(TpvUInt64(Rounded) and TpvUInt64($ffffffff));
end;

class function TpvScene3DPlanetVolumeHistory.TurnsToRadians(const aValue:TpvUInt32):TpvDouble;
begin
 result:=(aValue/4294967296.0)*(2.0*pi);
end;

class function TpvScene3DPlanetVolumeHistory.HashBytes(const aBytes:TBytes):TpvUInt64;
begin
 if length(aBytes)>0 then begin
  result:=TpvHashXXHash64.Process(@aBytes[0],length(aBytes),0);
 end else begin
  result:=TpvHashXXHash64.Process(nil,0,0);
 end;
end;

// The canonical bytes of a request: the head (signature, kind, count of parts, identity, transaction), the parts in
// order, then the xxHash64 of all before it, so that a damaged payload is told from a damaged identity
class function TpvScene3DPlanetVolumeHistory.EncodeRequest(const aRequest:TpvScene3DPlanetVolumeRequest):TBytes;
var Head:TVolumeHistoryEncodedRequest;
    Part:TVolumeHistoryEncodedPart;
    Index,Offset:TpvSizeInt;
    Hash:TpvUInt64;
begin
 result:=nil;
 SetLength(result,SizeOf(TVolumeHistoryEncodedRequest)+(length(aRequest.Parts)*SizeOf(TVolumeHistoryEncodedPart))+SizeOf(TpvUInt64));
 FillChar(Head,SizeOf(TVolumeHistoryEncodedRequest),#0);
 Head.Signature:=RequestSignature;
 Head.Kind:=TpvUInt8(Ord(aRequest.Kind));
 Head.CountParts:=length(aRequest.Parts);
 Head.Player:=aRequest.ID.Player;
 Head.Series:=aRequest.ID.Series;
 Head.Number:=aRequest.ID.Number;
 Head.TransactionID:=aRequest.TransactionID;
 Move(Head,result[0],SizeOf(TVolumeHistoryEncodedRequest));
 Offset:=SizeOf(TVolumeHistoryEncodedRequest);
 for Index:=0 to length(aRequest.Parts)-1 do begin
  FillChar(Part,SizeOf(TVolumeHistoryEncodedPart),#0);
  Part.Kind:=TpvUInt8(Ord(aRequest.Parts[Index].Kind));
  Part.GesturePlayer:=aRequest.Parts[Index].Gesture.Player;
  Part.GestureSerial:=aRequest.Parts[Index].Gesture.Serial;
  Part.JournalID:=aRequest.Parts[Index].JournalID;
  Part.Stroke:=aRequest.Parts[Index].Stroke;
  Move(Part,result[Offset],SizeOf(TVolumeHistoryEncodedPart));
  inc(Offset,SizeOf(TVolumeHistoryEncodedPart));
 end;
 Hash:=TpvHashXXHash64.Process(@result[0],Offset,0);
 Move(Hash,result[Offset],SizeOf(TpvUInt64));
end;

// Recovery has to distinguish a broken payload from an intact request whose
// stroke exceeds the limits. Only this internal reader returns unchecked parts.
//class function TpvScene3DPlanetVolumeHistory.DecodeRequest(const aBytes:TBytes;out aRequest:TpvScene3DPlanetVolumeRequest):Boolean;
function DecodeRequestParts(const aBytes:TBytes;out aRequest:TpvScene3DPlanetVolumeRequest):Boolean;
var Head:TVolumeHistoryEncodedRequest;
    Part:TVolumeHistoryEncodedPart;
    Index,Offset:TpvSizeInt;
    Hash:TpvUInt64;
begin
 result:=false;
 aRequest.ID.Player:=0;
 aRequest.ID.Series:=0;
 aRequest.ID.Number:=0;
 aRequest.Kind:=TpvScene3DPlanetVolumeRequestKind.Stroke;
 aRequest.TransactionID:=0;
 aRequest.Parts:=nil;
 if length(aBytes)<(SizeOf(TVolumeHistoryEncodedRequest)+SizeOf(TpvUInt64)) then begin
  exit;
 end;
 Move(aBytes[0],Head,SizeOf(TVolumeHistoryEncodedRequest));
 if (Head.Signature<>RequestSignature) or (Head.Kind>TpvUInt8(Ord(High(TpvScene3DPlanetVolumeRequestKind)))) or
    (TpvInt64(length(aBytes))<>(TpvInt64(SizeOf(TVolumeHistoryEncodedRequest))+(TpvInt64(Head.CountParts)*SizeOf(TVolumeHistoryEncodedPart))+SizeOf(TpvUInt64))) then begin
  exit;
 end;
 Offset:=length(aBytes)-SizeOf(TpvUInt64);
 Move(aBytes[Offset],Hash,SizeOf(TpvUInt64));
 if Hash<>TpvHashXXHash64.Process(@aBytes[0],Offset,0) then begin
  exit;
 end;
 aRequest.ID.Player:=Head.Player;
 aRequest.ID.Series:=Head.Series;
 aRequest.ID.Number:=Head.Number;
 aRequest.Kind:=TpvScene3DPlanetVolumeRequestKind(Head.Kind);
 aRequest.TransactionID:=Head.TransactionID;
 SetLength(aRequest.Parts,Head.CountParts);
 Offset:=SizeOf(TVolumeHistoryEncodedRequest);
 for Index:=0 to TpvSizeInt(Head.CountParts)-1 do begin
  Move(aBytes[Offset],Part,SizeOf(TVolumeHistoryEncodedPart));
  inc(Offset,SizeOf(TVolumeHistoryEncodedPart));
  if Part.Kind>TpvUInt8(Ord(High(TpvScene3DPlanetVolumeRequestKind))) then begin
   aRequest.Parts:=nil;
   exit;
  end;
  aRequest.Parts[Index].Kind:=TpvScene3DPlanetVolumeRequestKind(Part.Kind);
  aRequest.Parts[Index].Gesture.Player:=Part.GesturePlayer;
  aRequest.Parts[Index].Gesture.Serial:=Part.GestureSerial;
  aRequest.Parts[Index].JournalID:=Part.JournalID;
  aRequest.Parts[Index].Stroke:=Part.Stroke;
 end;
 result:=true;
end;

//class function TpvScene3DPlanetVolumeHistory.ValidRequest(const aRequest:TpvScene3DPlanetVolumeRequest):Boolean;
function ValidRequestShape(const aRequest:TpvScene3DPlanetVolumeRequest):Boolean;
type TKind=TpvScene3DPlanetVolumeRequestKind;
var Index:TpvSizeInt;
    Part:PpvScene3DPlanetVolumeRequestPart;
begin
 result:=false;
 if (Ord(aRequest.Kind)>Ord(High(TKind))) or (length(aRequest.Parts)=0) or
    ((aRequest.Kind<>TKind.Transaction) and (length(aRequest.Parts)<>1)) then begin
  exit;
 end;
 for Index:=0 to length(aRequest.Parts)-1 do begin
  Part:=@aRequest.Parts[Index];
  if aRequest.Kind=TKind.Transaction then begin
   if not (Part^.Kind in [TKind.Stroke,TKind.ForgetJournal]) then begin
    exit;
   end;
  end else if Part^.Kind<>aRequest.Kind then begin
   exit;
  end;
  {if Part^.Kind=TKind.Stroke then begin
   if (Part^.Stroke.Kind>Ord(High(TpvScene3DPlanetVolumeStrokeKind))) or
      (Part^.Stroke.CountWay<0) or (Part^.Stroke.CountWay>TpvScene3DPlanetVolumeCanonicalStroke.MaximumWay) or
      ((Part^.Stroke.Kind=Ord(TpvScene3DPlanetVolumeStrokeKind.Form)) and
       ((Part^.Stroke.Form<Ord(Low(TpvScene3DPlanetVolumeForm))) or (Part^.Stroke.Form>Ord(High(TpvScene3DPlanetVolumeForm))))) then begin
    exit;
   end;
  end;}
 end;
 result:=true;
end;

function ValidRequestStrokes(const aRequest:TpvScene3DPlanetVolumeRequest;const aValidateStroke:TpvScene3DPlanetVolumeValidateStrokeEvent):Boolean;
var Index:TpvSizeInt;
    Part:PpvScene3DPlanetVolumeRequestPart;
begin
 for Index:=0 to length(aRequest.Parts)-1 do begin
  Part:=@aRequest.Parts[Index];
  if Part^.Kind=TpvScene3DPlanetVolumeRequestKind.Stroke then begin
   if not TpvScene3DPlanetVolumeStrokes.ValidCanonical(Part^.Stroke) or
      (assigned(aValidateStroke) and not aValidateStroke(Part^.Stroke)) then begin
    result:=false;
    exit;
   end;
  end;
 end;
 result:=true;
end;

class function TpvScene3DPlanetVolumeHistory.ValidRequest(const aRequest:TpvScene3DPlanetVolumeRequest;
                                                          const aValidateStroke:TpvScene3DPlanetVolumeValidateStrokeEvent):Boolean;
begin
 result:=ValidRequestShape(aRequest) and ValidRequestStrokes(aRequest,aValidateStroke);
end;

class function TpvScene3DPlanetVolumeHistory.DecodeRequest(const aBytes:TBytes;out aRequest:TpvScene3DPlanetVolumeRequest):Boolean;
begin
 result:=DecodeRequestParts(aBytes,aRequest) and ValidRequest(aRequest);
 if not result then begin
  aRequest.Parts:=nil;
 end;
end;

class function TpvScene3DPlanetVolumeHistory.SameRequestID(const aA,aB:TpvScene3DPlanetVolumeRequestID):Boolean;
begin
 result:=(aA.Player=aB.Player) and (aA.Series=aB.Series) and (aA.Number=aB.Number);
end;

class function TpvScene3DPlanetVolumeHistory.SameGesture(const aA,aB:TpvScene3DPlanetVolumeGestureKey):Boolean;
begin
 result:=(aA.Player=aB.Player) and (aA.Serial=aB.Serial);
end;

class function TpvScene3DPlanetVolumeHistory.NoGesture(const aGesture:TpvScene3DPlanetVolumeGestureKey):Boolean;
begin
 result:=(aGesture.Player=0) and (aGesture.Serial=0);
end;

class function TpvScene3DPlanetVolumeHistory.NoRequest(const aID:TpvScene3DPlanetVolumeRequestID):Boolean;
begin
 result:=(aID.Player=0) and (aID.Series=0) and (aID.Number=0);
end;

function TpvScene3DPlanetVolumeHistory.GetEvent(const aIndex:TpvSizeInt):PpvScene3DPlanetVolumeEvent;
begin
 result:=@fEvents[aIndex];
end;

function TpvScene3DPlanetVolumeHistory.GetJournal(const aIndex:TpvSizeInt):PpvScene3DPlanetVolumeJournalRecord;
begin
 result:=@fJournals[aIndex];
end;

function TpvScene3DPlanetVolumeHistory.GetSeriesByIndex(const aIndex:TpvSizeInt):PpvScene3DPlanetVolumeSeries;
begin
 result:=@fSeries[aIndex];
end;

function TpvScene3DPlanetVolumeHistory.GetReservation(const aIndex:TpvSizeInt):PpvScene3DPlanetVolumeReservation;
begin
 result:=@fReservations[aIndex];
end;

// The index of the record of a journal, -1 where there is none (the records are sorted by name space, then id)
function TpvScene3DPlanetVolumeHistory.FindJournalIndex(const aID:TpvUInt64;const aLegacy:Boolean):TpvSizeInt;
var Low,High,Middle:TpvSizeInt;
    Record_:PpvScene3DPlanetVolumeJournalRecord;
begin
 Low:=0;
 High:=fCountJournals-1;
 while Low<=High do begin
  Middle:=(Low+High) shr 1;
  Record_:=@fJournals[Middle];
  if (Ord(Record_^.Legacy)<Ord(aLegacy)) or ((Record_^.Legacy=aLegacy) and (Record_^.ID<aID)) then begin
   Low:=Middle+1;
  end else if (Ord(Record_^.Legacy)>Ord(aLegacy)) or ((Record_^.Legacy=aLegacy) and (Record_^.ID>aID)) then begin
   High:=Middle-1;
  end else begin
   result:=Middle;
   exit;
  end;
 end;
 result:=-1;
end;

function TpvScene3DPlanetVolumeHistory.FindJournal(const aID:TpvUInt64;const aLegacy:Boolean):PpvScene3DPlanetVolumeJournalRecord;
var Index:TpvSizeInt;
begin
 Index:=FindJournalIndex(aID,aLegacy);
 if Index>=0 then begin
  result:=@fJournals[Index];
 end else begin
  result:=nil;
 end;
end;

// A new active record of a journal at its sorted place (the room made first)
function TpvScene3DPlanetVolumeHistory.AddJournal(const aID:TpvUInt64;const aLegacy:Boolean):PpvScene3DPlanetVolumeJournalRecord;
var Index,Place:TpvSizeInt;
begin
 if length(fJournals)<=fCountJournals then begin
  SetLength(fJournals,(fCountJournals*2)+16);
 end;
 Place:=fCountJournals;
 while (Place>0) and
       ((Ord(fJournals[Place-1].Legacy)>Ord(aLegacy)) or
        ((fJournals[Place-1].Legacy=aLegacy) and (fJournals[Place-1].ID>aID))) do begin
  dec(Place);
 end;
 for Index:=fCountJournals downto Place+1 do begin
  fJournals[Index]:=fJournals[Index-1];
 end;
 inc(fCountJournals);
 result:=@fJournals[Place];
 result^.ID:=aID;
 result^.Legacy:=aLegacy;
 result^.Status:=TpvScene3DPlanetVolumeJournalStatus.Active;
 result^.StatusRevision:=0;
 result^.FoldedAt:=0;
 result^.CountEvents:=0;
end;

function TpvScene3DPlanetVolumeHistory.AllocateJournalID(out aID:TpvUInt64):Boolean;
begin
 if fNextJournalID=High(TpvUInt64) then begin
  aID:=0;
  result:=false;
 end else begin
  aID:=fNextJournalID;
  inc(fNextJournalID);
  result:=true;
 end;
end;

function TpvScene3DPlanetVolumeHistory.AdoptJournalID(const aID:TpvUInt64):Boolean;
begin
 if aID=0 then begin
  result:=false;
 end else begin
  if aID=High(TpvUInt64) then begin
   fNextJournalID:=High(TpvUInt64);
  end else if fNextJournalID<=aID then begin
   fNextJournalID:=aID+1;
  end;
  result:=true;
 end;
end;

procedure TpvScene3DPlanetVolumeHistory.CloseJournalIDsBelow(const aNext:TpvUInt64);
begin
 if fNextJournalID<aNext then begin
  fNextJournalID:=aNext;
 end;
 if fClosedJournalIDsBelow<aNext then begin
  fClosedJournalIDsBelow:=aNext;
 end;
end;

function TpvScene3DPlanetVolumeHistory.JournalHandedOut(const aID:TpvUInt64):Boolean;
begin
 result:=(aID<>0) and (aID<fNextJournalID);
end;

// What an undo or a permanence of a journal would get
function TpvScene3DPlanetVolumeHistory.CheckControl(const aKind:TpvScene3DPlanetVolumeEventKind;const aJournalID:TpvUInt64;const aLegacy:Boolean):TpvScene3DPlanetVolumeRefusal;
begin
 if aKind in [TpvScene3DPlanetVolumeEventKind.Undo,TpvScene3DPlanetVolumeEventKind.ForgetJournal] then begin
  result:=CheckJournalPart(aKind,aJournalID,aLegacy,fCountCommitEvents);
 end else begin
  result:=TpvScene3DPlanetVolumeRefusal.Invalid;
 end;
end;

// Only preceding parts contribute to the state seen by a part, also when the whole commit is checked again.
function TpvScene3DPlanetVolumeHistory.CheckJournalPart(const aKind:TpvScene3DPlanetVolumeEventKind;const aJournalID:TpvUInt64;
                                                        const aLegacy:Boolean;const aCount:TpvSizeInt):TpvScene3DPlanetVolumeRefusal;
var Record_:PpvScene3DPlanetVolumeJournalRecord;
    Index:TpvSizeInt;
begin
 if aKind=TpvScene3DPlanetVolumeEventKind.Stroke then begin
  if aJournalID=0 then begin
   result:=TpvScene3DPlanetVolumeRefusal.None;
   exit;
  end;
  if aLegacy then begin
   result:=TpvScene3DPlanetVolumeRefusal.Invalid;
   exit;
  end;
 end;
 // Against the state the parts of the commit being built have reached already: a journal one of them takes back or
 // makes permanent is so for the parts after it
 if fCommitOpen then begin
  //for Index:=0 to fCountCommitEvents-1 do begin
  for Index:=aCount-1 downto 0 do begin
   if (fCommitEvents[Index].JournalID=aJournalID) and (fCommitEvents[Index].Legacy=aLegacy) then begin
    case fCommitEvents[Index].Kind of
     TpvScene3DPlanetVolumeEventKind.Stroke:begin
      // A stroke without a journal never creates a record for a later control event.
      if aJournalID=0 then begin
       continue;
      end;
      result:=TpvScene3DPlanetVolumeRefusal.None;
      exit;
     end;
     TpvScene3DPlanetVolumeEventKind.Undo:begin
      result:=TpvScene3DPlanetVolumeRefusal.AlreadyUndone;
      exit;
     end;
     TpvScene3DPlanetVolumeEventKind.ForgetJournal:begin
      result:=TpvScene3DPlanetVolumeRefusal.AlreadyPermanent;
      exit;
     end;
     else begin
     end;
    end;
   end;
  end;
 end;
 Record_:=FindJournal(aJournalID,aLegacy);
 if not assigned(Record_) then begin
  if (not aLegacy) and JournalHandedOut(aJournalID) then begin
   if (aKind=TpvScene3DPlanetVolumeEventKind.Stroke) and (aJournalID>=fClosedJournalIDsBelow) then begin
    result:=TpvScene3DPlanetVolumeRefusal.None;
   end else begin
    result:=TpvScene3DPlanetVolumeRefusal.Finished;
   end;
  end else begin
   result:=TpvScene3DPlanetVolumeRefusal.Unknown;
  end;
  exit;
 end;
 case Record_^.Status of
  TpvScene3DPlanetVolumeJournalStatus.Active:begin
   //if (aKind=TpvScene3DPlanetVolumeEventKind.Undo) or (aKind=TpvScene3DPlanetVolumeEventKind.ForgetJournal) then begin
   if aKind in [TpvScene3DPlanetVolumeEventKind.Stroke,TpvScene3DPlanetVolumeEventKind.Undo,TpvScene3DPlanetVolumeEventKind.ForgetJournal] then begin
    result:=TpvScene3DPlanetVolumeRefusal.None;
   end else begin
    result:=TpvScene3DPlanetVolumeRefusal.Invalid;
   end;
  end;
  TpvScene3DPlanetVolumeJournalStatus.Undone:begin
   result:=TpvScene3DPlanetVolumeRefusal.AlreadyUndone;
  end;
  TpvScene3DPlanetVolumeJournalStatus.Permanent:begin
   result:=TpvScene3DPlanetVolumeRefusal.AlreadyPermanent;
  end;
  else begin
   result:=TpvScene3DPlanetVolumeRefusal.Finished;
  end;
 end;
end;

// Whether a stroke may note its changes in a journal: in none (zero), in an active one, or beginning one handed out and
// not used yet
function TpvScene3DPlanetVolumeHistory.CheckStrokeJournal(const aJournalID:TpvUInt64;const aLegacy:Boolean):TpvScene3DPlanetVolumeRefusal;
begin
 result:=CheckJournalPart(TpvScene3DPlanetVolumeEventKind.Stroke,aJournalID,aLegacy,fCountCommitEvents);
end;

{var Record_:PpvScene3DPlanetVolumeJournalRecord;
    Index:TpvSizeInt;
begin
 if aJournalID=0 then begin
  result:=TpvScene3DPlanetVolumeRefusal.None;
  exit;
 end;
 if aLegacy then begin
  // No new strokes in an imported journal
  result:=TpvScene3DPlanetVolumeRefusal.Invalid;
  exit;
 end;
 // A part of the commit being built may have begun it already
 if fCommitOpen then begin
  for Index:=0 to fCountCommitEvents-1 do begin
   if (fCommitEvents[Index].JournalID=aJournalID) and not fCommitEvents[Index].Legacy then begin
    if fCommitEvents[Index].Kind=TpvScene3DPlanetVolumeEventKind.Stroke then begin
     result:=TpvScene3DPlanetVolumeRefusal.None;
    end else begin
     result:=TpvScene3DPlanetVolumeRefusal.Invalid;
    end;
    exit;
   end;
  end;
 end;
 Record_:=FindJournal(aJournalID,false);
 if assigned(Record_) then begin
  case Record_^.Status of
   TpvScene3DPlanetVolumeJournalStatus.Active:begin
    result:=TpvScene3DPlanetVolumeRefusal.None;
   end;
   TpvScene3DPlanetVolumeJournalStatus.Undone:begin
    result:=TpvScene3DPlanetVolumeRefusal.AlreadyUndone;
   end;
   TpvScene3DPlanetVolumeJournalStatus.Permanent:begin
    result:=TpvScene3DPlanetVolumeRefusal.AlreadyPermanent;
   end;
   else begin
    result:=TpvScene3DPlanetVolumeRefusal.Finished;
   end;
  end;
 end else if (aJournalID<fClosedJournalIDsBelow) and not aLegacy then begin
  // Handed out by a history given up (see CloseJournalIDsBelow): never to begin again
  result:=TpvScene3DPlanetVolumeRefusal.Finished;
 end else if JournalHandedOut(aJournalID) then begin
  // Handed out and not used yet; once folded away or aborted it would have a record
  result:=TpvScene3DPlanetVolumeRefusal.None;
 end else begin
  result:=TpvScene3DPlanetVolumeRefusal.Unknown;
 end;
end;}

procedure TpvScene3DPlanetVolumeHistory.AddLegacyJournal(const aID:TpvUInt64);
var Record_:PpvScene3DPlanetVolumeJournalRecord;
begin
 Record_:=FindJournal(aID,true);
 if not assigned(Record_) then begin
  AddJournal(aID,true);
 end;
end;

procedure TpvScene3DPlanetVolumeHistory.AbortJournal(const aID:TpvUInt64);
var Record_:PpvScene3DPlanetVolumeJournalRecord;
begin
 if aID=0 then begin
  exit;
 end;
 Record_:=FindJournal(aID,false);
 if not assigned(Record_) then begin
  Record_:=AddJournal(aID,false);
  Record_^.Status:=TpvScene3DPlanetVolumeJournalStatus.Aborted;
  Record_^.StatusRevision:=fRevision;
 end;
end;

procedure TpvScene3DPlanetVolumeHistory.BeginCommit;
begin
 if fCommitOpen then begin
  raise EpvScene3DPlanetVolumeHistory.Create('Planet volume history: a commit is open already');
 end;
 fCommitOpen:=true;
 fCountCommitEvents:=0;
end;

// A part of the commit being built (copied; its order, identity and revision are set at the commit)
function TpvScene3DPlanetVolumeHistory.AddEvent(const aEvent:TpvScene3DPlanetVolumeEvent):PpvScene3DPlanetVolumeEvent;
begin
 if not fCommitOpen then begin
  raise EpvScene3DPlanetVolumeHistory.Create('Planet volume history: no commit open');
 end;
 if length(fCommitEvents)<=fCountCommitEvents then begin
  SetLength(fCommitEvents,(fCountCommitEvents*2)+4);
 end;
 result:=@fCommitEvents[fCountCommitEvents];
 result^:=aEvent;
 result^.Pages:=Copy(aEvent.Pages,0,aEvent.CountPages);
 result^.Changes:=Copy(aEvent.Changes,0,aEvent.CountChanges);
 result^.Inputs:=Copy(aEvent.Inputs,0,length(aEvent.Inputs));
 result^.BeforeBases:=Copy(aEvent.BeforeBases,0,length(aEvent.BeforeBases));
 result^.BeforeExceptions:=Copy(aEvent.BeforeExceptions,0,length(aEvent.BeforeExceptions));
 inc(fCountCommitEvents);
end;

// The commit as one revision: every part with its operation id and part number, the journals it begins and the states
// it sets. The room for everything is made before anything changes, so that it either all happens or nothing.
function TpvScene3DPlanetVolumeHistory.CommitRevision:TpvUInt64;
//var Index,NewJournals,ReservationIndex:TpvSizeInt;
var Index,NewJournals:TpvSizeInt;
    Event:PpvScene3DPlanetVolumeEvent;
    Record_:PpvScene3DPlanetVolumeJournalRecord;
    //Answer:TpvScene3DPlanetVolumeAnswer;
begin
 if not fCommitOpen then begin
  raise EpvScene3DPlanetVolumeHistory.Create('Planet volume history: no commit open');
 end;
 if fCountCommitEvents=0 then begin
  fCommitOpen:=false;
  result:=0;
  exit;
 end;
 // The rules checked again over the whole commit before anything changes
 for Index:=0 to fCountCommitEvents-1 do begin
  Event:=@fCommitEvents[Index];
  case Event^.Kind of
   TpvScene3DPlanetVolumeEventKind.Undo,TpvScene3DPlanetVolumeEventKind.ForgetJournal:begin
    //if CheckControl(Event^.Kind,Event^.JournalID,Event^.Legacy)<>TpvScene3DPlanetVolumeRefusal.None then begin
    if CheckJournalPart(Event^.Kind,Event^.JournalID,Event^.Legacy,Index)<>TpvScene3DPlanetVolumeRefusal.None then begin
     raise EpvScene3DPlanetVolumeHistory.Create('Planet volume history: a commit changes a journal that is not active');
    end;
   end;
   TpvScene3DPlanetVolumeEventKind.Stroke:begin
    if not TpvScene3DPlanetVolumeStrokes.ValidCanonical(Event^.Stroke) then begin
     raise EpvScene3DPlanetVolumeHistory.Create('Planet volume history: invalid stroke in a commit');
    end;
    if (Event^.JournalID<>0) and Event^.Legacy then begin
     raise EpvScene3DPlanetVolumeHistory.Create('Planet volume history: a stroke in an imported journal');
    end;
    // A stroke may bring an id handed out elsewhere, but may never reopen a closed journal.
    if not (CheckJournalPart(Event^.Kind,Event^.JournalID,Event^.Legacy,Index) in
            [TpvScene3DPlanetVolumeRefusal.None,TpvScene3DPlanetVolumeRefusal.Unknown]) then begin
     raise EpvScene3DPlanetVolumeHistory.Create('Planet volume history: a stroke in a closed journal');
    end;
   end;
   else begin
   end;
  end;
 end;
 // The room
 NewJournals:=0;
 for Index:=0 to fCountCommitEvents-1 do begin
  Event:=@fCommitEvents[Index];
  if (Event^.Kind=TpvScene3DPlanetVolumeEventKind.Stroke) and (Event^.JournalID<>0) and
     not assigned(FindJournal(Event^.JournalID,false)) then begin
   inc(NewJournals);
  end;
 end;
 if length(fJournals)<(fCountJournals+NewJournals) then begin
  SetLength(fJournals,((fCountJournals+NewJournals)*2)+16);
 end;
 if length(fEvents)<(fCountEvents+fCountCommitEvents) then begin
  SetLength(fEvents,((fCountEvents+fCountCommitEvents)*2)+16);
 end;
 // Everything
 inc(fRevision);
 result:=fRevision;
 for Index:=0 to fCountCommitEvents-1 do begin
  Event:=@fCommitEvents[Index];
  Event^.OperationID:=fNextOperationID;
  inc(fNextOperationID);
  Event^.Revision:=fRevision;
  Event^.Part:=Index;
  case Event^.Kind of
   TpvScene3DPlanetVolumeEventKind.Stroke:begin
    if Event^.JournalID<>0 then begin
     Record_:=FindJournal(Event^.JournalID,false);
     if not assigned(Record_) then begin
      Record_:=AddJournal(Event^.JournalID,false);
      Record_^.StatusRevision:=fRevision;
      if Event^.JournalID>=fNextJournalID then begin
       // An id handed out elsewhere (a host before a restart): the counter never goes back below it
       if Event^.JournalID=High(TpvUInt64) then begin
        fNextJournalID:=High(TpvUInt64);
       end else begin
        fNextJournalID:=Event^.JournalID+1;
       end;
      end;
     end;
     inc(Record_^.CountEvents);
    end;
   end;
   TpvScene3DPlanetVolumeEventKind.Undo:begin
    Record_:=FindJournal(Event^.JournalID,Event^.Legacy);
    Record_^.Status:=TpvScene3DPlanetVolumeJournalStatus.Undone;
    Record_^.StatusRevision:=fRevision;
   end;
   TpvScene3DPlanetVolumeEventKind.ForgetJournal:begin
    Record_:=FindJournal(Event^.JournalID,Event^.Legacy);
    Record_^.Status:=TpvScene3DPlanetVolumeJournalStatus.Permanent;
    Record_^.StatusRevision:=fRevision;
   end;
   else begin
   end;
  end;
  fEvents[fCountEvents]:=Event^;
  // The committed event now owns the large arrays. The staging slots may be reused much later.
  Event^.Pages:=nil;
  Event^.Changes:=nil;
  Event^.Inputs:=nil;
  Event^.BeforeBases:=nil;
  Event^.BeforeExceptions:=nil;
  inc(fCountEvents);
 end;
 // The samples of the strokes of an undone journal are no longer needed (its events stay for the order, without
 // effect), see MarkUndone
 for Index:=0 to fCountCommitEvents-1 do begin
  Event:=@fCommitEvents[Index];
  if Event^.Kind=TpvScene3DPlanetVolumeEventKind.Undo then begin
   MarkUndone(Event^.JournalID,Event^.Legacy,fRevision);
  end;
 end;
 // The requests carried out by the commit answered with it, in the same state of the history (a snapshot never holds
 // one of them as still to be done), with the revision of this commit; handed on by TakeCommittedAnswers
 for Index:=0 to fCountCommitEvents-1 do begin
  Event:=@fCommitEvents[Index];
  if (Event^.Request.Player<>0) or (Event^.Request.Series<>0) or (Event^.Request.Number<>0) then begin
   {ReservationIndex:=FindReservationIndex(Event^.Request);
   if (ReservationIndex>=0) and not fReservations[ReservationIndex].Answered then begin
    FillChar(Answer,SizeOf(TpvScene3DPlanetVolumeAnswer),#0);
    Answer.State:=TpvScene3DPlanetVolumeAnswerState.Done;
    Answer.Revision:=fRevision;
    Answer.JournalID:=Event^.JournalID;
    Answer.AnswerNumber:=TakeAnswerNumber;
    if AnswerRequest(Event^.Request,Answer) then begin
     if length(fCommittedAnswers)<=fCountCommittedAnswers then begin
      SetLength(fCommittedAnswers,(fCountCommittedAnswers*2)+16);
     end;
     fCommittedAnswers[fCountCommittedAnswers].ID:=Event^.Request;
     fCommittedAnswers[fCountCommittedAnswers].Answer:=Answer;
     inc(fCountCommittedAnswers);
    end;
   end;}
   FinishRequest(Event^.Request,TpvScene3DPlanetVolumeAnswerState.Done,TpvScene3DPlanetVolumeRefusal.None,fRevision,Event^.JournalID);
  end;
 end;
 fCountCommitEvents:=0;
 fCommitOpen:=false;
end;

function TpvScene3DPlanetVolumeHistory.TakeCommittedAnswers(out aAnswers:TpvScene3DPlanetVolumeAnswerRecords):TpvSizeInt;
begin
 result:=fCountCommittedAnswers;
 aAnswers:=Copy(fCommittedAnswers,0,fCountCommittedAnswers);
 fCountCommittedAnswers:=0;
end;

procedure TpvScene3DPlanetVolumeHistory.AbortCommit;
var Index:TpvSizeInt;
begin
 for Index:=0 to fCountCommitEvents-1 do begin
  fCommitEvents[Index].Pages:=nil;
  fCommitEvents[Index].Changes:=nil;
  fCommitEvents[Index].Inputs:=nil;
  fCommitEvents[Index].BeforeBases:=nil;
  fCommitEvents[Index].BeforeExceptions:=nil;
 end;
 fCountCommitEvents:=0;
 fCommitOpen:=false;
end;

procedure TpvScene3DPlanetVolumeHistory.CloseOpenGestures;
type TEventKind=TpvScene3DPlanetVolumeEventKind;
     TStrokeKind=TpvScene3DPlanetVolumeStrokeKind;
     TPlayerMap=TpvHashMap<TpvUInt64,TpvSizeInt>;
     TPresses=record
      Flatten,Smooth:TpvSizeInt;
     end;
var First,Index,Player,Count:TpvSizeInt;
    Players:TPlayerMap;
    Presses:array of TPresses;
    Event:PpvScene3DPlanetVolumeEvent;
    Ending:TpvScene3DPlanetVolumeEvent;

 procedure NoteEnd(const aIndex:TpvSizeInt);
 begin
  Ending.Gesture:=fEvents[aIndex].Gesture;
  AddEvent(Ending);
 end;

begin
 // An undo ended every press. Only the strokes since then can still own tool state.
 First:=fCountEvents;
 while (First>0) and (fEvents[First-1].Kind<>TEventKind.Undo) do begin
  dec(First);
 end;
 if First=fCountEvents then begin
  exit;
 end;
 // Keep the last stroke of each open tool, even for the unnamed local press. The map
 // only locates players. Their order in the commit comes from the history itself.
 Count:=0;
 Presses:=nil;
 Players:=TPlayerMap.Create(-1);
 try
  for Index:=First to fCountEvents-1 do begin
   Event:=@fEvents[Index];
   case Event^.Kind of
    TEventKind.Stroke:begin
     if not (Event^.Stroke.Kind in [Ord(TStrokeKind.Flatten),Ord(TStrokeKind.Smooth)]) or not EventInEffect(Index) then begin
      continue;
     end;
     Player:=Players[Event^.Gesture.Player];
     if Player<0 then begin
      Player:=Count;
      Players[Event^.Gesture.Player]:=Player;
      if length(Presses)<=Count then begin
       SetLength(Presses,(Count*2)+8);
      end;
      Presses[Player].Flatten:=-1;
      Presses[Player].Smooth:=-1;
      inc(Count);
     end;
     if Event^.Stroke.Kind=Ord(TStrokeKind.Flatten) then begin
      Presses[Player].Flatten:=Index;
     end else begin
      Presses[Player].Smooth:=Index;
     end;
    end;
    TEventKind.ForgetFlatten,TEventKind.GestureEnd:begin
     Player:=Players[Event^.Gesture.Player];
     if Player>=0 then begin
      Presses[Player].Flatten:=-1;
      if Event^.Kind=TEventKind.GestureEnd then begin
       Presses[Player].Smooth:=-1;
      end;
      // The order of the next presses must not depend on a closed prefix another peer folded.
      if Presses[Player].Smooth<0 then begin
       Players[Event^.Gesture.Player]:=-1;
      end;
     end;
    end;
    else begin
    end;
   end;
  end;
 finally
  Players.Free;
 end;
 // No request owns this boundary. It neither consumes a reservation nor advances the
 // answer sequence. An empty commit takes no revision.
 Ending:=Default(TpvScene3DPlanetVolumeEvent);
 Ending.Kind:=TEventKind.GestureEnd;
 BeginCommit;
 try
  for Player:=0 to Count-1 do begin
   if Presses[Player].Flatten>=0 then begin
    NoteEnd(Presses[Player].Flatten);
   end;
   if (Presses[Player].Smooth>=0) and
      ((Presses[Player].Flatten<0) or
       (fEvents[Presses[Player].Flatten].Gesture.Serial<>fEvents[Presses[Player].Smooth].Gesture.Serial)) then begin
    NoteEnd(Presses[Player].Smooth);
   end;
  end;
  CommitRevision;
 except
  AbortCommit;
  raise;
 end;
end;

function TpvScene3DPlanetVolumeHistory.TakeAnswerNumber:TpvUInt64;
begin
 inc(fAnswerNumber);
 result:=fAnswerNumber;
end;

function TpvScene3DPlanetVolumeHistory.Mark:TRevisionMark;
begin
 result.Revision:=fRevision;
 result.AnswerNumber:=fAnswerNumber;
end;

// Whether an event is still in effect: a stroke not undone (a stroke of an undone journal keeps its place without
// effect; legacy journals have no events here)
function TpvScene3DPlanetVolumeHistory.EventInEffect(const aIndex:TpvSizeInt):Boolean;
var Event:PpvScene3DPlanetVolumeEvent;
    Record_:PpvScene3DPlanetVolumeJournalRecord;
begin
 Event:=@fEvents[aIndex];
 if Event^.Kind<>TpvScene3DPlanetVolumeEventKind.Stroke then begin
  result:=false;
  exit;
 end;
 if Event^.JournalID=0 then begin
  result:=true;
  exit;
 end;
 Record_:=FindJournal(Event^.JournalID,false);
 result:=not (assigned(Record_) and (Record_^.Status=TpvScene3DPlanetVolumeJournalStatus.Undone));
end;

// Folding (see the unit comment)
function TpvScene3DPlanetVolumeHistory.Fold(const aPoint,aStatusRevision:TpvUInt64;const aShift:Boolean):Boolean;
var Index,Kept:TpvSizeInt;
    Point:TpvUInt64;
    Event:PpvScene3DPlanetVolumeEvent;
    Record_:PpvScene3DPlanetVolumeJournalRecord;
    TargetHasLater:Boolean;
    Other:TpvSizeInt;
begin
 result:=false;
 if fCommitOpen or (aStatusRevision>fRevision) or (aPoint>aStatusRevision) then begin
  exit;
 end;
 Point:=aPoint;
 // An active journal (at the status revision) with an event at or before the point: refused, or the point moved before
 // its first event
 for Index:=0 to fCountEvents-1 do begin
  Event:=@fEvents[Index];
  if Event^.Revision>Point then begin
   break;
  end;
  if (Event^.Kind=TpvScene3DPlanetVolumeEventKind.Stroke) and (Event^.JournalID<>0) then begin
   Record_:=FindJournal(Event^.JournalID,false);
   if assigned(Record_) and
      ((Record_^.Status=TpvScene3DPlanetVolumeJournalStatus.Active) or (Record_^.StatusRevision>aStatusRevision)) then begin
    if aShift then begin
     if Event^.Revision=0 then begin
      exit;
     end;
     Point:=Event^.Revision-1;
     break;
    end else begin
     exit;
    end;
   end;
  end;
 end;
 if Point<=fFoldPoint then begin
  // Nothing to fold (or only what was folded before)
  result:=(Point=aPoint) or aShift;
  if result and (fFoldStatusRevision<aStatusRevision) then begin
   fFoldStatusRevision:=aStatusRevision;
  end;
  exit;
 end;
 // The events at or before the point taken out; the journals they belonged to marked folded; a control event at or
 // before the status revision whose journal keeps no event after the point folded with it
 Kept:=0;
 for Index:=0 to fCountEvents-1 do begin
  Event:=@fEvents[Index];
  if Event^.Revision<=Point then begin
   if (Event^.Kind=TpvScene3DPlanetVolumeEventKind.Stroke) and (Event^.JournalID<>0) then begin
    Record_:=FindJournal(Event^.JournalID,false);
    if assigned(Record_) then begin
     dec(Record_^.CountEvents);
     Record_^.FoldedAt:=Point;
    end;
   end;
   continue;
  end;
  if ((Event^.Kind=TpvScene3DPlanetVolumeEventKind.Undo) or (Event^.Kind=TpvScene3DPlanetVolumeEventKind.ForgetJournal)) and
     (Event^.Revision<=aStatusRevision) and not Event^.Legacy then begin
   TargetHasLater:=false;
   for Other:=0 to fCountEvents-1 do begin
    if (fEvents[Other].Revision>Point) and (fEvents[Other].Kind=TpvScene3DPlanetVolumeEventKind.Stroke) and
       (fEvents[Other].JournalID=Event^.JournalID) then begin
     TargetHasLater:=true;
     break;
    end;
   end;
   if not TargetHasLater then begin
    continue;
   end;
  end;
  if Kept<>Index then begin
   fEvents[Kept]:=fEvents[Index];
  end;
  inc(Kept);
 end;
 for Index:=Kept to fCountEvents-1 do begin
  fEvents[Index].Pages:=nil;
  fEvents[Index].Changes:=nil;
  fEvents[Index].Inputs:=nil;
  fEvents[Index].BeforeBases:=nil;
  fEvents[Index].BeforeExceptions:=nil;
 end;
 fCountEvents:=Kept;
 fFoldPoint:=Point;
 fFoldStatusRevision:=aStatusRevision;
 result:=Point=aPoint;
 if aShift then begin
  result:=true;
 end;
end;

// See the declaration
function TpvScene3DPlanetVolumeHistory.PayloadBytes:TpvInt64;
var Index:TpvSizeInt;
    Event:PpvScene3DPlanetVolumeEvent;
begin
 result:=0;
 for Index:=0 to fCountEvents-1 do begin
  Event:=@fEvents[Index];
  inc(result,TpvInt64(length(Event^.Pages))*SizeOf(TpvUInt32));
  inc(result,TpvInt64(length(Event^.Changes))*SizeOf(TpvScene3DPlanetVolumeSampleChange));
  inc(result,TpvInt64(length(Event^.Inputs))*SizeOf(TpvScene3DPlanetVolumeData.TColumnBasis));
  inc(result,TpvInt64(length(Event^.BeforeBases))*SizeOf(TpvScene3DPlanetVolumeData.TColumnBasis));
  inc(result,TpvInt64(length(Event^.BeforeExceptions))*SizeOf(TpvScene3DPlanetVolumeData.TColumnBasis));
 end;
end;

// A later undo may need strokes before its journal, even one begun after this fold. IncludePress
// reads the tool state and IncludeGesture also reaches named strokes up to an end or an undo.
// Keep the controls in the remaining history intact, in particular an undo ending all presses.
procedure TpvScene3DPlanetVolumeHistory.FoldForBudget;
type TEventKind=TpvScene3DPlanetVolumeEventKind;
     TStrokeKind=TpvScene3DPlanetVolumeStrokeKind;
     TPlayerMap=TpvHashMap<TpvUInt64,TpvSizeInt>;
const FloorOpen=1;
      UntilEnd=2;
var Index,Open,OldState,State:TpvSizeInt;
    Point,RequiredRevision:TpvUInt64;
    Players:TPlayerMap;
    Event:PpvScene3DPlanetVolumeEvent;
    Record_:PpvScene3DPlanetVolumeJournalRecord;
begin
 if fCommitOpen or (fCountEvents=0) then begin
  exit;
 end;
 Point:=fFoldPoint;
 RequiredRevision:=fFoldStatusRevision;
 Open:=0;
 Players:=TPlayerMap.Create(0);
 try
  for Index:=0 to fCountEvents-1 do begin
   Event:=@fEvents[Index];
   if (fFirstUnsentRevision<>0) and (Event^.Revision>=fFirstUnsentRevision) then begin
    break;
   end;
   if Event^.Kind=TEventKind.Undo then begin
    Players.Clear(false);
    Open:=0;
   end else begin
    OldState:=Players[Event^.Gesture.Player];
    State:=OldState;
    case Event^.Kind of
     TEventKind.Stroke:begin
      if Event^.JournalID<>0 then begin
       Record_:=FindJournal(Event^.JournalID,false);
       if (not assigned(Record_)) or (Record_^.Status=TpvScene3DPlanetVolumeJournalStatus.Active) then begin
        break;
       end;
       if RequiredRevision<Record_^.StatusRevision then begin
        RequiredRevision:=Record_^.StatusRevision;
       end;
      end;
      if EventInEffect(Index) then begin
       if (not NoGesture(Event^.Gesture)) or (Event^.Stroke.Kind=Ord(TStrokeKind.Smooth)) then begin
        State:=State or UntilEnd;
       end else if Event^.Stroke.Kind=Ord(TStrokeKind.Flatten) then begin
        State:=State or FloorOpen;
       end;
      end;
     end;
     TEventKind.ForgetFlatten:begin
      State:=State and not FloorOpen;
     end;
     TEventKind.GestureEnd:begin
      State:=0;
     end;
     else begin
     end;
    end;
    if State<>OldState then begin
     Players[Event^.Gesture.Player]:=State;
     inc(Open,Ord(State<>0)-Ord(OldState<>0));
    end;
   end;
   if (Open=0) and (Event^.Revision>=RequiredRevision) and
      ((Index+1=fCountEvents) or (fEvents[Index+1].Revision<>Event^.Revision)) then begin
    Point:=Event^.Revision;
   end;
  end;
 finally
  Players.Free;
 end;
 if Point>fFoldPoint then begin
  Fold(Point,Point,false);
 end;
end;

// What undoing a journal takes: the first event of the journal still in effect, then every event after it whose pages
// (written or read around them) meet the pages concerned so far joins them, until nothing more joins; the events of a
// gesture go together (the state of a press comes from its events before), which may move the first event earlier
function TpvScene3DPlanetVolumeHistory.PlanUndo(const aJournalID:TpvUInt64;const aOnReadPages:TpvScene3DPlanetVolumeReadPagesEvent;
                                               out aPlan:TpvScene3DPlanetVolumeUndoPlan;const aColumnResolution:TpvInt32):Boolean;
type TData=TpvScene3DPlanetVolumeData;
const ColumnBlockMask=(TpvUInt32(1) shl TData.KeyShiftZ)-1;
      // Canonical stroke ordinals and flag, shared with the stroke passes.
      //FlattenKind=6;
      //SmoothKind=7;
      //FlagRestart=TpvUInt32(1) shl 3;
      FlattenKind=Ord(TpvScene3DPlanetVolumeStrokeKind.Flatten);
      SmoothKind=Ord(TpvScene3DPlanetVolumeStrokeKind.Smooth);
      FlagRestart=TpvScene3DPlanetVolumeStroke.FlagRestart;
//var Index,PageIndex,Other:TpvSizeInt;
var Index,PageIndex:TpvSizeInt;
    Event:PpvScene3DPlanetVolumeEvent;
    Concerned,PressVisited:array of Boolean;
    Pages,Around:TpvScene3DPlanetVolumePageKeys;
    CountPages,CountAround:TpvSizeInt;
    Blocks,ReadBlocks:TpvScene3DPlanetVolumePageKeys;
    CountBlocks,CountReadBlocks:TpvSizeInt;
    Changed,Meets:Boolean;
    First:TpvSizeInt;

 // The pages an event writes and reads around them, into Around (sorted, each once)
 procedure EventPages(const aEvent:PpvScene3DPlanetVolumeEvent);
 var Index,Count:TpvSizeInt;
     PageX,PageY,OffsetX,OffsetY,ColumnX,ColumnY:TpvInt32;
 begin
  CountAround:=0;
  if length(Around)<aEvent^.CountPages then begin
   SetLength(Around,(aEvent^.CountPages*2)+16);
  end;
  for Index:=0 to aEvent^.CountPages-1 do begin
   Around[CountAround]:=aEvent^.Pages[Index];
   inc(CountAround);
  end;
  if assigned(aOnReadPages) then begin
   for Index:=0 to aEvent^.CountPages-1 do begin
    aOnReadPages(aEvent^.Pages[Index],Around,CountAround);
   end;
  end;
  CountAround:=SortUniquePageKeys(Around,CountAround);

  // A basis belongs to all layers. Project candidate pages and map inputs onto the column grid for
  // dependencies only. A far layer does not need a page of its own in the rollback buffer.
  Count:=aEvent^.CountPages+length(aEvent^.Inputs);
  if length(ReadBlocks)<Count then begin
   SetLength(ReadBlocks,Count);
  end;
  for Index:=0 to aEvent^.CountPages-1 do begin
   ReadBlocks[Index]:=aEvent^.Pages[Index] and ColumnBlockMask;
  end;
  for Index:=0 to length(aEvent^.Inputs)-1 do begin
   ReadBlocks[aEvent^.CountPages+Index]:=aEvent^.Inputs[Index].Key;
  end;
  Count:=SortUniquePageKeys(ReadBlocks,Count);
  CountReadBlocks:=Count;
  if length(ReadBlocks)<((Count*9)+CountAround) then begin
   SetLength(ReadBlocks,(Count*9)+CountAround);
  end;
  if aColumnResolution>0 then begin
   for Index:=0 to Count-1 do begin
    PageX:=ReadBlocks[Index] and TData.KeyMask;
    PageY:=(ReadBlocks[Index] shr TData.KeyShiftY) and TData.KeyMask;
    for OffsetY:=-1 to 1 do begin
     for OffsetX:=-1 to 1 do begin
      if (OffsetX<>0) or (OffsetY<>0) then begin
       TData.WrapColumn((PageX+OffsetX) shl TData.PageShift,(PageY+OffsetY) shl TData.PageShift,aColumnResolution,ColumnX,ColumnY);
       ReadBlocks[CountReadBlocks]:=TpvUInt32(ColumnX shr TData.PageShift) or (TpvUInt32(ColumnY shr TData.PageShift) shl TData.KeyShiftY);
       inc(CountReadBlocks);
      end;
     end;
    end;
   end;
  end;
  for Index:=0 to CountAround-1 do begin
   ReadBlocks[CountReadBlocks]:=Around[Index] and ColumnBlockMask;
   inc(CountReadBlocks);
  end;
  CountReadBlocks:=SortUniquePageKeys(ReadBlocks,CountReadBlocks);
 end;

 // The pages of Around added to Pages
 procedure AddAround;
 var Index:TpvSizeInt;
 begin
  if length(Pages)<(CountPages+CountAround) then begin
   SetLength(Pages,((CountPages+CountAround)*2)+16);
  end;
  for Index:=0 to CountAround-1 do begin
   Pages[CountPages]:=Around[Index];
   inc(CountPages);
  end;
  CountPages:=SortUniquePageKeys(Pages,CountPages);
  if length(Blocks)<(CountBlocks+CountReadBlocks) then begin
   SetLength(Blocks,((CountBlocks+CountReadBlocks)*2)+16);
  end;
  for Index:=0 to CountReadBlocks-1 do begin
   Blocks[CountBlocks]:=ReadBlocks[Index];
   inc(CountBlocks);
  end;
  CountBlocks:=SortUniquePageKeys(Blocks,CountBlocks);
 end;

 procedure IncludeStroke(const aIndex:TpvSizeInt);
 begin
  if not Concerned[aIndex] then begin
   Concerned[aIndex]:=true;
   EventPages(@fEvents[aIndex]);
   AddAround;
   Changed:=true;
   if aIndex<First then begin
    First:=aIndex;
   end;
  end;
 end;

 // A new connection can reuse a serial. Even a matching key belongs to a different
 // gesture on the far side of the player's end or an undo of any player.
 procedure IncludeGesture(const aIndex,aStep:TpvSizeInt);
 var Cursor:TpvSizeInt;
     Item:PpvScene3DPlanetVolumeEvent;
 begin
  Cursor:=aIndex+aStep;
  while (Cursor>=0) and (Cursor<fCountEvents) do begin
   Item:=@fEvents[Cursor];
   if (Item^.Kind=TpvScene3DPlanetVolumeEventKind.Undo) or
      ((Item^.Kind=TpvScene3DPlanetVolumeEventKind.GestureEnd) and
       (Item^.Gesture.Player=fEvents[aIndex].Gesture.Player)) then begin
    break;
   end;
   if not Concerned[Cursor] and SameGesture(Item^.Gesture,fEvents[aIndex].Gesture) and EventInEffect(Cursor) then begin
    IncludeStroke(Cursor);
   end;
   inc(Cursor,aStep);
  end;
 end;

 // A press also has state when the gesture is unnamed, or when successive requests have different serials.
 // Include both the strokes that made the state and those that can see the effect of its change.
 procedure IncludePress(const aIndex:TpvSizeInt);
 var Source:PpvScene3DPlanetVolumeEvent;
     Smooth:Boolean;

  procedure Walk(const aStep:TpvSizeInt);
  var Cursor:TpvSizeInt;
      Item:PpvScene3DPlanetVolumeEvent;
      Restart:Boolean;
  begin
   Cursor:=aIndex+aStep;
   while (Cursor>=0) and (Cursor<fCountEvents) do begin
    Item:=@fEvents[Cursor];
    if Item^.Kind=TpvScene3DPlanetVolumeEventKind.Undo then begin
     break;
    end;
    if Item^.Gesture.Player=Source^.Gesture.Player then begin
     if (Item^.Kind=TpvScene3DPlanetVolumeEventKind.GestureEnd) or
        ((not Smooth) and (Item^.Kind=TpvScene3DPlanetVolumeEventKind.ForgetFlatten)) then begin
      break;
     end;
     if (Item^.Kind=TpvScene3DPlanetVolumeEventKind.Stroke) and (Item^.Stroke.Kind=Source^.Stroke.Kind) and
        (Smooth or (Item^.Stroke.StrokeID=Source^.Stroke.StrokeID)) and EventInEffect(Cursor) then begin
      // A restart is part of the new press, never the preceding one.
      Restart:=Smooth and ((Item^.Stroke.Flags and FlagRestart)<>0);
      if Restart and (aStep>0) then begin
       break;
      end;
      PressVisited[Cursor]:=true;
      IncludeStroke(Cursor);
      if Restart then begin
       break;
      end;
     end;
    end;
    inc(Cursor,aStep);
   end;
  end;

 begin
  Source:=@fEvents[aIndex];
  Smooth:=Source^.Stroke.Kind=SmoothKind;
  if not (Smooth or ((Source^.Stroke.Kind=FlattenKind) and (Source^.Stroke.StrokeID<>0))) then begin
   exit;
  end;
  PressVisited[aIndex]:=true;
  if (not Smooth) or ((Source^.Stroke.Flags and FlagRestart)=0) then begin
   Walk(-1);
  end;
  Walk(1);
 end;

begin
 aPlan.First:=-1;
 aPlan.Revert:=nil;
 aPlan.CountRevert:=0;
 aPlan.Replay:=nil;
 aPlan.CountReplay:=0;
 aPlan.Pages:=nil;
 aPlan.CountPages:=0;
 result:=false;
 Concerned:=nil;
 SetLength(Concerned,fCountEvents);
 Pages:=nil;
 CountPages:=0;
 Around:=nil;
 CountAround:=0;
 Blocks:=nil;
 CountBlocks:=0;
 ReadBlocks:=nil;
 CountReadBlocks:=0;

 // The events of the journal
 First:=-1;
 for Index:=0 to fCountEvents-1 do begin
  Event:=@fEvents[Index];
  Concerned[Index]:=false;
  if (Event^.Kind=TpvScene3DPlanetVolumeEventKind.Stroke) and (Event^.JournalID=aJournalID) and (aJournalID<>0) and
     EventInEffect(Index) then begin
   Concerned[Index]:=true;
   if First<0 then begin
    First:=Index;
   end;
   EventPages(Event);
   AddAround;
  end;
 end;
 if First<0 then begin
  exit;
 end;
 PressVisited:=nil;
 SetLength(PressVisited,fCountEvents);

 // Everything that depends on them, until nothing more joins
 repeat
  Changed:=false;
  for Index:=First to fCountEvents-1 do begin
   if Concerned[Index] or not EventInEffect(Index) then begin
    continue;
   end;
   Event:=@fEvents[Index];
   EventPages(Event);
   Meets:=false;
   //for PageIndex:=0 to CountAround-1 do begin
   // if SortedPageKeysContain(Pages,CountPages,Around[PageIndex]) then begin
   for PageIndex:=0 to CountReadBlocks-1 do begin
    if SortedPageKeysContain(Blocks,CountBlocks,ReadBlocks[PageIndex]) then begin
     Meets:=true;
     break;
    end;
   end;
   if Meets then begin
    Concerned[Index]:=true;
    AddAround;
    Changed:=true;
   end;
  end;
  // The events of a gesture go together: all events in effect of a gesture of which one is concerned (the earlier ones
  // make the state of its press), which may move the first event earlier
  for Index:=0 to fCountEvents-1 do begin
   //if (not Concerned[Index]) or NoGesture(fEvents[Index].Gesture) then begin
   if not Concerned[Index] then begin
    continue;
   end;
   if not PressVisited[Index] then begin
    IncludePress(Index);
   end;
   if NoGesture(fEvents[Index].Gesture) then begin
    continue;
   end;
   IncludeGesture(Index,-1);
   IncludeGesture(Index,1);
{$if false}
   for Other:=0 to fCountEvents-1 do begin
    if (not Concerned[Other]) and EventInEffect(Other) and SameGesture(fEvents[Other].Gesture,fEvents[Index].Gesture) then begin
     {Concerned[Other]:=true;
     EventPages(@fEvents[Other]);
     AddAround;
     Changed:=true;
     if Other<First then begin
      First:=Other;
     end;}
     IncludeStroke(Other);
    end;
   end;
{$ifend}
  end;
 until not Changed;

 // The plan: the samples put back for every concerned event from the last to the first, then the concerned events not
 // of the journal run again in order
 aPlan.First:=First;
 SetLength(aPlan.Revert,fCountEvents-First);
 SetLength(aPlan.Replay,fCountEvents-First);
 for Index:=fCountEvents-1 downto First do begin
  if Concerned[Index] then begin
   aPlan.Revert[aPlan.CountRevert]:=Index;
   inc(aPlan.CountRevert);
  end;
 end;
 for Index:=First to fCountEvents-1 do begin
  if Concerned[Index] and (fEvents[Index].JournalID<>aJournalID) then begin
   aPlan.Replay[aPlan.CountReplay]:=Index;
   inc(aPlan.CountReplay);
  end;
 end;
 aPlan.Pages:=Copy(Pages,0,CountPages);
 aPlan.CountPages:=CountPages;
 result:=true;
end;

// The journal undone: the samples of its strokes dropped (they keep their place in the order without effect)
procedure TpvScene3DPlanetVolumeHistory.MarkUndone(const aJournalID:TpvUInt64;const aLegacy:Boolean;const aRevision:TpvUInt64);
var Index:TpvSizeInt;
    Record_:PpvScene3DPlanetVolumeJournalRecord;
begin
 // In the name space of the undo (an imported journal and a native one may have the same number)
 Record_:=FindJournal(aJournalID,aLegacy);
 if assigned(Record_) then begin
  Record_^.Status:=TpvScene3DPlanetVolumeJournalStatus.Undone;
  if Record_^.StatusRevision<aRevision then begin
   Record_^.StatusRevision:=aRevision;
  end;
 end;
 for Index:=0 to fCountEvents-1 do begin
  if (fEvents[Index].Kind=TpvScene3DPlanetVolumeEventKind.Stroke) and (fEvents[Index].JournalID=aJournalID) and
     (fEvents[Index].Legacy=aLegacy) then begin
   fEvents[Index].Changes:=nil;
   fEvents[Index].CountChanges:=0;
   fEvents[Index].Inputs:=nil;
   fEvents[Index].BeforeBases:=nil;
   fEvents[Index].BeforeExceptions:=nil;
  end;
 end;
end;

procedure TpvScene3DPlanetVolumeHistory.MarkPermanent(const aJournalID:TpvUInt64;const aRevision:TpvUInt64);
var Record_:PpvScene3DPlanetVolumeJournalRecord;
begin
 Record_:=FindJournal(aJournalID,false);
 if assigned(Record_) then begin
  Record_^.Status:=TpvScene3DPlanetVolumeJournalStatus.Permanent;
  if Record_^.StatusRevision<aRevision then begin
   Record_^.StatusRevision:=aRevision;
  end;
 end;
end;

procedure TpvScene3DPlanetVolumeHistory.SetEventChanges(const aIndex:TpvSizeInt;const aPages:TpvScene3DPlanetVolumePageKeys;const aCountPages:TpvSizeInt;
                                                        const aChanges:TpvScene3DPlanetVolumeSampleChanges;const aCountChanges:TpvSizeInt);
var Event:PpvScene3DPlanetVolumeEvent;
begin
 Event:=@fEvents[aIndex];
 Event^.Pages:=Copy(aPages,0,aCountPages);
 Event^.CountPages:=aCountPages;
 Event^.Changes:=Copy(aChanges,0,aCountChanges);
 Event^.CountChanges:=aCountChanges;
end;

procedure TpvScene3DPlanetVolumeHistory.SetEventBases(const aIndex:TpvSizeInt;const aInputs,aBeforeBases,aBeforeExceptions:TpvScene3DPlanetVolumeData.TColumnBases);
var Event:PpvScene3DPlanetVolumeEvent;
begin
 Event:=@fEvents[aIndex];
 Event^.Inputs:=Copy(aInputs,0,length(aInputs));
 Event^.BeforeBases:=Copy(aBeforeBases,0,length(aBeforeBases));
 Event^.BeforeExceptions:=Copy(aBeforeExceptions,0,length(aBeforeExceptions));
end;

// The series of a player, -1 where none (sorted by player, then series)
function TpvScene3DPlanetVolumeHistory.FindSeriesIndex(const aPlayer,aSeries:TpvUInt64):TpvSizeInt;
var Index:TpvSizeInt;
begin
 for Index:=0 to fCountSeries-1 do begin
  if (fSeries[Index].Player=aPlayer) and (fSeries[Index].Series=aSeries) then begin
   result:=Index;
   exit;
  end;
 end;
 result:=-1;
end;

// The series of a player, made where there is none (at its sorted place)
function TpvScene3DPlanetVolumeHistory.GetSeries(const aPlayer,aSeries:TpvUInt64):PpvScene3DPlanetVolumeSeries;
var Index,Place:TpvSizeInt;
begin
 Index:=FindSeriesIndex(aPlayer,aSeries);
 if Index>=0 then begin
  result:=@fSeries[Index];
  exit;
 end;
 if length(fSeries)<=fCountSeries then begin
  SetLength(fSeries,(fCountSeries*2)+4);
 end;
 Place:=fCountSeries;
 while (Place>0) and
       ((fSeries[Place-1].Player>aPlayer) or ((fSeries[Place-1].Player=aPlayer) and (fSeries[Place-1].Series>aSeries))) do begin
  fSeries[Place]:=fSeries[Place-1];
  dec(Place);
 end;
 inc(fCountSeries);
 result:=@fSeries[Place];
 result^.Player:=aPlayer;
 result^.Series:=aSeries;
 result^.Highest:=0;
 result^.Answered:=nil;
 result^.CountAnswered:=0;
end;

// The index of a number among the numbers answered of a series, -1 where it is not there
function TpvScene3DPlanetVolumeHistory.FindAnsweredIndex(const aSeries:PpvScene3DPlanetVolumeSeries;const aNumber:TpvUInt64):TpvSizeInt;
var Low,High,Middle:TpvSizeInt;
begin
 Low:=0;
 High:=aSeries^.CountAnswered-1;
 while Low<=High do begin
  Middle:=(Low+High) shr 1;
  if aSeries^.Answered[Middle].Number<aNumber then begin
   Low:=Middle+1;
  end else if aSeries^.Answered[Middle].Number>aNumber then begin
   High:=Middle-1;
  end else begin
   result:=Middle;
   exit;
  end;
 end;
 result:=-1;
end;

// The index of the reservation of a request, -1 where there is none
function TpvScene3DPlanetVolumeHistory.FindReservationIndex(const aID:TpvScene3DPlanetVolumeRequestID):TpvSizeInt;
var Index:TpvSizeInt;
begin
 for Index:=0 to fCountReservations-1 do begin
  if SameRequestID(fReservations[Index].ID,aID) then begin
   result:=Index;
   exit;
  end;
 end;
 result:=-1;
end;

// A number noted answered in its series: kept sorted, the highest number answered without gap moved on over the numbers
// above it, the answers below the window dropped
//procedure TpvScene3DPlanetVolumeHistory.NoteAnswered(const aID:TpvScene3DPlanetVolumeRequestID;const aContentHash:TpvUInt64;const aAnswer:TpvScene3DPlanetVolumeAnswer);
procedure TpvScene3DPlanetVolumeHistory.NoteAnswered(const aID:TpvScene3DPlanetVolumeRequestID;const aContentHash:TpvUInt64;var aAnswer:TpvScene3DPlanetVolumeAnswer);
var Series:PpvScene3DPlanetVolumeSeries;
    Index,Place,Kept:TpvSizeInt;
begin
 Series:=GetSeries(aID.Player,aID.Series);
 if FindAnsweredIndex(Series,aID.Number)>=0 then begin
  exit;
 end;
 if length(Series^.Answered)<=Series^.CountAnswered then begin
  SetLength(Series^.Answered,(Series^.CountAnswered*2)+16);
 end;
 Place:=Series^.CountAnswered;
 while (Place>0) and (Series^.Answered[Place-1].Number>aID.Number) do begin
  Series^.Answered[Place]:=Series^.Answered[Place-1];
  dec(Place);
 end;
 Series^.Answered[Place].Number:=aID.Number;
 Series^.Answered[Place].ContentHash:=aContentHash;
 //Series^.Answered[Place].Answer:=aAnswer;
 inc(Series^.CountAnswered);
 // The highest number answered without gap
 while (Series^.Highest<High(TpvUInt64)) and (FindAnsweredIndex(Series,Series^.Highest+1)>=0) do begin
  inc(Series^.Highest);
 end;
 // A repeat and the initial delivery carry exactly the watermark at completion.
 aAnswer.Highest:=Series^.Highest;
 Series^.Answered[Place].Answer:=aAnswer;
 // The window below it kept
 Kept:=0;
 for Index:=0 to Series^.CountAnswered-1 do begin
  if (Series^.Answered[Index].Number>Series^.Highest) or
     ((Series^.Highest-Series^.Answered[Index].Number)<TpvUInt64(QueueDepth)) then begin
   if Kept<>Index then begin
    Series^.Answered[Kept]:=Series^.Answered[Index];
   end;
   inc(Kept);
  end;
 end;
 Series^.CountAnswered:=Kept;
end;

// The reservations answered at the front dropped (an answered one stays at its place while one before it is open)
procedure TpvScene3DPlanetVolumeHistory.DropAnsweredPrefix;
var Index,Dropped:TpvSizeInt;
begin
 Dropped:=0;
 while (Dropped<fCountReservations) and fReservations[Dropped].Answered do begin
  inc(Dropped);
 end;
 if Dropped>0 then begin
  for Index:=0 to Dropped-1 do begin
   fReservations[Index].Payload:=nil;
  end;
  for Index:=Dropped to fCountReservations-1 do begin
   fReservations[Index-Dropped]:=fReservations[Index];
  end;
  for Index:=fCountReservations-Dropped to fCountReservations-1 do begin
   fReservations[Index].Payload:=nil;
  end;
  dec(fCountReservations,Dropped);
 end;
end;

// A request offered (see the unit comment): first whether its number lies at or below the highest one answered without
// gap (an answer kept, a conflict or too old), else whether it lies within the window above it, then whether it is
// answered or in work already; else accepted as new work with a reservation, unless the queue is full (busy, nothing
// kept)
function TpvScene3DPlanetVolumeHistory.AcceptRequest(const aRequest:TpvScene3DPlanetVolumeRequest;const aQueueFull:Boolean;out aAnswer:TpvScene3DPlanetVolumeAnswer):TpvScene3DPlanetVolumeAcceptance;
var Gesture:TpvScene3DPlanetVolumeGestureKey;
    Index:TpvSizeInt;
begin
 if not ValidRequest(aRequest) then begin
  FillChar(aAnswer,SizeOf(TpvScene3DPlanetVolumeAnswer),#0);
  aAnswer.State:=TpvScene3DPlanetVolumeAnswerState.Rejected;
  aAnswer.Refusal:=TpvScene3DPlanetVolumeRefusal.Invalid;
  result:=TpvScene3DPlanetVolumeAcceptance.Refused;
  exit;
 end;
 Gesture.Player:=0;
 Gesture.Serial:=0;
 for Index:=0 to length(aRequest.Parts)-1 do begin
  if not NoGesture(aRequest.Parts[Index].Gesture) then begin
   Gesture:=aRequest.Parts[Index].Gesture;
   break;
  end;
 end;
 result:=AcceptEncoded(aRequest.ID,aRequest.Kind,Gesture,EncodeRequest(aRequest),aQueueFull,aAnswer);
end;

function TpvScene3DPlanetVolumeHistory.AcceptEncoded(const aID:TpvScene3DPlanetVolumeRequestID;const aKind:TpvScene3DPlanetVolumeRequestKind;
                                                     const aGesture:TpvScene3DPlanetVolumeGestureKey;const aPayload:TBytes;
                                                     const aQueueFull:Boolean;out aAnswer:TpvScene3DPlanetVolumeAnswer):TpvScene3DPlanetVolumeAcceptance;
var Series:PpvScene3DPlanetVolumeSeries;
    SeriesIndex,AnsweredIndex,ReservationIndex:TpvSizeInt;
    Hash:TpvUInt64;
    Reservation:PpvScene3DPlanetVolumeReservation;
begin
 FillChar(aAnswer,SizeOf(TpvScene3DPlanetVolumeAnswer),#0);
 Hash:=HashBytes(aPayload);
 SeriesIndex:=FindSeriesIndex(aID.Player,aID.Series);
 if SeriesIndex>=0 then begin
  Series:=@fSeries[SeriesIndex];
 end else begin
  Series:=nil;
 end;
 // At or below the highest number answered without gap: never carried out again
 if assigned(Series) and (aID.Number<=Series^.Highest) then begin
  AnsweredIndex:=FindAnsweredIndex(Series,aID.Number);
  if AnsweredIndex>=0 then begin
   if Series^.Answered[AnsweredIndex].ContentHash=Hash then begin
    aAnswer:=Series^.Answered[AnsweredIndex].Answer;
    result:=TpvScene3DPlanetVolumeAcceptance.Answered;
   end else begin
    aAnswer.State:=TpvScene3DPlanetVolumeAnswerState.Rejected;
    aAnswer.Refusal:=TpvScene3DPlanetVolumeRefusal.Conflict;
    aAnswer.Highest:=Series^.Highest;
    result:=TpvScene3DPlanetVolumeAcceptance.Refused;
   end;
  end else begin
   aAnswer.State:=TpvScene3DPlanetVolumeAnswerState.Rejected;
   aAnswer.Refusal:=TpvScene3DPlanetVolumeRefusal.TooOld;
   aAnswer.Highest:=Series^.Highest;
   result:=TpvScene3DPlanetVolumeAcceptance.Refused;
  end;
  exit;
 end;
 // Above it: within the window (the distance compared, which cannot wrap)
 if aID.Number=0 then begin
  aAnswer.State:=TpvScene3DPlanetVolumeAnswerState.Rejected;
  aAnswer.Refusal:=TpvScene3DPlanetVolumeRefusal.Invalid;
  result:=TpvScene3DPlanetVolumeAcceptance.Refused;
  exit;
 end;
 if assigned(Series) then begin
  if (aID.Number-Series^.Highest)>TpvUInt64(QueueDepth) then begin
   aAnswer.State:=TpvScene3DPlanetVolumeAnswerState.Rejected;
   aAnswer.Refusal:=TpvScene3DPlanetVolumeRefusal.TooFarAhead;
   aAnswer.Highest:=Series^.Highest;
   result:=TpvScene3DPlanetVolumeAcceptance.Refused;
   exit;
  end;
  // Answered above the highest one without gap
  AnsweredIndex:=FindAnsweredIndex(Series,aID.Number);
  if AnsweredIndex>=0 then begin
   if Series^.Answered[AnsweredIndex].ContentHash=Hash then begin
    aAnswer:=Series^.Answered[AnsweredIndex].Answer;
    result:=TpvScene3DPlanetVolumeAcceptance.Answered;
   end else begin
    aAnswer.State:=TpvScene3DPlanetVolumeAnswerState.Rejected;
    aAnswer.Refusal:=TpvScene3DPlanetVolumeRefusal.Conflict;
    aAnswer.Highest:=Series^.Highest;
    result:=TpvScene3DPlanetVolumeAcceptance.Refused;
   end;
   exit;
  end;
 end else if aID.Number>TpvUInt64(QueueDepth) then begin
  aAnswer.State:=TpvScene3DPlanetVolumeAnswerState.Rejected;
  aAnswer.Refusal:=TpvScene3DPlanetVolumeRefusal.TooFarAhead;
  result:=TpvScene3DPlanetVolumeAcceptance.Refused;
  exit;
 end;
 // In work already: bound to it, or a conflict
 ReservationIndex:=FindReservationIndex(aID);
 if ReservationIndex>=0 then begin
  Reservation:=@fReservations[ReservationIndex];
  if Reservation^.ContentHash=Hash then begin
   if Reservation^.Answered then begin
    aAnswer:=Reservation^.Answer;
    result:=TpvScene3DPlanetVolumeAcceptance.Answered;
   end else begin
    result:=TpvScene3DPlanetVolumeAcceptance.Bound;
   end;
  end else begin
   aAnswer.State:=TpvScene3DPlanetVolumeAnswerState.Rejected;
   aAnswer.Refusal:=TpvScene3DPlanetVolumeRefusal.Conflict;
   result:=TpvScene3DPlanetVolumeAcceptance.Refused;
  end;
  exit;
 end;
 // Not accepted now: nothing kept
 if aQueueFull then begin
  aAnswer.State:=TpvScene3DPlanetVolumeAnswerState.Rejected;
  aAnswer.Refusal:=TpvScene3DPlanetVolumeRefusal.Busy;
  result:=TpvScene3DPlanetVolumeAcceptance.Busy;
  exit;
 end;
 // Accepted: a reservation at the end, with the whole payload
 if length(fReservations)<=fCountReservations then begin
  SetLength(fReservations,(fCountReservations*2)+16);
 end;
 GetSeries(aID.Player,aID.Series);
 Reservation:=@fReservations[fCountReservations];
 Reservation^.AcceptNumber:=fNextAcceptNumber;
 Reservation^.ID:=aID;
 Reservation^.Kind:=aKind;
 Reservation^.Gesture:=aGesture;
 Reservation^.ContentHash:=Hash;
 Reservation^.Payload:=Copy(aPayload,0,length(aPayload));
 Reservation^.Answered:=false;
 FillChar(Reservation^.Answer,SizeOf(TpvScene3DPlanetVolumeAnswer),#0);
 inc(fCountReservations);
 inc(fNextAcceptNumber);
 result:=TpvScene3DPlanetVolumeAcceptance.Accepted;
end;

// A number given up before it was accepted: final without effect, unless it is in work (the work wins) or answered
function TpvScene3DPlanetVolumeHistory.DiscardRequest(const aID:TpvScene3DPlanetVolumeRequestID):Boolean;
var Series:PpvScene3DPlanetVolumeSeries;
    Answer:TpvScene3DPlanetVolumeAnswer;
    SeriesIndex:TpvSizeInt;
begin
 result:=false;
 if FindReservationIndex(aID)>=0 then begin
  exit;
 end;
 SeriesIndex:=FindSeriesIndex(aID.Player,aID.Series);
 if SeriesIndex>=0 then begin
  Series:=@fSeries[SeriesIndex];
  if (aID.Number<=Series^.Highest) or (FindAnsweredIndex(Series,aID.Number)>=0) then begin
   exit;
  end;
  if (aID.Number-Series^.Highest)>TpvUInt64(QueueDepth) then begin
   exit;
  end;
 end else if (aID.Number=0) or (aID.Number>TpvUInt64(QueueDepth)) then begin
  exit;
 end;
 FillChar(Answer,SizeOf(TpvScene3DPlanetVolumeAnswer),#0);
 Answer.State:=TpvScene3DPlanetVolumeAnswerState.Rejected;
 Answer.Refusal:=TpvScene3DPlanetVolumeRefusal.Discarded;
 Answer.AnswerNumber:=TakeAnswerNumber;
 NoteAnswered(aID,0,Answer);
 result:=true;
end;

// A reservation answered: the answer kept at its place, the number noted answered in its series, the answered front
// dropped
function TpvScene3DPlanetVolumeHistory.AnswerRequest(const aID:TpvScene3DPlanetVolumeRequestID;const aAnswer:TpvScene3DPlanetVolumeAnswer):Boolean;
var Index:TpvSizeInt;
    Reservation:PpvScene3DPlanetVolumeReservation;
begin
 Index:=FindReservationIndex(aID);
 if (Index<0) or fReservations[Index].Answered then begin
  result:=false;
  exit;
 end;
 Reservation:=@fReservations[Index];
 //Reservation^.Answered:=true;
 Reservation^.Answer:=aAnswer;
 //NoteAnswered(aID,Reservation^.ContentHash,aAnswer);
 NoteAnswered(aID,Reservation^.ContentHash,Reservation^.Answer);
 Reservation^.Answered:=true;
 DropAnsweredPrefix;
 result:=true;
end;

// Recovery walks the reservations in place. Its caller removes the terminal
// prefix only once, after all failed requests and continuations were marked.
procedure TpvScene3DPlanetVolumeHistory.PublishAnswer(const aIndex:TpvSizeInt;const aState:TpvScene3DPlanetVolumeAnswerState;
                                                     const aRefusal:TpvScene3DPlanetVolumeRefusal;const aRevision,aJournalID:TpvUInt64);
var Reservation:PpvScene3DPlanetVolumeReservation;
    Answer:TpvScene3DPlanetVolumeAnswer;
begin
 Reservation:=@fReservations[aIndex];
 if length(fCommittedAnswers)<=fCountCommittedAnswers then begin
  SetLength(fCommittedAnswers,(fCountCommittedAnswers*2)+16);
 end;
 FillChar(Answer,SizeOf(TpvScene3DPlanetVolumeAnswer),#0);
 Answer.State:=aState;
 Answer.Refusal:=aRefusal;
 Answer.Revision:=aRevision;
 Answer.JournalID:=aJournalID;
 Answer.AnswerNumber:=fAnswerNumber+1;
 NoteAnswered(Reservation^.ID,Reservation^.ContentHash,Answer);
 fAnswerNumber:=Answer.AnswerNumber;
 Reservation^.Answered:=true;
 Reservation^.Answer:=Answer;
 fCommittedAnswers[fCountCommittedAnswers].ID:=Reservation^.ID;
 fCommittedAnswers[fCountCommittedAnswers].Answer:=Answer;
 inc(fCountCommittedAnswers);
end;

function TpvScene3DPlanetVolumeHistory.FinishRequest(const aID:TpvScene3DPlanetVolumeRequestID;const aState:TpvScene3DPlanetVolumeAnswerState;
                                                    const aRefusal:TpvScene3DPlanetVolumeRefusal;const aRevision,aJournalID:TpvUInt64):Boolean;
var Index:TpvSizeInt;
begin
 Index:=FindReservationIndex(aID);
 result:=(Index>=0) and not fReservations[Index].Answered;
 if result then begin
  PublishAnswer(Index,aState,aRefusal,aRevision,aJournalID);
  DropAnsweredPrefix;
 end;
end;

function TpvScene3DPlanetVolumeHistory.CountOpenReservations:TpvSizeInt;
var Index:TpvSizeInt;
begin
 result:=0;
 for Index:=0 to fCountReservations-1 do begin
  if not fReservations[Index].Answered then begin
   inc(result);
  end;
 end;
end;

// The reservations still open after loading, in their order of acceptance; one whose payload cannot be read (or whose
// hash does not fit) is answered failed at its place, and a continuation of a gesture whose begin was refused or failed
// is refused (the gesture never began; a gesture whose begin is carried out decides that itself when it runs)
//function TpvScene3DPlanetVolumeHistory.TakeOpenReservations(out aRequests:TpvScene3DPlanetVolumeRequests):TpvSizeInt;
function TpvScene3DPlanetVolumeHistory.TakeOpenReservations(out aRequests:TpvScene3DPlanetVolumeRequests;
                                                            const aValidateStroke:TpvScene3DPlanetVolumeValidateStrokeEvent):TpvSizeInt;
//var Index,PartIndex,GestureIndex:TpvSizeInt;
var Index,GestureIndex:TpvSizeInt;
    Reservation:PpvScene3DPlanetVolumeReservation;
    Request:TpvScene3DPlanetVolumeRequest;
    //Answer:TpvScene3DPlanetVolumeAnswer;
    Valid,OfFailedGesture:Boolean;
    Recoverable:Boolean;
    FailedGestures:array of TpvScene3DPlanetVolumeGestureKey;
    CountFailedGestures:TpvSizeInt;
begin
 aRequests:=nil;
 SetLength(aRequests,fCountReservations);
 result:=0;
 FailedGestures:=nil;
 SetLength(FailedGestures,fCountReservations);
 CountFailedGestures:=0;
 Index:=0;
 while Index<fCountReservations do begin
  Reservation:=@fReservations[Index];
  if Reservation^.Answered then begin
   inc(Index);
   continue;
  end;
  {Valid:=(length(Reservation^.Payload)>0) and (HashBytes(Reservation^.Payload)=Reservation^.ContentHash) and
         DecodeRequest(Reservation^.Payload,Request) and SameRequestID(Request.ID,Reservation^.ID) and
         (Request.Kind=Reservation^.Kind) and ValidRequest(Request);}
  Recoverable:=(length(Reservation^.Payload)>0) and (HashBytes(Reservation^.Payload)=Reservation^.ContentHash) and
               DecodeRequestParts(Reservation^.Payload,Request) and SameRequestID(Request.ID,Reservation^.ID) and
               (Request.Kind=Reservation^.Kind) and ValidRequestShape(Request);
  Valid:=Recoverable and ValidRequestStrokes(Request,aValidateStroke);
  {if Valid then begin
   for PartIndex:=0 to length(Request.Parts)-1 do begin
    if (Request.Kind<>TpvScene3DPlanetVolumeRequestKind.Transaction) and (Request.Parts[PartIndex].Kind<>Request.Kind) then begin
     Valid:=false;
    end;
   end;
   if (Request.Kind=TpvScene3DPlanetVolumeRequestKind.Transaction) and (length(Request.Parts)=0) then begin
    Valid:=false;
   end;
  end;}
  if not Valid then begin
   // Its gesture (kept apart from the payload) never began
   if not NoGesture(Reservation^.Gesture) then begin
    FailedGestures[CountFailedGestures]:=Reservation^.Gesture;
    inc(CountFailedGestures);
   end;
   {FillChar(Answer,SizeOf(TpvScene3DPlanetVolumeAnswer),#0);
   Answer.State:=TpvScene3DPlanetVolumeAnswerState.Failed;
   Answer.Refusal:=TpvScene3DPlanetVolumeRefusal.NotRecoverable;
   Answer.AnswerNumber:=TakeAnswerNumber;
   Reservation^.Answered:=true;
   Reservation^.Answer:=Answer;
   NoteAnswered(Reservation^.ID,Reservation^.ContentHash,Answer);}
   if Recoverable then begin
    PublishAnswer(Index,TpvScene3DPlanetVolumeAnswerState.Rejected,TpvScene3DPlanetVolumeRefusal.Invalid,0,0);
   end else begin
    PublishAnswer(Index,TpvScene3DPlanetVolumeAnswerState.Failed,TpvScene3DPlanetVolumeRefusal.NotRecoverable,0,0);
   end;
   inc(Index);
   continue;
  end;
  // A continuation of a gesture whose begin could not be recovered: refused, never carried out
  OfFailedGesture:=false;
  for GestureIndex:=0 to CountFailedGestures-1 do begin
   if SameGesture(Reservation^.Gesture,FailedGestures[GestureIndex]) then begin
    OfFailedGesture:=true;
   end;
  end;
  if OfFailedGesture then begin
   {FillChar(Answer,SizeOf(TpvScene3DPlanetVolumeAnswer),#0);
   Answer.State:=TpvScene3DPlanetVolumeAnswerState.Rejected;
   Answer.Refusal:=TpvScene3DPlanetVolumeRefusal.GestureEnded;
   Answer.AnswerNumber:=TakeAnswerNumber;
   Reservation^.Answered:=true;
   Reservation^.Answer:=Answer;
   NoteAnswered(Reservation^.ID,Reservation^.ContentHash,Answer);}
   PublishAnswer(Index,TpvScene3DPlanetVolumeAnswerState.Rejected,TpvScene3DPlanetVolumeRefusal.GestureEnded,0,0);
   inc(Index);
   continue;
  end;
  aRequests[result]:=Request;
  inc(result);
  inc(Index);
 end;
 SetLength(aRequests,result);
 DropAnsweredPrefix;
end;

// Whether nothing beyond the first format is held: no events, no journal records but legacy ones still active, no
// requests, all counters at their start
function TpvScene3DPlanetVolumeHistory.IsInitial:Boolean;
var Index:TpvSizeInt;
begin
 result:=(fCountEvents=0) and (fCountSeries=0) and (fCountReservations=0) and (fRevision=0) and (fAnswerNumber=0) and
         (fNextJournalID=1) and (fClosedJournalIDsBelow=0) and (fNextOperationID=1) and (fNextAcceptNumber=1) and (fFoldPoint=0) and
         (fFoldStatusRevision=0) and (fEpoch=0);
 if result then begin
  for Index:=0 to fCountJournals-1 do begin
   if not (fJournals[Index].Legacy and (fJournals[Index].Status=TpvScene3DPlanetVolumeJournalStatus.Active)) then begin
    result:=false;
    exit;
   end;
  end;
 end;
end;

procedure WriteChunkHead(const aStream:TStream;const aSignature:TVolumeHistoryChunkSignature;const aSize:TpvUInt64);
begin
 aStream.WriteBuffer(aSignature,SizeOf(TVolumeHistoryChunkSignature));
 aStream.WriteBuffer(aSize,SizeOf(TpvUInt64));
end;

// Writes the history: the signature, then chunks (signature and size each): the head, the events with their pages and
// samples, their input maps and bases, the journal records, the series with their answers, the reservations, and an end chunk
procedure TpvScene3DPlanetVolumeHistory.SaveToStream(const aStream:TStream);
var Head:TVolumeHistoryHead;
    Chunk:TMemoryStream;
    Index,AnsweredIndex:TpvSizeInt;
    SavedEvent:TVolumeHistorySavedEvent;
    SavedJournal:TVolumeHistorySavedJournal;
    SavedAnswer:TVolumeHistorySavedAnswer;
    Event:PpvScene3DPlanetVolumeEvent;
    Series:PpvScene3DPlanetVolumeSeries;
    Reservation:PpvScene3DPlanetVolumeReservation;
    Value64:TpvUInt64;
    Value32:TpvUInt32;
    Value8:TpvUInt8;

 procedure FlushChunk(const aSignature:TVolumeHistoryChunkSignature);
 begin
  WriteChunkHead(aStream,aSignature,Chunk.Size);
  if Chunk.Size>0 then begin
   aStream.WriteBuffer(Chunk.Memory^,Chunk.Size);
  end;
  Chunk.Clear;
 end;

 procedure WriteBases(const aBases:TpvScene3DPlanetVolumeData.TColumnBases);
 var Count:TpvUInt32;
     Index:TpvSizeInt;
 begin
  Count:=length(aBases);
  Chunk.WriteBuffer(Count,SizeOf(TpvUInt32));
  for Index:=0 to length(aBases)-1 do begin
   Chunk.WriteBuffer(aBases[Index],SizeOf(TpvScene3DPlanetVolumeData.TColumnBasis));
  end;
 end;

begin
 if fCommitOpen then begin
  raise EpvScene3DPlanetVolumeHistory.Create('Planet volume history: saved while a commit is open');
 end;
 aStream.WriteBuffer(HistorySignature,SizeOf(TVolumeHistoryChunkSignature));
 Chunk:=TMemoryStream.Create;
 try

  // The head
  FillChar(Head,SizeOf(TVolumeHistoryHead),#0);
  Head.Version:=StreamVersion;
  Head.QueueDepth:=QueueDepth;
  Head.Epoch:=fEpoch;
  Head.Revision:=fRevision;
  Head.AnswerNumber:=fAnswerNumber;
  Head.NextJournalID:=fNextJournalID;
  Head.NextOperationID:=fNextOperationID;
  Head.NextAcceptNumber:=fNextAcceptNumber;
  Head.FoldPoint:=fFoldPoint;
  Head.FoldStatusRevision:=fFoldStatusRevision;
  Head.ClosedJournalIDsBelow:=fClosedJournalIDsBelow;
  Chunk.WriteBuffer(Head,SizeOf(TVolumeHistoryHead));
  FlushChunk(ChunkHead);

  // The events
  Value64:=fCountEvents;
  Chunk.WriteBuffer(Value64,SizeOf(TpvUInt64));
  for Index:=0 to fCountEvents-1 do begin
   Event:=@fEvents[Index];
   FillChar(SavedEvent,SizeOf(TVolumeHistorySavedEvent),#0);
   SavedEvent.OperationID:=Event^.OperationID;
   SavedEvent.Revision:=Event^.Revision;
   SavedEvent.Part:=Event^.Part;
   SavedEvent.Kind:=TpvUInt8(Ord(Event^.Kind));
   SavedEvent.Legacy:=TpvUInt8(Ord(Event^.Legacy));
   SavedEvent.RequestPlayer:=Event^.Request.Player;
   SavedEvent.RequestSeries:=Event^.Request.Series;
   SavedEvent.RequestNumber:=Event^.Request.Number;
   SavedEvent.GesturePlayer:=Event^.Gesture.Player;
   SavedEvent.GestureSerial:=Event^.Gesture.Serial;
   SavedEvent.JournalID:=Event^.JournalID;
   SavedEvent.Stroke:=Event^.Stroke;
   SavedEvent.CountPages:=Event^.CountPages;
   SavedEvent.CountChanges:=Event^.CountChanges;
   Chunk.WriteBuffer(SavedEvent,SizeOf(TVolumeHistorySavedEvent));
   if Event^.CountPages>0 then begin
    Chunk.WriteBuffer(Event^.Pages[0],Event^.CountPages*SizeOf(TpvUInt32));
   end;
   if Event^.CountChanges>0 then begin
    Chunk.WriteBuffer(Event^.Changes[0],Event^.CountChanges*SizeOf(TpvScene3DPlanetVolumeSampleChange));
   end;
  end;
  FlushChunk(ChunkEvents);

  // The input map is independent of the basis a stroke encountered. During replay the stroke may become
  // the first writer of a column. Tie each set to its event even where no sample changed originally.
  Value64:=fCountEvents;
  Chunk.WriteBuffer(Value64,SizeOf(TpvUInt64));
  for Index:=0 to fCountEvents-1 do begin
   Event:=@fEvents[Index];
   Chunk.WriteBuffer(Event^.OperationID,SizeOf(TpvUInt64));
   WriteBases(Event^.Inputs);
   WriteBases(Event^.BeforeBases);
   WriteBases(Event^.BeforeExceptions);
  end;
  FlushChunk(ChunkColumns);

  // The journal records
  Value64:=fCountJournals;
  Chunk.WriteBuffer(Value64,SizeOf(TpvUInt64));
  for Index:=0 to fCountJournals-1 do begin
   FillChar(SavedJournal,SizeOf(TVolumeHistorySavedJournal),#0);
   SavedJournal.ID:=fJournals[Index].ID;
   SavedJournal.Legacy:=TpvUInt8(Ord(fJournals[Index].Legacy));
   SavedJournal.Status:=TpvUInt8(Ord(fJournals[Index].Status));
   SavedJournal.StatusRevision:=fJournals[Index].StatusRevision;
   SavedJournal.FoldedAt:=fJournals[Index].FoldedAt;
   Chunk.WriteBuffer(SavedJournal,SizeOf(TVolumeHistorySavedJournal));
  end;
  FlushChunk(ChunkJournals);

  // The series with the answers they keep
  Value64:=fCountSeries;
  Chunk.WriteBuffer(Value64,SizeOf(TpvUInt64));
  for Index:=0 to fCountSeries-1 do begin
   Series:=@fSeries[Index];
   Chunk.WriteBuffer(Series^.Player,SizeOf(TpvUInt64));
   Chunk.WriteBuffer(Series^.Series,SizeOf(TpvUInt64));
   Chunk.WriteBuffer(Series^.Highest,SizeOf(TpvUInt64));
   Value64:=Series^.CountAnswered;
   Chunk.WriteBuffer(Value64,SizeOf(TpvUInt64));
   for AnsweredIndex:=0 to Series^.CountAnswered-1 do begin
    Chunk.WriteBuffer(Series^.Answered[AnsweredIndex].Number,SizeOf(TpvUInt64));
    Chunk.WriteBuffer(Series^.Answered[AnsweredIndex].ContentHash,SizeOf(TpvUInt64));
    AnswerToSaved(Series^.Answered[AnsweredIndex].Answer,SavedAnswer);
    Chunk.WriteBuffer(SavedAnswer,SizeOf(TVolumeHistorySavedAnswer));
   end;
  end;
  FlushChunk(ChunkWatermarks);

  // The reservations in their order of acceptance
  Value64:=fCountReservations;
  Chunk.WriteBuffer(Value64,SizeOf(TpvUInt64));
  for Index:=0 to fCountReservations-1 do begin
   Reservation:=@fReservations[Index];
   Chunk.WriteBuffer(Reservation^.AcceptNumber,SizeOf(TpvUInt64));
   Chunk.WriteBuffer(Reservation^.ID.Player,SizeOf(TpvUInt64));
   Chunk.WriteBuffer(Reservation^.ID.Series,SizeOf(TpvUInt64));
   Chunk.WriteBuffer(Reservation^.ID.Number,SizeOf(TpvUInt64));
   Value8:=TpvUInt8(Ord(Reservation^.Kind));
   Chunk.WriteBuffer(Value8,SizeOf(TpvUInt8));
   Value8:=TpvUInt8(Ord(Reservation^.Answered));
   Chunk.WriteBuffer(Value8,SizeOf(TpvUInt8));
   Chunk.WriteBuffer(Reservation^.Gesture.Player,SizeOf(TpvUInt64));
   Chunk.WriteBuffer(Reservation^.Gesture.Serial,SizeOf(TpvUInt64));
   Chunk.WriteBuffer(Reservation^.ContentHash,SizeOf(TpvUInt64));
   AnswerToSaved(Reservation^.Answer,SavedAnswer);
   Chunk.WriteBuffer(SavedAnswer,SizeOf(TVolumeHistorySavedAnswer));
   Value32:=length(Reservation^.Payload);
   Chunk.WriteBuffer(Value32,SizeOf(TpvUInt32));
   if Value32>0 then begin
    Chunk.WriteBuffer(Reservation^.Payload[0],Value32);
   end;
  end;
  FlushChunk(ChunkReservations);

  FlushChunk(ChunkEnd);

 finally
  FreeAndNil(Chunk);
 end;
end;

procedure TpvScene3DPlanetVolumeHistory.LoadBehindVolume(const aStream:TStream;const aExpected:Boolean);
var Signature:array[0..3] of AnsiChar;
    Position:TpvInt64;
begin
 if not aExpected then begin
  exit;
 end;
 if (aStream.Size-aStream.Position)<SizeOf(Signature) then begin
  raise EpvScene3DPlanetVolumeHistory.Create('Planet volume history missing behind a volume that has one');
 end;
 Position:=aStream.Position;
 aStream.ReadBuffer(Signature,SizeOf(Signature));
 aStream.Seek(Position,soBeginning);
 if not ((Signature[0]='V') and (Signature[1]='H') and (Signature[2]='S') and (Signature[3]='T')) then begin
  raise EpvScene3DPlanetVolumeHistory.Create('Planet volume history broken behind a volume that has one');
 end;
 //LoadFromStream(aStream);
 LoadChecked(aStream,true);
end;

procedure TpvScene3DPlanetVolumeHistory.LoadFromStream(const aStream:TStream);
begin
 LoadChecked(aStream,false);
end;

// Check every chunk and the references between them before replacing a live
// history. The arrays belong to the loaded history and transfer by reference.
procedure TpvScene3DPlanetVolumeHistory.LoadChecked(const aStream:TStream;const aBounded:Boolean);
var Loaded:TpvScene3DPlanetVolumeHistory;
begin
 Loaded:=TpvScene3DPlanetVolumeHistory.Create;
 try
  Loaded.ReadHistory(aStream);
  if aBounded and (aStream.Position<>aStream.Size) then begin
   raise EpvScene3DPlanetVolumeHistory.Create('Planet volume history cannot be read: data after the end');
  end;
  TakeLoaded(Loaded);
 finally
  FreeAndNil(Loaded);
 end;
end;

procedure TpvScene3DPlanetVolumeHistory.TakeLoaded(const aLoaded:TpvScene3DPlanetVolumeHistory);
begin
 if aLoaded=self then begin
  exit;
 end;
 if not assigned(aLoaded) or aLoaded.fCommitOpen then begin
  raise EpvScene3DPlanetVolumeHistory.Create('Planet volume history: no complete history to take');
 end;
 Clear;
 fEpoch:=aLoaded.fEpoch;
 fRevision:=aLoaded.fRevision;
 fAnswerNumber:=aLoaded.fAnswerNumber;
 fNextJournalID:=aLoaded.fNextJournalID;
 fClosedJournalIDsBelow:=aLoaded.fClosedJournalIDsBelow;
 fNextOperationID:=aLoaded.fNextOperationID;
 fNextAcceptNumber:=aLoaded.fNextAcceptNumber;
 fFoldPoint:=aLoaded.fFoldPoint;
 fFoldStatusRevision:=aLoaded.fFoldStatusRevision;
 fEvents:=aLoaded.fEvents;
 fCountEvents:=aLoaded.fCountEvents;
 fJournals:=aLoaded.fJournals;
 fCountJournals:=aLoaded.fCountJournals;
 fSeries:=aLoaded.fSeries;
 fCountSeries:=aLoaded.fCountSeries;
 fReservations:=aLoaded.fReservations;
 fCountReservations:=aLoaded.fCountReservations;
 fCommittedAnswers:=aLoaded.fCommittedAnswers;
 fCountCommittedAnswers:=aLoaded.fCountCommittedAnswers;
 // Clear only releases the source references to the transferred arrays.
 aLoaded.Clear;
end;

// Reads a history written by SaveToStream, strictly: every count checked against what is left, the order of the events,
// the journals, the series and the reservations checked as they have to hold, and each open reservation against the
// series it belongs to
//procedure TpvScene3DPlanetVolumeHistory.LoadFromStream(const aStream:TStream);
procedure TpvScene3DPlanetVolumeHistory.ReadHistory(const aStream:TStream);
const ReservationSize=(7*SizeOf(TpvUInt64))+(2*SizeOf(TpvUInt8))+SizeOf(TVolumeHistorySavedAnswer)+SizeOf(TpvUInt32);
var Signature:TVolumeHistoryChunkSignature;
    Size,Value64,Count,AnsweredCount:TpvUInt64;
    Head:TVolumeHistoryHead;
    SavedEvent:TVolumeHistorySavedEvent;
    SavedJournal:TVolumeHistorySavedJournal;
    SavedAnswer:TVolumeHistorySavedAnswer;
    Chunk:TMemoryStream;
    Index,AnsweredIndex,EventIndex:TpvSizeInt;
    Event:PpvScene3DPlanetVolumeEvent;
    Series:PpvScene3DPlanetVolumeSeries;
    Reservation:PpvScene3DPlanetVolumeReservation;
    Record_:PpvScene3DPlanetVolumeJournalRecord;
    Value32:TpvUInt32;
    Value8:TpvUInt8;
    HaveHead,HaveEvents,HaveColumns,HaveEnd,TargetHasLater:Boolean;
    HaveJournals,HaveWatermarks,HaveReservations:Boolean;

 procedure Fail(const aMessage:string);
 begin
  raise EpvScene3DPlanetVolumeHistory.Create('Planet volume history cannot be read: '+aMessage);
 end;

 procedure Need(const aBytes:TpvUInt64);
 begin
  if TpvUInt64(Chunk.Size-Chunk.Position)<aBytes then begin
   Fail('chunk too short');
  end;
 end;

 procedure CheckSeries(const aSeries:PpvScene3DPlanetVolumeSeries);
 var Index,Window:TpvSizeInt;
     Number:TpvUInt64;
     Answer:TpvScene3DPlanetVolumeAnswer;
 begin
  // The retained prefix is exactly the last window ending at Highest.
  // A number directly above it would already have advanced the watermark.
  if aSeries^.Highest<TpvUInt64(QueueDepth) then begin
   Window:=TpvSizeInt(aSeries^.Highest);
  end else begin
   Window:=QueueDepth;
  end;
  if aSeries^.CountAnswered<Window then begin
   Fail('incomplete answer window');
  end;
  for Index:=0 to aSeries^.CountAnswered-1 do begin
   Number:=aSeries^.Answered[Index].Number;
   Answer:=aSeries^.Answered[Index].Answer;
   if (Answer.AnswerNumber=0) or (Answer.Highest>aSeries^.Highest) then begin
    Fail('inconsistent answer watermark');
   end;
   if Index<Window then begin
    if Number<>(aSeries^.Highest-TpvUInt64(Window-Index-1)) then begin
     Fail('gap in answer window');
    end;
   end else if (Number<=aSeries^.Highest) or ((Number-aSeries^.Highest)<=1) or
               ((Number-aSeries^.Highest)>TpvUInt64(QueueDepth)) then begin
    Fail('answer outside the window');
   end;
  end;
 end;

 procedure CheckReservation(const aIndex:TpvSizeInt;const aSeries:PpvScene3DPlanetVolumeSeries);
 var AnswerIndex:TpvSizeInt;
     Entry:PpvScene3DPlanetVolumeReservation;
     First,Second:TVolumeHistorySavedAnswer;
 begin
  Entry:=@fReservations[aIndex];
  AnswerIndex:=FindAnsweredIndex(aSeries,Entry^.ID.Number);
  if Entry^.Answered then begin
   if (Entry^.Answer.AnswerNumber=0) or (Entry^.Answer.AnswerNumber>fAnswerNumber) then begin
    Fail('number of a reservation answer');
   end;
   // A terminal reservation can survive longer than the answer window when
   // an earlier reservation is still waiting. Compare both copies while kept.
   if AnswerIndex>=0 then begin
    AnswerToSaved(Entry^.Answer,First);
    AnswerToSaved(aSeries^.Answered[AnswerIndex].Answer,Second);
    if (Entry^.ContentHash<>aSeries^.Answered[AnswerIndex].ContentHash) or
       not CompareMem(@First,@Second,SizeOf(TVolumeHistorySavedAnswer)) then begin
     Fail('conflicting reservation answer');
    end;
   end else if Entry^.ID.Number>aSeries^.Highest then begin
    Fail('an answered reservation not in its series');
   end;
  end else begin
   if (Entry^.ID.Number<=aSeries^.Highest) or (AnswerIndex>=0) then begin
    Fail('a reservation answered in its series');
   end;
   if FindReservationIndex(Entry^.ID)<>aIndex then begin
    Fail('duplicate open reservation');
   end;
   if ((Entry^.ID.Number-aSeries^.Highest)>TpvUInt64(QueueDepth)) or
      (Entry^.Answer.AnswerNumber<>0) then begin
    Fail('invalid open reservation');
   end;
  end;
 end;

 procedure ReadBases(out aBases:TpvScene3DPlanetVolumeData.TColumnBases;const aWithLayer:Boolean);
 var Count:TpvUInt32;
     Index:TpvSizeInt;
     Keys:TpvScene3DPlanetVolumePageKeys;
 begin
  Need(SizeOf(TpvUInt32));
  Chunk.ReadBuffer(Count,SizeOf(TpvUInt32));
  Need(TpvUInt64(Count)*SizeOf(TpvScene3DPlanetVolumeData.TColumnBasis));
  if Count>(High(TpvSizeInt) div SizeOf(TpvScene3DPlanetVolumeData.TColumnBasis)) then begin
   Fail('too many column blocks');
  end;
  SetLength(aBases,Count);
  SetLength(Keys,Count);
  for Index:=0 to TpvSizeInt(Count)-1 do begin
   Chunk.ReadBuffer(aBases[Index],SizeOf(TpvScene3DPlanetVolumeData.TColumnBasis));
   Keys[Index]:=aBases[Index].Key;
   if (not aWithLayer) and ((Keys[Index] shr TpvScene3DPlanetVolumeData.KeyShiftZ)<>0) then begin
    Fail('layer in a column block key');
   end;
  end;
  if SortUniquePageKeys(Keys,Count)<>TpvSizeInt(Count) then begin
   Fail('duplicate column block');
  end;
 end;

begin
 Clear;
 aStream.ReadBuffer(Signature,SizeOf(TVolumeHistoryChunkSignature));
 if Signature<>HistorySignature then begin
  Fail('signature');
 end;
 HaveHead:=false;
 HaveEvents:=false;
 HaveColumns:=false;
 HaveJournals:=false;
 HaveWatermarks:=false;
 HaveReservations:=false;
 HaveEnd:=false;
 Chunk:=TMemoryStream.Create;
 try
  while not HaveEnd do begin
   if (aStream.Size-aStream.Position)<(SizeOf(TVolumeHistoryChunkSignature)+SizeOf(TpvUInt64)) then begin
    Fail('missing chunk header or end');
   end;
   aStream.ReadBuffer(Signature,SizeOf(TVolumeHistoryChunkSignature));
   aStream.ReadBuffer(Size,SizeOf(TpvUInt64));
   if Size>TpvUInt64(aStream.Size-aStream.Position) then begin
    Fail('chunk beyond the end');
   end;
   // Unknown extensions are independent chunks, never part of a known one.
   if HaveHead and (Signature<>ChunkHead) and (Signature<>ChunkEvents) and (Signature<>ChunkColumns) and
      (Signature<>ChunkJournals) and (Signature<>ChunkWatermarks) and (Signature<>ChunkReservations) and
      (Signature<>ChunkEnd) then begin
    aStream.Seek(TpvInt64(Size),soCurrent);
    continue;
   end;
   if Size>TpvUInt64(High(TpvSizeInt)) then begin
    Fail('chunk too large');
   end;
   Chunk.Clear;
   if Size>0 then begin
    Chunk.CopyFrom(aStream,Size);
   end;
   Chunk.Seek(0,soBeginning);
   if Signature=ChunkHead then begin
    if HaveHead then begin
     Fail('duplicate head');
    end;
    // The earliest histories lack the lower bound for closed journal ids.
    //Need(SizeOf(TVolumeHistoryHead));
    //Chunk.ReadBuffer(Head,SizeOf(TVolumeHistoryHead));
    if Size=(SizeOf(TVolumeHistoryHead)-SizeOf(TpvUInt64)) then begin
     Chunk.ReadBuffer(Head,SizeOf(TVolumeHistoryHead)-SizeOf(TpvUInt64));
     Head.ClosedJournalIDsBelow:=0;
     if Head.Version<>1 then begin
      Fail('incomplete head');
     end;
    end else begin
     Need(SizeOf(TVolumeHistoryHead));
     Chunk.ReadBuffer(Head,SizeOf(TVolumeHistoryHead));
    end;
    if (Head.Version=0) or (Head.Version>StreamVersion) then begin
     Fail('version');
    end;
    if Head.QueueDepth<>QueueDepth then begin
     Fail('queue depth of another protocol');
    end;
    fEpoch:=Head.Epoch;
    fRevision:=Head.Revision;
    fAnswerNumber:=Head.AnswerNumber;
    fNextJournalID:=Head.NextJournalID;
    fNextOperationID:=Head.NextOperationID;
    fNextAcceptNumber:=Head.NextAcceptNumber;
    fFoldPoint:=Head.FoldPoint;
    fFoldStatusRevision:=Head.FoldStatusRevision;
    fClosedJournalIDsBelow:=Head.ClosedJournalIDsBelow;
    if (fNextJournalID=0) or (fNextOperationID=0) or (fNextAcceptNumber=0) or (fFoldPoint>fFoldStatusRevision) or
       (fClosedJournalIDsBelow>fNextJournalID) or
       (fFoldStatusRevision>fRevision) then begin
     Fail('counters');
    end;
    HaveHead:=true;
   end else if not HaveHead then begin
    Fail('no head first');
   end else if Signature=ChunkEvents then begin
    if HaveEvents then begin
     Fail('duplicate events');
    end;
    HaveEvents:=true;
    Need(SizeOf(TpvUInt64));
    Chunk.ReadBuffer(Count,SizeOf(TpvUInt64));
    if Count>(TpvUInt64(Chunk.Size) div SizeOf(TVolumeHistorySavedEvent)) then begin
     Fail('count of events');
    end;
    SetLength(fEvents,Count);
    fCountEvents:=0;
    for Index:=0 to TpvSizeInt(Count)-1 do begin
     Need(SizeOf(TVolumeHistorySavedEvent));
     Chunk.ReadBuffer(SavedEvent,SizeOf(TVolumeHistorySavedEvent));
     //if SavedEvent.Kind>TpvUInt8(Ord(High(TpvScene3DPlanetVolumeEventKind))) then begin
     if (SavedEvent.Kind>TpvUInt8(Ord(High(TpvScene3DPlanetVolumeEventKind)))) or (SavedEvent.Legacy>1) then begin
      Fail('kind of an event');
     end;
     Need((TpvUInt64(SavedEvent.CountPages)*SizeOf(TpvUInt32))+(TpvUInt64(SavedEvent.CountChanges)*SizeOf(TpvScene3DPlanetVolumeSampleChange)));
     Event:=@fEvents[Index];
     Event^.OperationID:=SavedEvent.OperationID;
     Event^.Revision:=SavedEvent.Revision;
     Event^.Part:=SavedEvent.Part;
     Event^.Kind:=TpvScene3DPlanetVolumeEventKind(SavedEvent.Kind);
     Event^.Legacy:=SavedEvent.Legacy<>0;
     Event^.Request.Player:=SavedEvent.RequestPlayer;
     Event^.Request.Series:=SavedEvent.RequestSeries;
     Event^.Request.Number:=SavedEvent.RequestNumber;
     Event^.Gesture.Player:=SavedEvent.GesturePlayer;
     Event^.Gesture.Serial:=SavedEvent.GestureSerial;
     Event^.JournalID:=SavedEvent.JournalID;
     Event^.Stroke:=SavedEvent.Stroke;
     if (Event^.Kind=TpvScene3DPlanetVolumeEventKind.Stroke) and
        not TpvScene3DPlanetVolumeStrokes.ValidCanonical(Event^.Stroke) then begin
      Fail('invalid stroke in an event');
     end;
     Event^.Pages:=nil;
     SetLength(Event^.Pages,SavedEvent.CountPages);
     Event^.CountPages:=SavedEvent.CountPages;
     if SavedEvent.CountPages>0 then begin
      Chunk.ReadBuffer(Event^.Pages[0],SavedEvent.CountPages*SizeOf(TpvUInt32));
     end;
     Event^.Changes:=nil;
     SetLength(Event^.Changes,SavedEvent.CountChanges);
     Event^.CountChanges:=SavedEvent.CountChanges;
     if SavedEvent.CountChanges>0 then begin
      Chunk.ReadBuffer(Event^.Changes[0],SavedEvent.CountChanges*SizeOf(TpvScene3DPlanetVolumeSampleChange));
     end;
     // In order: revisions not falling, parts rising within a revision, operation ids rising, all after the fold point
     // and at most the revision
     if (Event^.Revision<=fFoldPoint) or (Event^.Revision>fRevision) or (Event^.OperationID=0) or
        (Event^.OperationID>=fNextOperationID) then begin
      Fail('order of an event');
     end;
     if Index>0 then begin
      if (Event^.Revision<fEvents[Index-1].Revision) or (Event^.OperationID<=fEvents[Index-1].OperationID) or
         ((Event^.Revision=fEvents[Index-1].Revision) and (Event^.Part<=fEvents[Index-1].Part)) then begin
       Fail('order of the events');
      end;
     end;
     inc(fCountEvents);
    end;
   end else if Signature=ChunkColumns then begin
    if (Head.Version<2) or (not HaveEvents) or HaveColumns then begin
     Fail('unexpected event columns');
    end;
    HaveColumns:=true;
    Need(SizeOf(TpvUInt64));
    Chunk.ReadBuffer(Count,SizeOf(TpvUInt64));
    if Count<>TpvUInt64(fCountEvents) then begin
     Fail('count of events with columns');
    end;
    for Index:=0 to fCountEvents-1 do begin
     Event:=@fEvents[Index];
     Need(SizeOf(TpvUInt64));
     Chunk.ReadBuffer(Value64,SizeOf(TpvUInt64));
     if Event^.OperationID<>Value64 then begin
      Fail('columns of another event');
     end;
     ReadBases(Event^.Inputs,false);
     ReadBases(Event^.BeforeBases,false);
     ReadBases(Event^.BeforeExceptions,true);
     if (Event^.Kind<>TpvScene3DPlanetVolumeEventKind.Stroke) and
        ((length(Event^.Inputs)>0) or (length(Event^.BeforeBases)>0) or (length(Event^.BeforeExceptions)>0)) then begin
      Fail('columns of a control event');
     end;
    end;
    if Chunk.Position<>Chunk.Size then begin
     Fail('extra event columns');
    end;
   end else if Signature=ChunkJournals then begin
    if HaveJournals then begin
     Fail('duplicate journals');
    end;
    HaveJournals:=true;
    Need(SizeOf(TpvUInt64));
    Chunk.ReadBuffer(Count,SizeOf(TpvUInt64));
    if Count>(TpvUInt64(Chunk.Size) div SizeOf(TVolumeHistorySavedJournal)) then begin
     Fail('count of journals');
    end;
    SetLength(fJournals,Count);
    fCountJournals:=0;
    for Index:=0 to TpvSizeInt(Count)-1 do begin
     Need(SizeOf(TVolumeHistorySavedJournal));
     Chunk.ReadBuffer(SavedJournal,SizeOf(TVolumeHistorySavedJournal));
     //if SavedJournal.Status>TpvUInt8(Ord(High(TpvScene3DPlanetVolumeJournalStatus))) then begin
     if (SavedJournal.Status>TpvUInt8(Ord(High(TpvScene3DPlanetVolumeJournalStatus)))) or (SavedJournal.Legacy>1) then begin
      Fail('state of a journal');
     end;
     fJournals[Index].ID:=SavedJournal.ID;
     fJournals[Index].Legacy:=SavedJournal.Legacy<>0;
     fJournals[Index].Status:=TpvScene3DPlanetVolumeJournalStatus(SavedJournal.Status);
     fJournals[Index].StatusRevision:=SavedJournal.StatusRevision;
     fJournals[Index].FoldedAt:=SavedJournal.FoldedAt;
     fJournals[Index].CountEvents:=0;
     if (Index>0) and
        ((Ord(fJournals[Index].Legacy)<Ord(fJournals[Index-1].Legacy)) or
         ((fJournals[Index].Legacy=fJournals[Index-1].Legacy) and (fJournals[Index].ID<=fJournals[Index-1].ID))) then begin
      Fail('order of the journals');
     end;
     if (fJournals[Index].ID=0) or ((not fJournals[Index].Legacy) and (fJournals[Index].ID>=fNextJournalID)) or
        (fJournals[Index].StatusRevision>fRevision) then begin
      Fail('a journal');
     end;
     inc(fCountJournals);
    end;
   end else if Signature=ChunkWatermarks then begin
    if HaveWatermarks then begin
     Fail('duplicate watermarks');
    end;
    HaveWatermarks:=true;
    Need(SizeOf(TpvUInt64));
    Chunk.ReadBuffer(Count,SizeOf(TpvUInt64));
    if Count>(TpvUInt64(Chunk.Size) div (4*SizeOf(TpvUInt64))) then begin
     Fail('count of series');
    end;
    SetLength(fSeries,Count);
    fCountSeries:=0;
    for Index:=0 to TpvSizeInt(Count)-1 do begin
     Need(4*SizeOf(TpvUInt64));
     Series:=@fSeries[Index];
     Chunk.ReadBuffer(Series^.Player,SizeOf(TpvUInt64));
     Chunk.ReadBuffer(Series^.Series,SizeOf(TpvUInt64));
     Chunk.ReadBuffer(Series^.Highest,SizeOf(TpvUInt64));
     Chunk.ReadBuffer(AnsweredCount,SizeOf(TpvUInt64));
     //if AnsweredCount>(TpvUInt64(Chunk.Size) div ((2*SizeOf(TpvUInt64))+SizeOf(TVolumeHistorySavedAnswer))) then begin
     if (AnsweredCount>TpvUInt64(2*QueueDepth)) or
        (AnsweredCount>(TpvUInt64(Chunk.Size-Chunk.Position) div ((2*SizeOf(TpvUInt64))+SizeOf(TVolumeHistorySavedAnswer)))) then begin
      Fail('count of answers');
     end;
     Series^.Answered:=nil;
     SetLength(Series^.Answered,AnsweredCount);
     Series^.CountAnswered:=0;
     for AnsweredIndex:=0 to TpvSizeInt(AnsweredCount)-1 do begin
      Need((2*SizeOf(TpvUInt64))+SizeOf(TVolumeHistorySavedAnswer));
      Chunk.ReadBuffer(Series^.Answered[AnsweredIndex].Number,SizeOf(TpvUInt64));
      Chunk.ReadBuffer(Series^.Answered[AnsweredIndex].ContentHash,SizeOf(TpvUInt64));
      Chunk.ReadBuffer(SavedAnswer,SizeOf(TVolumeHistorySavedAnswer));
      if not SavedToAnswer(SavedAnswer,Series^.Answered[AnsweredIndex].Answer) then begin
       Fail('an answer');
      end;
      if (AnsweredIndex>0) and (Series^.Answered[AnsweredIndex].Number<=Series^.Answered[AnsweredIndex-1].Number) then begin
       Fail('order of the answers');
      end;
      if Series^.Answered[AnsweredIndex].Answer.AnswerNumber>fAnswerNumber then begin
       Fail('number of an answer');
      end;
      inc(Series^.CountAnswered);
     end;
     CheckSeries(Series);
     if (Index>0) and
        ((Series^.Player<fSeries[Index-1].Player) or
         ((Series^.Player=fSeries[Index-1].Player) and (Series^.Series<=fSeries[Index-1].Series))) then begin
      Fail('order of the series');
     end;
     inc(fCountSeries);
    end;
   end else if Signature=ChunkReservations then begin
    if HaveReservations then begin
     Fail('duplicate reservations');
    end;
    HaveReservations:=true;
    Need(SizeOf(TpvUInt64));
    Chunk.ReadBuffer(Count,SizeOf(TpvUInt64));
    //if Count>TpvUInt64(Chunk.Size) then begin
    if Count>(TpvUInt64(Chunk.Size-Chunk.Position) div ReservationSize) then begin
     Fail('count of reservations');
    end;
    SetLength(fReservations,Count);
    fCountReservations:=0;
    for Index:=0 to TpvSizeInt(Count)-1 do begin
     //Need((4*SizeOf(TpvUInt64))+2+(3*SizeOf(TpvUInt64))+SizeOf(TVolumeHistorySavedAnswer)+SizeOf(TpvUInt32));
     Need(ReservationSize);
     Reservation:=@fReservations[Index];
     Chunk.ReadBuffer(Reservation^.AcceptNumber,SizeOf(TpvUInt64));
     Chunk.ReadBuffer(Reservation^.ID.Player,SizeOf(TpvUInt64));
     Chunk.ReadBuffer(Reservation^.ID.Series,SizeOf(TpvUInt64));
     Chunk.ReadBuffer(Reservation^.ID.Number,SizeOf(TpvUInt64));
     Chunk.ReadBuffer(Value8,SizeOf(TpvUInt8));
     if Value8>TpvUInt8(Ord(High(TpvScene3DPlanetVolumeRequestKind))) then begin
      Fail('kind of a reservation');
     end;
     Reservation^.Kind:=TpvScene3DPlanetVolumeRequestKind(Value8);
     Chunk.ReadBuffer(Value8,SizeOf(TpvUInt8));
     if Value8>1 then begin
      Fail('state of a reservation');
     end;
     Reservation^.Answered:=Value8<>0;
     Chunk.ReadBuffer(Reservation^.Gesture.Player,SizeOf(TpvUInt64));
     Chunk.ReadBuffer(Reservation^.Gesture.Serial,SizeOf(TpvUInt64));
     Chunk.ReadBuffer(Reservation^.ContentHash,SizeOf(TpvUInt64));
     Chunk.ReadBuffer(SavedAnswer,SizeOf(TVolumeHistorySavedAnswer));
     if not SavedToAnswer(SavedAnswer,Reservation^.Answer) then begin
      Fail('the answer of a reservation');
     end;
     Chunk.ReadBuffer(Value32,SizeOf(TpvUInt32));
     Need(Value32);
     Reservation^.Payload:=nil;
     SetLength(Reservation^.Payload,Value32);
     if Value32>0 then begin
      Chunk.ReadBuffer(Reservation^.Payload[0],Value32);
     end;
     // Without gap and in order; the identity is checked here, the payload where it is taken (TakeOpenReservations)
     if (Reservation^.AcceptNumber=0) or (Reservation^.AcceptNumber>=fNextAcceptNumber) or
        ((Index>0) and (Reservation^.AcceptNumber<>(fReservations[Index-1].AcceptNumber+1))) or
        (Reservation^.ID.Number=0) then begin
      Fail('order of the reservations');
     end;
     inc(fCountReservations);
    end;
    // The front holds an open one (an answered front is dropped before saving)
    if (fCountReservations>0) and fReservations[0].Answered then begin
     Fail('answered reservation at the front');
    end;
    if (fCountReservations>0) and (fReservations[fCountReservations-1].AcceptNumber<>(fNextAcceptNumber-1)) then begin
     Fail('missing reservation at the end');
    end;
   end else if Signature=ChunkEnd then begin
    if not (HaveHead and HaveEvents and HaveJournals and HaveWatermarks and HaveReservations) then begin
     Fail('missing required chunk');
    end;
    if (Head.Version>=2) and not HaveColumns then begin
     Fail('missing event columns');
    end;
    HaveEnd:=true;
   {end else begin
    // Unknown chunks of a later minor version are skipped}
   end;
   if Chunk.Position<>Chunk.Size then begin
    Fail('extra bytes in a known chunk');
   end;
  end;
 finally
  FreeAndNil(Chunk);
 end;

 // The journals against the events: every journaled stroke has an active, undone or permanent record (not aborted); a
 // control event names a record whose state it set (at its revision or later); a control event at or before the status
 // revision of the fold whose journal has no event after the fold point is a file error
 for EventIndex:=0 to fCountEvents-1 do begin
  Event:=@fEvents[EventIndex];
  case Event^.Kind of
   TpvScene3DPlanetVolumeEventKind.Stroke:begin
    if Event^.JournalID<>0 then begin
     Record_:=FindJournal(Event^.JournalID,Event^.Legacy);
     if (not assigned(Record_)) or Event^.Legacy or (Record_^.Status=TpvScene3DPlanetVolumeJournalStatus.Aborted) then begin
      raise EpvScene3DPlanetVolumeHistory.Create('Planet volume history cannot be read: a stroke without its journal');
     end;
     inc(Record_^.CountEvents);
    end;
   end;
   TpvScene3DPlanetVolumeEventKind.Undo,TpvScene3DPlanetVolumeEventKind.ForgetJournal:begin
    Record_:=FindJournal(Event^.JournalID,Event^.Legacy);
    if (not assigned(Record_)) or (Record_^.StatusRevision<Event^.Revision) or
       ((Event^.Kind=TpvScene3DPlanetVolumeEventKind.Undo) and (Record_^.Status<>TpvScene3DPlanetVolumeJournalStatus.Undone)) or
       ((Event^.Kind=TpvScene3DPlanetVolumeEventKind.ForgetJournal) and (Record_^.Status<>TpvScene3DPlanetVolumeJournalStatus.Permanent)) then begin
     raise EpvScene3DPlanetVolumeHistory.Create('Planet volume history cannot be read: a control event that does not fit its journal');
    end;
    if (Event^.Revision<=fFoldStatusRevision) and not Event^.Legacy then begin
     TargetHasLater:=false;
     for Index:=0 to fCountEvents-1 do begin
      if (fEvents[Index].Kind=TpvScene3DPlanetVolumeEventKind.Stroke) and (fEvents[Index].JournalID=Event^.JournalID) and
         not fEvents[Index].Legacy then begin
       TargetHasLater:=true;
       break;
      end;
     end;
     if not TargetHasLater then begin
      raise EpvScene3DPlanetVolumeHistory.Create('Planet volume history cannot be read: a control event left over from a fold');
     end;
    end;
   end;
   else begin
   end;
  end;
 end;
 // An undone journal has no samples left
 for EventIndex:=0 to fCountEvents-1 do begin
  Event:=@fEvents[EventIndex];
  if (Event^.Kind=TpvScene3DPlanetVolumeEventKind.Stroke) and (Event^.JournalID<>0) and
     ((Event^.CountChanges>0) or (length(Event^.Inputs)>0) or (length(Event^.BeforeBases)>0) or (length(Event^.BeforeExceptions)>0)) then begin
   Record_:=FindJournal(Event^.JournalID,false);
   if assigned(Record_) and (Record_^.Status=TpvScene3DPlanetVolumeJournalStatus.Undone) then begin
    raise EpvScene3DPlanetVolumeHistory.Create('Planet volume history cannot be read: samples of an undone journal');
   end;
  end;
 end;
 // Each open reservation belongs to a series that does not count its number answered
 for Index:=0 to fCountReservations-1 do begin
  Reservation:=@fReservations[Index];
  EventIndex:=FindSeriesIndex(Reservation^.ID.Player,Reservation^.ID.Series);
  if EventIndex<0 then begin
   raise EpvScene3DPlanetVolumeHistory.Create('Planet volume history cannot be read: a reservation without its series');
  end;
  Series:=@fSeries[EventIndex];
  {if (not Reservation^.Answered) and
     ((Reservation^.ID.Number<=Series^.Highest) or (FindAnsweredIndex(Series,Reservation^.ID.Number)>=0)) then begin
   raise EpvScene3DPlanetVolumeHistory.Create('Planet volume history cannot be read: a reservation answered in its series');
  end;
  if Reservation^.Answered and (FindAnsweredIndex(Series,Reservation^.ID.Number)<0) and (Reservation^.ID.Number>Series^.Highest) then begin
   raise EpvScene3DPlanetVolumeHistory.Create('Planet volume history cannot be read: an answered reservation not in its series');
  end;}
  CheckReservation(Index,Series);
 end;
end;

end.
