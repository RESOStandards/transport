/**
 * Rules over expanded data, evaluated by a CEL runtime (@bufbuild/cel, which runs in browsers and on servers).
 *
 * The listing is a Property record as a provider serves it with `$expand=Media,Rooms`. Field names and lookup values
 * are Data Dictionary 2.1's, and numbers are typed as the Data Dictionary types them: PhotosCount, BedroomsTotal,
 * RoomArea and Order are Decimal, which is a CEL double (a JavaScript number).
 *
 * Each rule reaches into an expansion, which a Validation Expression cannot do, so each one is also checked against
 * celToVe, which reports it as not expressible rather than guessing.
 */
import { isCelError, run } from '@bufbuild/cel';
import { describe, expect, it } from 'vitest';
import { celToVe } from '../src/index.js';

type Listing = Readonly<Record<string, unknown>>;

const listing: Listing = {
  ListingKey: 'L-100',
  StandardStatus: 'Active',
  PhotosCount: 3,
  BedroomsTotal: 2,
  Media: [
    { MediaKey: 'M-1', MediaCategory: 'Photo', ImageOf: 'Front of Structure', Order: 1 },
    { MediaKey: 'M-2', MediaCategory: 'Photo', ImageOf: 'Kitchen', Order: 2 },
    { MediaKey: 'M-3', MediaCategory: 'Photo', ImageOf: 'Living Room', Order: 3 },
    { MediaKey: 'M-4', MediaCategory: 'Floor Plan', Order: 4 }
  ],
  Rooms: [
    { RoomType: 'Bedroom', RoomArea: 140 },
    { RoomType: 'Bedroom', RoomArea: 120 },
    { RoomType: 'Kitchen', RoomArea: 180 }
  ]
};

/** The listing with some fields replaced. */
const withFields = (fields: Listing): Listing => ({ ...listing, ...fields });

const evaluate = (rule: string, record: Listing): unknown => run(rule, { ...record });

const PHOTO_COUNT_MATCHES = "size(Media.filter(m, m.MediaCategory == 'Photo')) == PhotosCount";
const HAS_FRONT_PHOTO = "Media.exists(m, m.MediaCategory == 'Photo' && m.ImageOf == 'Front of Structure')";
const BEDROOMS_MATCH = "size(Rooms.filter(r, r.RoomType == 'Bedroom')) == BedroomsTotal";
const ROOM_AREAS_POSITIVE = 'Rooms.all(r, !has(r.RoomArea) || r.RoomArea > 0.0)';
const EVERY_MEDIA_ORDERED = 'Media.all(m, has(m.Order))';

const RULES: ReadonlyArray<string> = [PHOTO_COUNT_MATCHES, HAS_FRONT_PHOTO, BEDROOMS_MATCH, ROOM_AREAS_POSITIVE, EVERY_MEDIA_ORDERED];

describe('the expanded Media photo count matches the flattened PhotosCount', () => {
  it('holds when three photos are expanded and PhotosCount is 3', () => {
    expect(evaluate(PHOTO_COUNT_MATCHES, listing)).toBe(true);
  });

  it('fails when PhotosCount says 5 but three photos are expanded', () => {
    expect(evaluate(PHOTO_COUNT_MATCHES, withFields({ PhotosCount: 5 }))).toBe(false);
  });

  it('counts only photos: the floor plan in Media is not a photo', () => {
    expect(evaluate(PHOTO_COUNT_MATCHES, withFields({ PhotosCount: 4 }))).toBe(false);
  });

  it('holds for a listing with no media and a PhotosCount of 0', () => {
    expect(evaluate(PHOTO_COUNT_MATCHES, withFields({ Media: [], PhotosCount: 0 }))).toBe(true);
  });

  it('compares the integer size() with the Decimal PhotosCount, as CEL equality allows across numeric types', () => {
    expect(evaluate('size(Media) == 4.0', listing)).toBe(true);
  });
});

describe('other rules over expansions', () => {
  it('finds a photo of the front of the structure, and misses it when it is gone', () => {
    expect(evaluate(HAS_FRONT_PHOTO, listing)).toBe(true);
    const withoutFront = (listing.Media as ReadonlyArray<Listing>).filter(media => media.ImageOf !== 'Front of Structure');
    expect(evaluate(HAS_FRONT_PHOTO, withFields({ Media: withoutFront }))).toBe(false);
  });

  it('matches the bedrooms among the expanded Rooms with BedroomsTotal', () => {
    expect(evaluate(BEDROOMS_MATCH, listing)).toBe(true);
    expect(evaluate(BEDROOMS_MATCH, withFields({ BedroomsTotal: 3 }))).toBe(false);
  });

  it('checks every room area that is given, and skips a room without one', () => {
    expect(evaluate(ROOM_AREAS_POSITIVE, listing)).toBe(true);
    expect(evaluate(ROOM_AREAS_POSITIVE, withFields({ Rooms: [{ RoomType: 'Kitchen' }] }))).toBe(true);
    expect(evaluate(ROOM_AREAS_POSITIVE, withFields({ Rooms: [{ RoomType: 'Kitchen', RoomArea: 0 }] }))).toBe(false);
  });

  it('requires an Order on every media record', () => {
    expect(evaluate(EVERY_MEDIA_ORDERED, listing)).toBe(true);
    expect(evaluate(EVERY_MEDIA_ORDERED, withFields({ Media: [{ MediaKey: 'M-9', MediaCategory: 'Photo' }] }))).toBe(false);
  });
});

describe('what a RESO CEL environment has to settle', () => {
  it('does not mix integers and decimals in arithmetic: a Decimal field times an integer literal is an error', () => {
    expect(isCelError(evaluate('PhotosCount * 2', listing))).toBe(true);
    expect(evaluate('PhotosCount * 2.0', listing)).toBe(6);
  });

  it('treats a field the record does not carry as an error, so the environment must bind every field it declares', () => {
    const withoutPhotosCount: Listing = Object.fromEntries(Object.entries(listing).filter(([name]) => name !== 'PhotosCount'));
    expect('PhotosCount' in withoutPhotosCount).toBe(false);
    expect(isCelError(evaluate('PhotosCount > 0.0', withoutPhotosCount))).toBe(true);
  });
});

describe('a Validation Expression cannot say these rules', () => {
  it.each(RULES.map(rule => ({ rule })))('celToVe reports $rule as not expressible', ({ rule }) => {
    const result = celToVe(rule);
    expect(result.ok).toBe(false);
    if (result.ok) return;
    expect(result.errors.length).toBeGreaterThan(0);
    expect(result.errors.every(error => error.code === 'not-expressible')).toBe(true);
  });
});
