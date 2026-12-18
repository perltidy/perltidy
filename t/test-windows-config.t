# Test the directories searched for a system-wide configuration file on
# Windows.  Windows Vista and later, as Windows 10 and 11, were taken for
# NT4 or for an unknown system, so perltidy looked in 'C:/WinNT/' or did
# not look at all.  The Windows version is faked, so this runs anywhere.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my @cases = (

    # name, major and minor version, expected type
    [ 'NT4',       4,  0, 'NT4' ],
    [ '2000',      5,  0, '2000' ],
    [ 'XP',        5,  1, 'XP/.Net' ],
    [ 'Vista',     6,  0, 'NT6.0' ],
    [ '7',         6,  1, 'NT6.1' ],
    [ '8',         6,  2, 'NT6.2' ],
    [ '8.1',       6,  3, 'NT6.3' ],
    [ '10 and 11', 10, 0, 'NT10.0' ],
);

plan tests => @cases + 2;

my ( $major, $minor );
{
    no warnings qw( once redefine );
    *Win32::GetOSVersion = sub { return ( '', $major, $minor, 0, 2 ) };
}
local $^O = 'MSWin32';

foreach my $case (@cases) {
    my ( $name, $expect );
    ( $name, $major, $minor, $expect ) = @{$case};
    my $msg = '';
    is( Perl::Tidy::Win_OS_Type( \$msg ), $expect, "type of Windows $name" );
}

# The directories given by the system are used
{
    ( $major, $minor ) = ( 10, 0 );
    local $ENV{SystemRoot}      = 'D:\Windows';
    local $ENV{ALLUSERSPROFILE} = 'D:\ProgramData';
    my $msg  = '';
    my @locs = Perl::Tidy::Win_Config_Locs( \$msg );
    is_deeply(
        \@locs,
        [ 'NT10.0', 'D:\Windows', 'D:\ProgramData' ],
        'directories from the environment'
    );
}

# Otherwise, the default directories
{
    ( $major, $minor ) = ( 5, 1 );
    local $ENV{SystemRoot}      = '';
    local $ENV{ALLUSERSPROFILE} = '';
    my $msg  = '';
    my @locs = Perl::Tidy::Win_Config_Locs( \$msg );
    is_deeply(
        \@locs,
        [ 'XP/.Net', 'C:/Windows/', 'C:/Documents and Settings/All Users/' ],
        'default directories'
    );
}
