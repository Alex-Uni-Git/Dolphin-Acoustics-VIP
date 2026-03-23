

%load the data file
data=load('ARTwarp96it001.mat');%adjust file name

% Example struct array (similar to your struct file here
dataStruct=data.DATA
% Initialize an empty cell array to store the 'contour' values
numRows = length(dataStruct);
contourData = cell(numRows, 1);

% Initialize an array to store the 'category' values
categoryLabels = zeros(numRows, 1);

% Extract 'contour' and 'category' fields from each row
for i = 1:numRows
    contourData{i} = dataStruct(i).contour; % Ensure 'contour' is the correct field name
    categoryLabels(i) = dataStruct(i).category; % Ensure 'category' is the correct field name
end

% Find the maximum length of the contour vectors
maxLength = max(cellfun(@length, contourData));

% Initialize a matrix with NaNs to accommodate the varying lengths
contourMatrix = NaN(maxLength, numRows);

% Fill the matrix with the 'contour' values, column-wise
for i = 1:numRows
    contourLength = length(contourData{i});
    contourMatrix(1:contourLength, i) = contourData{i};
end


% Create a new structure to hold the contour matrix and labels
resultStruct = struct();
resultStruct.contourMatrix = contourMatrix;
resultStruct.categoryLabels = categoryLabels;

% Display the resulting matrix
disp(resultStruct);